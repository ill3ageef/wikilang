package wikilang


import scala.annotation.tailrec
import java.net.URI
import java.net.URLEncoder
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets
import java.util.concurrent.{Executors, ThreadFactory}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong}
import scala.collection.concurrent.TrieMap
import scala.collection.mutable
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.duration.Duration
import scala.util.Try

/** A page as Wikipedia knows it: its real title, plus the titles that redirect to it. */
final case class Resolved(title: String, aliases: Set[String]):
    def names: Set[String] = aliases + title

trait WikiSource:
    def links(title: String): Either[String, List[String]]
    def backlinks(title: String): Either[String, List[String]]

    /** Looks up each title, following redirects. Left if any page doesn't exist. */
    def resolve(titles: List[String]): Either[String, Map[String, Resolved]]

    /** The links of many pages. A page that fails to load counts as having no links. */
    def linksOfMany(titles: List[String]): Map[String, List[String]] =
        titles.map(t => t -> links(t).getOrElse(Nil)).toMap

    /** Some of the backlinks of many pages: a source may cap how many it returns per page. */
    def someBacklinksOfMany(titles: List[String]): Map[String, List[String]] =
        titles.map(t => t -> backlinks(t).getOrElse(Nil)).toMap

final class FakeWiki(graph: Map[String, List[String]]) extends WikiSource:
    def links(title: String) =
        graph.get(title).toRight(s"Page not found: $title")

    def backlinks(title: String) =
        if !graph.contains(title) then Left(s"Page not found: $title")
        else Right(graph.collect { case (from, tos) if tos.contains(title) => from }.toList)

    def resolve(titles: List[String]) =
        titles.find(t => !graph.contains(t)) match
            case Some(t) => Left(s"Page not found: $t")
            case None    => Right(titles.map(t => t -> Resolved(t, Set.empty)).toMap)

object PathFinder:
    // Pages fetched per round. After each round we check whether the two sides have met,
    // so a short path is found without fetching the rest of the frontier.
    private val ForwardRound  = 200   // 4 parallel requests of 50 pages each
    private val BackwardRound = 4     // 4 parallel requests of one page each

    def findPath(wiki: WikiSource, from: String, to: String, maxDepth: Int)
        : Either[String, Option[List[String]]] =
        // One request checks that both pages exist and follows any redirect,
        // so "Saudia Arabia" is searched for as "Saudi Arabia".
        wiki.resolve(List(from, to)).map { pages =>
            val start = pages(from)
            val goal  = pages(to)
            if start.title == goal.title then Some(List(start.title))
            else search(wiki, start, goal, maxDepth)
        }

    private def search(wiki: WikiSource, start: Resolved, goal: Resolved, maxDepth: Int)
        : Option[List[String]] =
        val isStart = start.names
        val isGoal  = goal.names

        // fSeen: page -> the page it was reached from (forward side)
        // bSeen: page -> the next page towards the goal (backward side)
        // hops:  total levels expanded across both sides
        @tailrec
        def loop(fFront: List[String], fSeen: Map[String, String],
                 bFront: List[String], bSeen: Map[String, String],
                 hops: Int): Option[List[String]] =
            if fFront.isEmpty || bFront.isEmpty || hops >= maxDepth then None
            // Ties go forward: forward requests carry 50 pages each, backward ones only one.
            else if fFront.length <= bFront.length then
                expand(fFront, fSeen, isStart, ForwardRound, wiki.linksOfMany,
                       page => isGoal(page) || bSeen.contains(page)) match
                    case Step.Met(meet, newFSeen)       => Some(joinAt(meet, newFSeen, bSeen))
                    case Step.Grown(newFront, newFSeen) => loop(newFront, newFSeen, bFront, bSeen, hops + 1)
            else
                // Redirects to the goal are kept, not skipped: for a page like a disambiguation,
                // they can be its only backlinks, and pages reach it through them.
                expand(bFront, bSeen, _ == goal.title, BackwardRound, wiki.someBacklinksOfMany,
                       page => isStart(page) || fSeen.contains(page)) match
                    case Step.Met(meet, newBSeen)      => Some(joinAt(meet, fSeen, newBSeen))
                    case Step.Grown(newBack, newBSeen) => loop(fFront, fSeen, newBack, newBSeen, hops + 1)

        loop(List(start.title), Map.empty, List(goal.title), Map.empty, 0).map { path =>
            // A path can pass through a redirect name ("Scala (disambiguation)" -> "Scala").
            // Show the real titles, and drop the step a redirect adds.
            val named = path.map(p => if isStart(p) then start.title else if isGoal(p) then goal.title else p)
            named.foldRight(List.empty[String]) {
                case (p, next :: rest) if p == next => next :: rest
                case (p, acc)                       => p :: acc
            }
        }

    private enum Step:
        case Met(meet: String, seen: Map[String, String])
        case Grown(frontier: List[String], seen: Map[String, String])

    /** Expands a frontier by one level, a round of pages at a time.
      *
      * `fetch` is links going forward and backlinks going backward.
      * Each newly seen page is recorded against the frontier page it came from;
      * a page already seen, or one of the side's own root names, is ignored.
      * Stops at the first round that reaches a page where `isMeet` holds.
      */
    private def expand(frontier: List[String], seen: Map[String, String],
                       isRoot: String => Boolean, roundSize: Int,
                       fetch: List[String] => Map[String, List[String]],
                       isMeet: String => Boolean): Step =
        @tailrec
        def go(rest: List[String], seen: Map[String, String], newFront: List[String]): Step =
            if rest.isEmpty then Step.Grown(newFront.reverse, seen)
            else
                val (round, later) = rest.splitAt(roundSize)
                val found = fetch(round)
                val edges = round.flatMap(page => found.getOrElse(page, Nil).map(n => (n, page)))
                val (newSeen, added) = edges.foldLeft((seen, List.empty[String])) {
                    case ((m, added), (n, page)) =>
                        if isRoot(n) || m.contains(n) then (m, added)
                        else (m + (n -> page), n :: added)
                }
                added.reverse.find(isMeet) match
                    case Some(meet) => Step.Met(meet, newSeen)
                    case None       => go(later, newSeen, added ::: newFront)
        go(frontier, seen, Nil)

    /** Joins the two halves: from ... meet, then the pages after meet up to the goal. */
    private def joinAt(meet: String, fSeen: Map[String, String], bSeen: Map[String, String]): List[String] =
        rebuild(fSeen, meet) ++ towardsGoal(bSeen, meet)

    /** Walks `parents` back from `end` to the start; returns start ... end. */
    private def rebuild(parents: Map[String, String], end: String): List[String] =
        @tailrec
        def go(page: String, acc: List[String]): List[String] =
            parents.get(page) match
                case Some(prev) => go(prev, page :: acc)
                case None       => page :: acc   // reached the start, which has no parent
        go(end, Nil)

    /** Walks `nexts` forward from `start` to the goal; the result excludes `start`. */
    private def towardsGoal(nexts: Map[String, String], start: String): List[String] =
        @tailrec
        def go(page: String, acc: List[String]): List[String] =
            nexts.get(page) match
                case Some(next) => go(next, next :: acc)
                case None       => acc.reverse   // reached the goal, which has no next
        go(start, Nil)


object FakeWiki:
    val sample = FakeWiki(Map(
        "Scala"            -> List("Java", "JVM", "Martin Odersky"),
        "Java"             -> List("JVM", "Sun Microsystems"),
        "JVM"              -> List("Bytecode"),
        "Martin Odersky"   -> List("EPFL"),
        "EPFL"             -> List("Switzerland", "Science"),
        "Bytecode"         -> List("Computer science"),
        "Computer science" -> List("Science"),
        "Science"          -> List("Philosophy"),
        "Sun Microsystems" -> Nil,
        "Switzerland"      -> Nil,
        "Philosophy"       -> List("Greek"),
        "Greek"            -> Nil
    ))


/** Wikipedia, through the MediaWiki API.
  *
  * Answers are kept in memory, and in `cacheFile` between runs if one is given:
  * call `save()` before exiting to write them out.
  */
final class MediaWiki(lang: String = "en", cacheFile: Option[os.Path] = None) extends WikiSource:
    private val client    = HttpClient.newHttpClient()
    private val api       = s"https://$lang.wikipedia.org/w/api.php"
    private val userAgent = "WikiLang/0.1 (hobby project) https://github.com/ill3ageef/wikilang"

    private val TitlesPerRequest = 50    // the API's limit for normal (non-bot) users
    private val BacklinksCap     = 500   // backlinks per page during a path search: one request
    private val Parallel         = 4     // requests in flight at once

    // Daemon threads, so an idle pool never keeps the program from exiting.
    private given pool: ExecutionContext = ExecutionContext.fromExecutor(
        Executors.newFixedThreadPool(Parallel, new ThreadFactory {
            def newThread(r: Runnable): Thread =
                val t = Thread(r, "wikilang-http")
                t.setDaemon(true)
                t
        }))

    // While Wikipedia asks us to slow down, every request waits until this time.
    private val pausedUntil = AtomicLong(0L)

    private val linksCache         = TrieMap.empty[String, List[String]]
    private val backlinksCache     = TrieMap.empty[String, List[String]]
    private val someBacklinksCache = TrieMap.empty[String, List[String]]
    private val dirty              = AtomicBoolean(false)

    load()

    // A blank title is a mistake in the script, so it's reported without asking Wikipedia.
    private def checkTitles(titles: List[String]): Either[String, Unit] =
        if titles.exists(_.isBlank) then Left("Page title is empty") else Right(())

    def links(title: String) = checkTitles(List(title)).flatMap { _ =>
        cached(linksCache, title)(fetchPages(List(title), "links", "pl").flatMap(pageResult(title)))
    }

    def backlinks(title: String) = checkTitles(List(title)).flatMap { _ =>
        cached(backlinksCache, title)(fetchPages(List(title), "linkshere", "lh").flatMap(pageResult(title)))
    }

    def resolve(titles: List[String]): Either[String, Map[String, Resolved]] =
        checkTitles(titles).flatMap(_ => resolveTitles(titles))

    private def resolveTitles(titles: List[String]): Either[String, Map[String, Resolved]] =
        val params = Map(
            "action" -> "query", "format" -> "json", "formatversion" -> "2", "redirects" -> "1",
            "titles" -> titles.mkString("|"), "prop" -> "redirects",
            "rdnamespace" -> "0", "rdlimit" -> "max", "rdprop" -> "title"
        )
        queryAll(params).flatMap { responses =>
            val pages = collectPages(responses, "redirects")
            val moved = renames(responses)
            titles.foldLeft[Either[String, Map[String, Resolved]]](Right(Map.empty)) { (acc, t) =>
                acc.flatMap { m =>
                    val real = follow(moved, t)
                    pages.get(real).flatten match
                        case Some(aliases) => Right(m + (t -> Resolved(real, aliases.toSet + t - real)))
                        case None          => Left(s"Page not found: $t")
                }
            }
        }

    override def linksOfMany(titles: List[String]): Map[String, List[String]] =
        fetchMany(titles, linksCache, TitlesPerRequest) { batch =>
            fetchPages(batch, "links", "pl").toOption
        }

    override def someBacklinksOfMany(titles: List[String]): Map[String, List[String]] =
        // linkshere's limit is shared by every title in a request, so a per-page cap
        // means one page per request. A page whose full backlinks are cached reuses them.
        val (known, unknown) = titles.partition(backlinksCache.contains)
        known.map(t => t -> backlinksCache(t)).toMap ++
            fetchMany(unknown, someBacklinksCache, 1) { batch =>
                // Not following redirects: the backlinks of a redirect are the pages that link
                // through it, not (again) the backlinks of the page it points to.
                fetchPages(batch, "linkshere", "lh", limit = BacklinksCap.toString,
                           followContinue = false, followRedirects = false).toOption
            }

    /** Writes the caches to `cacheFile`, if there is one and anything new was fetched. */
    def save(): Unit = cacheFile.foreach { file =>
        if dirty.getAndSet(false) then
            def asJson(cache: TrieMap[String, List[String]]) =
                ujson.Obj.from(cache.iterator.map((k, v) => k -> ujson.Arr.from(v.map(ujson.Str(_)))))
            val json = ujson.Obj(
                "savedAt"       -> System.currentTimeMillis().toDouble,
                "links"         -> asJson(linksCache),
                "backlinks"     -> asJson(backlinksCache),
                "someBacklinks" -> asJson(someBacklinksCache)
            )
            Try {
                val tmp = file / os.up / s"${file.last}.tmp"
                os.write.over(tmp, ujson.write(json), createFolders = true)
                os.move(tmp, file, replaceExisting = true, atomicMove = true)
            }
    }

    // Reads `cacheFile` unless it is missing, unreadable or a week old.
    private def load(): Unit = cacheFile.filter(os.isFile).foreach { file =>
        Try {
            val json = ujson.read(os.read(file))
            if System.currentTimeMillis() - json("savedAt").num < MediaWiki.CacheLifetimeMillis then
                val caches = List("links" -> linksCache, "backlinks" -> backlinksCache,
                                  "someBacklinks" -> someBacklinksCache)
                for
                    (key, cache)    <- caches
                    (title, titles) <- json(key).obj
                do cache(title) = titles.arr.map(_.str).toList
        }
    }

    // Return the cached answer, or fetch it once and remember it.
    private def cached(cache: TrieMap[String, List[String]], key: String)
                      (fetch: => Either[String, List[String]]): Either[String, List[String]] =
        cache.get(key) match
            case Some(titles) => Right(titles)
            case None         => fetch.map { titles => remember(cache, key, titles); titles }

    private def remember(cache: TrieMap[String, List[String]], key: String, titles: List[String]): Unit =
        cache(key) = titles
        dirty.set(true)

    /** Answers many titles from `cache`, fetching the rest in batches, `Parallel` at a time.
      * A batch that fails leaves its pages with no titles, and uncached, to retry later.
      */
    private def fetchMany(titles: List[String], cache: TrieMap[String, List[String]], batchSize: Int)
                         (fetch: List[String] => Option[Map[String, Option[List[String]]]])
                         : Map[String, List[String]] =
        val (known, unknown) = titles.distinct.partition(cache.contains)
        val batches = unknown.grouped(batchSize).toList
        val fetched = Await.result(Future.traverse(batches)(b => Future(fetch(b))), Duration.Inf)
        for
            results     <- fetched.flatten
            (t, answer) <- results
        do remember(cache, t, answer.getOrElse(Nil))   // a missing page has no links
        known.map(t => t -> cache(t)).toMap ++ unknown.map(t => t -> cache.getOrElse(t, Nil))

    /** Fetches `prop` for each title. Each requested title maps to its titles,
      * or to None if the page doesn't exist.
      */
    private def fetchPages(titles: List[String], prop: String, prefix: String,
                           limit: String = "max", followContinue: Boolean = true,
                           followRedirects: Boolean = true)
        : Either[String, Map[String, Option[List[String]]]] =
        val params = Map(
            "action" -> "query", "format" -> "json", "formatversion" -> "2",
            "titles" -> titles.mkString("|"), "prop" -> prop,
            s"${prefix}namespace" -> "0", s"${prefix}limit" -> limit
        )
        val withRedirects = if followRedirects then params + ("redirects" -> "1") else params
        queryAll(withRedirects, followContinue).map { responses =>
            val pages = collectPages(responses, prop)
            val moved = renames(responses)
            titles.map(t => t -> pages.get(follow(moved, t)).flatten.map(_.toList)).toMap
        }

    /** Every page in the responses, by title: the `prop` titles it lists, or None if it is missing.
      * A page split across several responses has its parts joined.
      */
    private def collectPages(responses: List[ujson.Value], prop: String): Map[String, Option[Vector[String]]] =
        val pages = mutable.LinkedHashMap.empty[String, Option[Vector[String]]]
        for
            r    <- responses
            page <- r.obj.get("query").flatMap(_.obj.get("pages")).map(_.arr).getOrElse(Nil)
        do
            val title = page("title").str
            if page.obj.contains("missing") || page.obj.contains("invalid") then pages(title) = None
            else
                val more = page.obj.get(prop).map(_.arr.map(_("title").str).toVector).getOrElse(Vector.empty)
                pages(title) = Some(pages.get(title).flatten.getOrElse(Vector.empty) ++ more)
        pages.toMap

    // Titles Wikipedia normalized ("bahrain" -> "Bahrain") or redirected ("Saudia Arabia" -> "Saudi Arabia").
    private def renames(responses: List[ujson.Value]): Map[String, String] =
        (for
            r     <- responses
            key   <- List("normalized", "redirects")
            entry <- r.obj.get("query").flatMap(_.obj.get(key)).map(_.arr).getOrElse(Nil)
        yield entry("from").str -> entry("to").str).toMap

    // A title can be normalized and then redirected, so follow up to a few steps.
    private def follow(moved: Map[String, String], title: String): String =
        (1 to 3).foldLeft(title)((t, _) => moved.getOrElse(t, t))

    // Follow "continue" until every page of results has been read.
    private def queryAll(params: Map[String, String], followContinue: Boolean = true)
        : Either[String, List[ujson.Value]] =
        @tailrec
        def loop(cont: Map[String, String], acc: List[ujson.Value]): Either[String, List[ujson.Value]] =
            get(params ++ cont) match
                case Left(err) => Left(err)
                case Right(json) =>
                    json.obj.get("continue").filter(_ => followContinue) match
                        case Some(next) => loop(next.obj.map((k, v) => k -> v.str).toMap, json :: acc)
                        case None       => Right((json :: acc).reverse)
        loop(Map.empty, Nil)

    // One HTTP request, turned into JSON or an error message.
    @tailrec
    private def get(params: Map[String, String], attempt: Int = 1): Either[String, ujson.Value] =
        val wait = pausedUntil.get - System.currentTimeMillis()
        if wait > 0 then Thread.sleep(wait)

        val query = params.map((k, v) => s"$k=${URLEncoder.encode(v, StandardCharsets.UTF_8)}").mkString("&")
        val request = HttpRequest.newBuilder(URI.create(s"$api?$query"))
            .header("User-Agent", userAgent).GET().build()

        Try(client.send(request, HttpResponse.BodyHandlers.ofString())).toEither
            .left.map(e => s"Network error: ${e.getMessage}") match
            case Left(err) => Left(err)
            case Right(resp) => resp.statusCode match
                case 200 =>
                    Try(ujson.read(resp.body)).toEither.left.map(_ => "Could not read Wikipedia's response.")
                case 429 if attempt < 4 =>
                    val waitSeconds = Try(resp.headers.firstValue("Retry-After").get.toLong)
                        .getOrElse(2L * attempt)
                    // Pause every thread, not just this one.
                    pausedUntil.accumulateAndGet(System.currentTimeMillis() + waitSeconds * 1000, math.max)
                    get(params, attempt + 1)
                case 429  => Left("Wikipedia is rate-limiting requests. Try again in a minute.")
                case code => Left(s"Wikipedia returned HTTP $code")

    private def pageResult(title: String)(pages: Map[String, Option[List[String]]]): Either[String, List[String]] =
        pages.get(title).flatten.toRight(s"Page not found: $title")

object MediaWiki:
    val CacheLifetimeMillis: Long = 7L * 24 * 60 * 60 * 1000

    def defaultCacheFile(lang: String = "en"): os.Path =
        os.home / ".cache" / "wikilang" / s"$lang.json"
