//> using dep com.lihaoyi::os-lib:0.11.10
//> using toolkit default

package wikilang


import scala.util._
import scala.io.StdIn.readLine
import scala.annotation.tailrec
import scala.io.AnsiColor.*
import wikilang.TokenType.*
// import wikilang.Scanner


def echoLast(stmts: List[Stmnt]): List[Stmnt] = stmts.lastOption match
    case Some(Expression(e)) => stmts.init :+ Echo(e)
    case _                   => stmts

def run(source : String, env: Env, repl: Boolean = false): (Outcome, Env) = {
    val (tokens, scanErrors) = Scanner.scan(source)
    scanErrors.foreach(Errors.report)

    Parser.parse(tokens) match
        case Left(errs) =>
            errs.foreach(Errors.report)
            (Outcome.CompileError, env)

        case Right(_) if scanErrors.nonEmpty =>
            (Outcome.CompileError, env)

        case Right(stmts) =>
            val toRun = if repl then echoLast(stmts) else stmts
            Interpreter.interpret(toRun, env) match
                case Right(newEnv) => (Outcome.Ok, newEnv)
                case Left(err: RuntimeError) =>
                    Errors.report(err)
                    (Outcome.RuntimeFailure, env)
                case Left(ReturnSignal(keyword, _, _)) =>
                    Errors.report(RuntimeError(keyword, "Can't return from top-level code."))
                    (Outcome.RuntimeFailure, env)
}

def readFile(path: os.Path): Option[String] =
  if !os.exists(path) || !os.isFile(path) then None
  else Try(os.read(path)).toOption

// One Wikipedia connection for the whole run. Its answers are cached on disk,
// and saved on exit (normal exit, sys.exit or Ctrl-C) so the next run reuses them.
lazy val wiki: MediaWiki =
    val w = MediaWiki(cacheFile = Some(MediaWiki.defaultCacheFile()))
    sys.addShutdownHook(w.save())
    w

def runFile(filename : String) : Unit = {
    readFile(os.Path(filename, os.pwd)) match {
        case None => println(s"${RED}[ERROR]$RESET Cannot read file ${filename}")
        case Some(file) => run(file, Env.global(wiki)) match
            case (Outcome.CompileError, _)   => sys.exit(65)
            case (Outcome.RuntimeFailure, _) => sys.exit(70)
            case (Outcome.Ok, _)             => ()
    }
}


def repl(env: Env): Unit = {
    val line = scala.io.StdIn.readLine("> ")
    if line != null && !line.isEmpty then
        val (_, newEnv) = run(line, env, repl = true)
        repl(newEnv)
}


@main def main(args : String* ) = {
    if args.length == 1 then
        runFile(args.head)
    else if args.length < 1 then
        println("Starting REPL...")
        repl(Env.global(wiki))
        println("Exiting...")
    else
        println("Usage: `wikilang [filename]`")
}