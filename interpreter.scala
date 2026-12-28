package wikilang

import scala.annotation.tailrec
import wikilang.TokenType.*
import wikilang.Value.{Num, Str, Bool}

final case class Env(scopes: List[Map[String, Value]]) {
    def define(name: String, v: Value): Env = scopes match
        case currScope::rest =>
            val updatedScope = currScope + (name -> v)
            Env(updatedScope::rest)
        case Nil => Env(List(Map(name -> v))) 
    
    def get(name: Token): Either[RuntimeError, Value] =
        scopes.view.flatMap(_.get(name.lexeme)).headOption match
            case Some(v) => Right(v)
            case None    => Left(RuntimeError(name, s"Undefined variable '${name.lexeme}'."))

    def assign(name: Token, v: Value): Either[RuntimeError, Env] = 
        scopes.indexWhere(_.contains(name.lexeme)) match
            case -1 => Left(RuntimeError(name, s"Undefined variable '${name.lexeme}'."))
            case i  => Right(Env(scopes.updated(i, scopes(i).updated(name.lexeme, v))))

    def push(): Env = Env(Map.empty[String, Value]::scopes)
    def pop(): Env = if scopes.isEmpty then this else Env(scopes.tail)
}

object Env:
    def global(wiki: WikiSource): Env = Env(List(Map(
            "clock" -> Value.Native("clock", 0, _ => Right(Value.Num(System.currentTimeMillis() / 1000.0))),
            "len" -> Value.Native("len", 1, {
                case List(Value.ListV(items)) => Right(Value.Num(items.length))
                case List(Value.Str(s)) => Right(Value.Num(s.length))
                case _ => Left("len expects a list.")
            }),
            "get" -> Value.Native("get", 2, {
                        case List(Value.ListV(items), Value.Num(n)) if n.isWhole =>
                            items.lift(n.toInt).toRight(s"Index ${n.toInt} out of bounds for list of length ${items.length}.")
                        case List(Value.ListV(_), Value.Num(_)) =>
                            Left("Index must be a whole number.")
                        case _ =>
                            Left("get expects a list and a number.")
                    }),
            "join" -> Value.Native("join", 2, {
                        case List(Value.ListV(items), Value.Str(sep)) =>
                            Right(Value.Str(items.map(_.toString).mkString(sep)))
                        case _ => Left("join expects a list and a string separator.")
                    }),

                    "concat" -> Value.Native("concat", 2, {
                        case List(Value.ListV(l1), Value.ListV(l2)) => Right(Value.ListV(l1 ++ l2))
                        case _ => Left("concat expects two lists.")
                    }),
            "list" -> Value.Native("list", -1, args => Right(Value.ListV(args))),

            "append" -> Value.Native("append", 2, {
                case List(Value.ListV(items), v) => Right(Value.ListV(items :+ v))
                case _ => Left("append expects a list and a value.")
            }),

            "links" -> Value.Native("links", 1, {
                case List(Value.Str(title)) => wiki.links(title).map(toList)
                case _ => Left("links expects a page title.")
            }),

            "backlinks" -> Value.Native("backlinks", 1, {
                case List(Value.Str(title)) => wiki.backlinks(title).map(toList)
                case _ => Left("backlinks expects a page title.")
            }),

            "path" -> Value.Native("path", 3, {
                case List(Value.Str(from), Value.Str(to), Value.Num(d)) if d.isWhole && d >= 0 =>
                    PathFinder.findPath(wiki, from, to, d.toInt).map {
                        case Some(route) => toList(route)
                        case None        => Value.Nil
                    }
                case _ => Left("path expects two page titles and a whole-number depth.")
            })
        )))
    
    private def toList(titles: List[String]): Value =
        Value.ListV(titles.map(Value.Str(_)))

object Interpreter:
    @tailrec
    def interpret(stmts: List[Stmnt], env: Env): Either[Interrupt, Env] = 
        stmts match 
            case Nil => Right(env)
            case stmnt::rest => execute(stmnt, env) match
                case Left(err) => Left(err)
                case Right(e) => interpret(rest, e)

    def execute(stmt: Stmnt, env: Env): Either[Interrupt, Env] = stmt match
        case Echo(expr) => evaluate(expr, env).map { (value, e) =>
            if value != Value.Nil then println(value)
            e
        }
        case Expression(expr) => evaluate(expr, env).map((_, e) => e)
        case Print(expr)      => evaluate(expr, env).map((value, e) => 
                                    println(value)
                                    e
                                )
        case Var(name, init)  => evaluate(init, env).map((value, e) => 
                                            e.define(name.lexeme, value))
        case Block(stmts)    => interpret(stmts, env.push()).map(e => e.pop())

        case If(cond, thenB, elseB) =>
            evaluate(cond, env).flatMap { (value, env1) =>
                if isTruthy(value) then execute(thenB, env1)
                else elseB match
                    case Some(stmt) => execute(stmt, env1)
                    case None       => Right(env1)
            }
        
        case While(cond, body) => whileStatement(cond, body, env)

        case decl @ Function(name, _, _) => Right(env.define(name.lexeme, Value.Fn(decl)))

        case Return(keyword, expr) =>
            evaluate(expr, env).flatMap((v, e) => Left(ReturnSignal(keyword, v, e)))


    private def whileStatement(cond: Expr, body: Stmnt, env: Env): Either[Interrupt, Env] =
        @tailrec
        def loop(currEnv: Env): Either[Interrupt, Env] =
            evaluate(cond, currEnv) match
                case Left(err) => Left(err)
                case Right((value, env1)) =>
                    if !isTruthy(value) then Right(env1)
                    else execute(body, env1) match
                        case Left(err)   => Left(err)
                        case Right(env2) => loop(env2)

        loop(env)


    def evaluate(expr: Expr, env: Env): Either[RuntimeError, (Value, Env)] = expr match
        case Literal(v) => Right((v, env))
        case Grouping(e) => evaluate(e, env)
        case Unary(op, right) =>
            evaluate(right, env).flatMap { (value, _) =>
                (op.tokenType, value) match
                    case (BANG, v) => Right((Bool(!isTruthy(v)), env))
                    case (MINUS, Num(n)) => Right((Num(-n), env))
                    case (MINUS, _) => Left(RuntimeError(op, "Operand must be a number."))
                    case _ => Left(RuntimeError(op, "Unknown unary operator."))
            }
        case Binary(left, op, right) =>
            for
                (l, env1) <- evaluate(left, env)
                (r, env2) <- evaluate(right, env1)
                result <- applyBinary(op, l, r)
            yield (result, env2)
        
        case Logical(left, op, right) =>
            evaluate(left, env).flatMap { (l, env1) =>
                op.tokenType match
                    case OR  if isTruthy(l)  => Right((l, env1))   // already true: skip the right side
                    case AND if !isTruthy(l) => Right((l, env1))   // already false: skip the right side
                    case _                   => evaluate(right, env1)
            }
        
        case Variable(name) => env.get(name).map(v => (v, env))

        case Assign(name, expr) => 
            for
                (value, env1) <- evaluate(expr, env)
                env2          <- env1.assign(name, value)
            yield (value, env2)

        case Call(callee, paren, args) =>
            for
                (calleeVal, env1) <- evaluate(callee, env)
                (argVals, env2)  <- evalArgs(args, env1)
                (result, env3) <- callValue(calleeVal, paren, argVals, env2)
            yield (result, env3)
            
            

    private def evalArgs(args: List[Expr], env: Env): Either[RuntimeError, (List[Value], Env)] = 
        @tailrec
        def loop(remArgs: List[Expr], currEnv: Env, evalArgs: List[Value] = Nil)
            : Either[RuntimeError, (List[Value], Env)] =
            remArgs match
                case Nil => Right((evalArgs.reverse, currEnv))
                case a :: rem =>
                    evaluate(a, currEnv) match
                        case Right((v, e)) => loop(rem, e, v :: evalArgs)
                        case Left(err)     => Left(err)
        loop(args, env)

    private def callValue(callee: Value, paren: Token, args: List[Value], env: Env): Either[RuntimeError, (Value, Env)] =
        callee match
            case Value.Native(_, arity, fn) =>
                if arity >= 0 && args.length != arity then
                    Left(RuntimeError(paren, s"Expected $arity arguments but got ${args.length}."))
                else
                    fn(args).left.map(msg => RuntimeError(paren, msg)).map(v => (v, env))
            
            case Value.Fn(decl) =>
                val arity = decl.params.length
                if args.length != arity then
                    Left(RuntimeError(paren, s"Expected $arity arguments but got ${args.length}."))
                else
                    val scope = decl.params.zip(args).foldLeft(env.push()) {
                        case (e, (param, value)) => e.define(param.lexeme, value)
                    }
                    interpret(decl.body, scope) match
                        case Right(e)                     => Right((Value.Nil, restore(e, env)))
                        case Left(ReturnSignal(_, v, e))  => Right((v, restore(e, env)))
                        case Left(err: RuntimeError)      => Left(err)

            case _ =>
                Left(RuntimeError(paren, "Can only call functions and classes."))

    private def restore(after: Env, caller: Env): Env =
        Env(after.scopes.takeRight(caller.scopes.length))

    private def isTruthy(v: Value): Boolean = v match
        case Value.Nil     => false
        case Bool(b) => b
        case _             => true
    
    def applyBinary(op: Token, l: Value, r: Value): Either[RuntimeError, Value] = {
        (op.tokenType, l, r) match
            case (PLUS, Num(a), Num(b)) => Right(Num(a + b))
            case (PLUS, _, Str(b)) => Right(Str(l.toString() + b))
            case (PLUS, Str(a), _) => Right(Str(a + r.toString()))
            case (PLUS, _, _) => Left(RuntimeError(op, "Operands must be two numbers or include a string."))

            case (MINUS, Num(a), Num(b)) => Right(Num(a - b))
            case (STAR, Num(a), Num(b)) => Right(Num(a * b))
            case (SLASH, Num(a), Num(b)) => Right(Num(a / b))

            case (GREATER, Num(a), Num(b)) => Right(Bool(a > b))
            case (GREATER_EQUAL, Num(a), Num(b)) => Right(Bool(a >= b))
            case (LESS, Num(a), Num(b)) => Right(Bool(a < b))
            case (LESS_EQUAL, Num(a), Num(b)) => Right(Bool(a <= b))

            case (EQUAL_EQUAL, _, _) => Right(Value.Bool(l == r))
            case (BANG_EQUAL, _, _) => Right(Value.Bool(l != r))

            case _ => Left(RuntimeError(op, "Operands must be numbers."))
    }