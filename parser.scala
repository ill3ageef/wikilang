package wikilang

import scala.annotation.tailrec
import wikilang.TokenType.*

sealed trait Expr
final case class Binary(left : Expr, operator : Token, right : Expr) extends Expr
final case class Logical(left: Expr, operator: Token, right: Expr) extends Expr
final case class Call(callee : Expr, paren : Token, arguments : List[Expr]) extends Expr
final case class Grouping(expression : Expr) extends Expr
final case class Literal(value : Value) extends Expr
final case class Unary(operator : Token, right : Expr) extends Expr
final case class Variable(name : Token) extends Expr
final case class Assign(name : Token, value: Expr) extends Expr


sealed trait Stmnt
final case class Echo(expr: Expr) extends Stmnt
final case class Expression(expr: Expr) extends Stmnt
final case class Print(expr: Expr) extends Stmnt
final case class Var(name: Token, initializer: Expr) extends Stmnt
final case class Block(statements: List[Stmnt]) extends Stmnt
final case class If(condition: Expr, thenBranch: Stmnt, elseBranch: Option[Stmnt]) extends Stmnt
final case class While(condition: Expr, body: Stmnt) extends Stmnt
final case class Function(name: Token, params: List[Token], body: List[Stmnt]) extends Stmnt
final case class Return(keyword: Token, value: Expr) extends Stmnt

type Parsed[A] = Either[ParseError, (A, List[Token])]

object Parser:
    private val statementStarts: Set[TokenType] =
        Set(CLASS, FUN, VAR, FOR, IF, WHILE, PRINT, RETURN)

    def parse(tokens: List[Token]): Either[List[ParseError], List[Stmnt]] =
        @tailrec
        def loop(remTokens: List[Token],
                stmts: List[Stmnt] = Nil,
                errors: List[ParseError] = Nil): Either[List[ParseError], List[Stmnt]] =
            if remTokens.head.tokenType == EOF then
                if errors.isEmpty then Right(stmts.reverse)
                else Left(errors.reverse)
            else declaration(remTokens) match
                case Right((stmnt, rest)) => loop(rest, stmnt :: stmts, errors)
                case Left(err) =>
                    loop(synchronize(err.remaining), stmts, err :: errors)

        loop(tokens)

    def consume(tokens: List[Token], tt: TokenType, message: String)
      : Either[ParseError, List[Token]] =
        if tokens.head.tokenType == tt then Right(tokens.tail)
        else Left(ParseError(tokens.head, message, tokens))

    def synchronize(tokens: List[Token]): List[Token] =
        @tailrec
        def loop(rest: List[Token]): List[Token] = rest.head.tokenType match
            case SEMICOLON => rest.tail
            case EOF => rest
            case t if statementStarts.contains(t) => rest
            case _ => loop(rest.tail)

        tokens.head.tokenType match
            case EOF => tokens        // never step past EOF
            case SEMICOLON => tokens.tail  // the bad token was the ';' itself
            case _ => loop(tokens.tail)

    def declaration(tokens: List[Token]): Parsed[Stmnt] =
        tokens.head.tokenType match
            case FUN => funDeclaration(tokens.tail)
            case VAR => varDeclaration(tokens.tail)
            case _ => statement(tokens)

    def statement(tokens: List[Token]): Parsed[Stmnt] =
        tokens.head.tokenType match
            case PRINT  => printStatement(tokens.tail)
            case LEFT_BRACE  => blockStatement(tokens.tail)
            case IF => ifStatement(tokens.tail)
            case RETURN  => returnStatement(tokens)
            case WHILE => whileStatement(tokens.tail)
            case FOR => forStatement(tokens.tail)
            case _      => expressionStatement(tokens)

    def varDeclaration(tokens: List[Token]): Parsed[Stmnt] =
        val name = tokens.head
        for
            afterName         <- consume(tokens, IDENTIFIER, "Expect variable name.")
            (init, afterInit) <- initializer(afterName)
            rest              <- consume(afterInit, SEMICOLON, "Expect ';' after variable declaration.")
        yield (Var(name, init), rest)

    private def initializer(tokens: List[Token]): Parsed[Expr] =
        if tokens.head.tokenType == EQUAL then expression(tokens.tail)
        else Right((Literal(Value.Nil), tokens))

    def funDeclaration(tokens: List[Token]): Parsed[Stmnt] =
        val name = tokens.head
        for
            afterName <- consume(tokens, IDENTIFIER, "Expect function name.")
            afterLParen <- consume(afterName, LEFT_PAREN, "Expect '(' after function name.")
            (params, afterParams) <- parameters(afterLParen)
            afterRParen           <- consume(afterParams, RIGHT_PAREN, "Expect ')' after parameters.")
            afterLBrace           <- consume(afterRParen, LEFT_BRACE, "Expect '{' before function body.")
            (body, rest)          <- blockStatements(afterLBrace)  
        yield (Function(name, params, body), rest)

    private def parameters(tokens: List[Token]): Parsed[List[Token]] =
        @tailrec
        def loop(params: List[Token], rest: List[Token]): Parsed[List[Token]] =
            val t = rest.head
            if t.tokenType != IDENTIFIER then
                Left(ParseError(t, "Expect parameter name.", rest))
            else
                val after = rest.tail
                if after.head.tokenType == COMMA then loop(t :: params, after.tail)
                else Right(((t :: params).reverse, after))

        if tokens.head.tokenType == RIGHT_PAREN then Right((Nil, tokens))   // fun f()
        else loop(Nil, tokens)

    
    def printStatement(tokens: List[Token]): Parsed[Stmnt] = 
        for
            (value, after)  <- expression(tokens)
            rest            <- consume(after, SEMICOLON, "Expect ';' after value.")
        yield (Print(value), rest)

    def blockStatements(tokens: List[Token]): Parsed[List[Stmnt]] =
        @tailrec
        def loop(rest: List[Token], stmts: List[Stmnt]): Parsed[List[Stmnt]] =
            rest.head.tokenType match
                case RIGHT_BRACE | EOF =>
                    consume(rest, RIGHT_BRACE, "Expect '}' after block.")
                        .map(after => (stmts.reverse, after))
                case _ =>
                    declaration(rest) match
                        case Right((stmnt, after)) => loop(after, stmnt :: stmts)
                        case Left(err)             => Left(err)
        loop(tokens, Nil)
    
    def blockStatement(tokens: List[Token]): Parsed[Stmnt] =
        blockStatements(tokens).map((stmts, rest) => (Block(stmts), rest))

    def ifStatement(tokens: List[Token]): Parsed[Stmnt] = 
        for
            afterLParen     <- consume(tokens, LEFT_PAREN, "Expect '(' after 'if'.")
            (cond, afterCond) <- expression(afterLParen)
            afterRParen     <- consume(afterCond, RIGHT_PAREN, "Expect ')' after condition.")
            (thenB, afterThen) <- statement(afterRParen)
            (elseB, rest)      <- elseBranch(afterThen)
        yield (If(cond, thenB, elseB), rest)

    private def elseBranch(tokens: List[Token]): Parsed[Option[Stmnt]] =
        if tokens.head.tokenType == ELSE then
            statement(tokens.tail).map((s, rest) => (Some(s), rest))
        else Right((None, tokens))

    def returnStatement(tokens: List[Token]): Parsed[Stmnt] = 
        val keyword = tokens.head
        for
            (value, afterValue) <- optionalExpr(tokens.tail, SEMICOLON)
            rest <- consume(afterValue, SEMICOLON, "Expect ';' after return value.")
        yield (Return(keyword, value.getOrElse(Literal(Value.Nil))), rest)

    def whileStatement(tokens: List[Token]): Parsed[Stmnt] = 
        for
            afterLParen     <- consume(tokens, LEFT_PAREN, "Expect '(' after 'while'.")
            (cond, afterCond) <- expression(afterLParen)
            afterRParen     <- consume(afterCond, RIGHT_PAREN, "Expect ')' after condition.")
            (body, rest) <- statement(afterRParen)
        yield (While(cond, body), rest)

    def forStatement(tokens: List[Token]): Parsed[Stmnt] = 
        for
            afterLParen     <- consume(tokens, LEFT_PAREN, "Expect '(' after 'for'.")
            (init, afterInit) <- forInitializer(afterLParen)
            (cond, afterCond) <- optionalExpr(afterInit, SEMICOLON)
            afterSemi         <- consume(afterCond, SEMICOLON, "Expect ';' after loop condition.")
            (incr, afterIncr) <- optionalExpr(afterSemi, RIGHT_PAREN)
            afterRParen     <- consume(afterIncr, RIGHT_PAREN, "Expect ')' after for clauses.")
            (body, rest) <- statement(afterRParen)
        yield (desugarFor(init, cond, incr, body), rest)

    
    private def forInitializer(tokens: List[Token]): Parsed[Option[Stmnt]] =
        tokens.head.tokenType match
            case SEMICOLON => Right((None, tokens.tail))
            case VAR       => varDeclaration(tokens.tail).map((s, rest) => (Some(s), rest))
            case _         => expressionStatement(tokens).map((s, rest) => (Some(s), rest))
    
    private def optionalExpr(tokens: List[Token], terminator: TokenType): Parsed[Option[Expr]] =
        if tokens.head.tokenType == terminator then Right((None, tokens))
        else expression(tokens).map((e, rest) => (Some(e), rest))

    private def desugarFor(init: Option[Stmnt], cond: Option[Expr],
                       incr: Option[Expr], body: Stmnt): Stmnt =
        val withIncr = incr.fold(body)(i => Block(List(body, Expression(i))))
        val loop     = While(cond.getOrElse(Literal(Value.Bool(true))), withIncr)
        init.fold(loop)(i => Block(List(i, loop)))

    def expressionStatement(tokens: List[Token]): Parsed[Stmnt] = 
        for
            (expr, after)   <- expression(tokens)
            rest            <- consume(after, SEMICOLON, "Expect ';' after expression.")
        yield (Expression(expr), rest)


    def leftAssoc(operand: List[Token] => Parsed[Expr], 
                  ops: Set[TokenType],
                  make: (Expr, Token, Expr) => Expr = Binary.apply)
                 (tokens: List[Token]): Parsed[Expr] =
        @tailrec
        def loop(left: Expr, rest: List[Token]): Parsed[Expr] = rest match
            case op :: tail if ops.contains(op.tokenType) => 
                operand(tail) match
                    case Right((right, after)) => loop(make(left, op, right), after)
                    case Left(err)             => Left(err)
            case _ => Right((left, rest))

        operand(tokens).flatMap((l, rest) => loop(l, rest))

    def expression(tokens: List[Token]): Parsed[Expr] = assignment(tokens)
    
    def assignment(tokens: List[Token]): Parsed[Expr] = 
        or(tokens).flatMap { (target, rest) =>
            rest match {
                case eq::afterEq if eq.tokenType == EQUAL =>
                    assignment(afterEq).flatMap { (value, after) =>
                        target match {
                            case Variable(name) => Right((Assign(name, value), after))
                            case _ => Left(ParseError(eq, "Invalid assignment target.", rest))
                        }
                    }
                case _ => Right((target, rest))
            }
        }
    
    def or(tokens: List[Token]): Parsed[Expr]  = leftAssoc(and, Set(OR), Logical.apply)(tokens)
    def and(tokens: List[Token]): Parsed[Expr] = leftAssoc(equality, Set(AND), Logical.apply)(tokens)

    def equality(tokens: List[Token]): Parsed[Expr] = leftAssoc(comparison, Set(BANG_EQUAL, EQUAL_EQUAL))(tokens)
    def comparison(tokens: List[Token]): Parsed[Expr] = leftAssoc(term, Set(GREATER, GREATER_EQUAL, LESS, LESS_EQUAL))(tokens)
    def term(tokens: List[Token]): Parsed[Expr] = leftAssoc(factor, Set(MINUS, PLUS))(tokens)
    def factor(tokens: List[Token]): Parsed[Expr] = leftAssoc(unary, Set(SLASH, STAR))(tokens)

    def unary(tokens: List[Token]): Parsed[Expr] = tokens match
        case op :: rest if op.tokenType == BANG || op.tokenType == MINUS =>
            unary(rest).map((right, after) => (Unary(op, right), after))
        case _ => call(tokens)

    def call(tokens: List[Token]): Parsed[Expr] =
        @tailrec
        def loop(expr: Expr, rest: List[Token]): Parsed[Expr] = rest match
            case lp :: afterLParen if lp.tokenType == LEFT_PAREN =>
                finishCall(expr, afterLParen) match
                    case Right((callExpr, after)) => loop(callExpr, after)
                    case Left(err)                => Left(err)
            case _ => Right((expr, rest))

        primary(tokens).flatMap((e, rest) => loop(e, rest))

    private def finishCall(callee: Expr, tokens: List[Token]): Parsed[Expr] =
        for
            (args, afterArgs) <- arguments(tokens)
            _                 <- Either.cond(args.size < 255, (), 
                                    ParseError(afterArgs.head, "Can't have more than 255 arguments.", afterArgs.tail))
            paren              = afterArgs.head
            rest              <- consume(afterArgs, RIGHT_PAREN, "Expect ')' after arguments.")
        yield (Call(callee, paren, args), rest)

    private def arguments(tokens: List[Token]): Parsed[List[Expr]] =
        @tailrec
        def loop(args: List[Expr], rest: List[Token]): Parsed[List[Expr]] =
            expression(rest) match
                case Left(err) => Left(err)
                case Right((arg, after)) =>
                    if after.head.tokenType == COMMA then loop(arg :: args, after.tail)
                    else Right(((arg :: args).reverse, after))

        if tokens.head.tokenType == RIGHT_PAREN then Right((Nil, tokens))   // f()
        else loop(Nil, tokens)

    def primary(tokens: List[Token]): Parsed[Expr] = {
        val t = tokens.head
        val rest = tokens.tail

        t.tokenType match
            case FALSE => Right((Literal(Value.Bool(false)), rest))
            case TRUE => Right((Literal(Value.Bool(true)), rest))
            case NIL => Right((Literal(Value.Nil), rest))
            
            case IDENTIFIER => Right((Variable(t), rest))

            case NUMBER | STRING => Right((Literal(t.literal.get), rest))

            case LEFT_PAREN =>
                for
                    (inner, after) <- expression(rest)
                    afterParen     <- consume(after, RIGHT_PAREN, "Expect ')' after expression.")
                yield (Grouping(inner), afterParen)

            case _ => Left(ParseError(t, "Expect expression.", tokens))
    }

object ASTPrinter:
    def print(e : Expr) : String = e match
        case Binary(l, op, r) => parens(op.lexeme, l, r)
        case Logical(l, op, r) => parens(op.lexeme, l, r)
        case Grouping(inner) => parens("group", inner)
        case Literal(v) => v.toString
        case Unary(op, r) => parens(op.lexeme, r)
        case Variable(name) => name.lexeme
        case Assign(name, v) => s"(${name.lexeme} = ${v.toString})"
        case Call(c, _, a) => s"$c(${a.map(print)})"

    private def parens(name: String, exprs: Expr*): String =
        exprs.map(print).mkString(s"($name ", " ", ")")