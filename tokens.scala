package wikilang


enum Value:
    case Str(value: String)
    case Num(value: Double)
    case Bool(value: Boolean)
    case ListV(items: List[Value])
    case Native(name: String, arity: Int, fn: List[Value] => Either[String, Value])
    case Fn(decl: Function)
    case Nil

    override def toString: String = this match
        case Value.Str(s)  => s
        case Value.Num(n)  => if n % 1 == 0 then n.toLong.toString else n.toString
        case Value.Bool(b) => b.toString
        case Value.ListV(vs) => s"[${vs.mkString(", ")}]"
        case Value.Native(n, a, f) => "<native fn>"
        case Value.Fn(d) => s"<fn ${d.name.lexeme}>"
        case Value.Nil     => "nil"

case class Token(
    tokenType : TokenType,
    lexeme : String,
    literal : Option[Value],
    line : Int
): 
    override def toString() : String = 
        s"$tokenType $lexeme ${literal.getOrElse("None")}"


enum TokenType:
    // Single-character tokens
    case LEFT_PAREN, RIGHT_PAREN, LEFT_BRACE, RIGHT_BRACE,
        COMMA, DOT, MINUS, PLUS, SEMICOLON, SLASH, STAR

    // One or two character tokens
    case BANG, BANG_EQUAL,
        EQUAL, EQUAL_EQUAL,
        GREATER, GREATER_EQUAL,
        LESS, LESS_EQUAL

    // Literals
    case IDENTIFIER, STRING, NUMBER

    // Keywords
    case AND, CLASS, ELSE, FALSE, FUN, FOR, IF, NIL, OR,
        PRINT, RETURN, SUPER, THIS, TRUE, VAR, WHILE

    // End of input
    case EOF

import TokenType._

val keywords: Map[String, TokenType] = Map(
  "and" -> AND, "class" -> CLASS, "else" -> ELSE,
  "false" -> FALSE, "for" -> FOR, "fun" -> FUN,
  "if" -> IF, "nil" -> NIL, "or" -> OR,
  "print" -> PRINT, "return" -> RETURN, "super" -> SUPER,
  "this" -> THIS, "true" -> TRUE, "var" -> VAR,
  "while" -> WHILE
)

// In the scanner:
//keywords.getOrElse(text, IDENTIFIER)