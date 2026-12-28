package wikilang

import scala.annotation.tailrec
import wikilang.TokenType.*

// What scanning one step produces
case class Step(
  next: Int,                  // position to continue from
  line: Int,                  // line number after this step
  token: Option[Token],       // None for whitespace/comments
  error: Option[ScanError]    // Some if something went wrong
)

object Scanner:
    def scan(source: String): (List[Token], List[ScanError]) = {

        def peekAt(i: Int): Char =
            if i < source.length && i >= 0 then source(i) else '\u0000'

        def scanOne(start: Int, line: Int): Step = {
            def token(t: TokenType, len: Int, lit: Option[Value] = None) =
                Step(start + len, line,
                    Some(Token(t, source.substring(start, start + len), lit, line)), None)

            def skip(len: Int, newLine: Int = line) =
                Step(start + len, newLine, None, None)
            def next = peekAt(start + 1)

            def scanString(start: Int, line: Int): Step =
                val end = source.indexOf('"', start + 1)
                if end == -1 then
                    Step(source.length, line, None,
                        Some(ScanError(line, "Unterminated string.")))
                else
                    val lexeme = source.substring(start, end + 1)   // includes quotes
                    val value  = source.substring(start + 1, end)   // between quotes
                    Step(end + 1, line + value.count(_ == '\n'),
                        Some(Token(STRING, lexeme, Some(Value.Str(value)), line)), None)
            
            def scanNumber(start: Int, line: Int): Step =
                def endOfDigits(from: Int): Int =
                    val idx = source.indexWhere(c => !isDigit(c), from)
                    if idx == -1 then source.length else idx

                val intEnd = endOfDigits(start)
                val finalEnd =
                    if peekAt(intEnd) == '.' && isDigit(peekAt(intEnd + 1)) then
                    endOfDigits(intEnd + 1)
                    else intEnd

                val text = source.substring(start, finalEnd)
                token(NUMBER, finalEnd - start, Some(Value.Num(text.toDouble)))
            
            def scanIdentifier(start: Int, line: Int): Step =
                val idx = source.indexWhere(c => !isAlphaNumeric(c), start)
                val end = if idx == -1 then source.length else idx

                val text = source.substring(start, end)
                token(keywords.getOrElse(text, IDENTIFIER), end - start)

            def isDigit(c: Char) = c >= '0' && c <= '9'
            def isAlpha(c: Char) =
                (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_'
            
            def isAlphaNumeric(c: Char) = isAlpha(c) || isDigit(c)
            

            source(start) match {
                case '(' => token(LEFT_PAREN, 1)
                case ')' => token(RIGHT_PAREN, 1)
                case '{' => token(LEFT_BRACE, 1)
                case '}' => token(RIGHT_BRACE, 1)
                case ',' => token(COMMA, 1)
                case '.' => token(DOT, 1)
                case '-' => token(MINUS, 1)
                case '+' => token(PLUS, 1)
                case ';' => token(SEMICOLON, 1)
                case '*' => token(STAR, 1)
                

                case '!' => if next == '=' then token(BANG_EQUAL, 2) else token(BANG, 1)
                case '=' => if next == '=' then token(EQUAL_EQUAL, 2) else token(EQUAL, 1)
                case '<' => if next == '=' then token(LESS_EQUAL, 2) else token(LESS, 1)
                case '>' => {
                    if next == '=' then token(GREATER_EQUAL, 2) else token(GREATER, 1)
                }

                case '/' if next == '/' =>
                    val end = source.indexOf('\n', start)
                    skip((if end == -1 then source.length else end) - start)
                case '/' => token(SLASH, 1)

                case ' ' | '\r' | '\t' => skip(1)
                case '\n' => skip(1, line + 1)

                case '"' => scanString(start, line)                  // Step 4
                case c if isDigit(c) => scanNumber(start, line)      // Step 5
                case c if isAlpha(c) => scanIdentifier(start, line)  // Step 6

                case c => Step(start + 1, line, None,
                            Some(ScanError(line, s"Unexpected character '$c'.")))
            }
        }

        @tailrec
        def loop(pos: Int, line: Int,
                    tokens: List[Token], errors: List[ScanError])
            : (List[Token], List[ScanError]) =
            if pos >= source.length then
                ((Token(EOF, "", None, line) :: tokens).reverse, errors.reverse)
            else
                val s = scanOne(pos, line)
                loop(s.next, s.line, s.token.toList ++ tokens, s.error.toList ++ errors)

        loop(0, 1, Nil, Nil)
    }