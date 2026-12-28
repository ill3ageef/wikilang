package wikilang

sealed trait WLError
case class ScanError(line: Int, message: String) extends WLError
case class ParseError(token: Token, message: String, remaining: List[Token]) extends WLError

sealed trait Interrupt
case class RuntimeError(token: Token, message: String) extends WLError with Interrupt
case class ReturnSignal(keyword: Token, value: Value, env: Env) extends Interrupt

enum Outcome:
  case Ok, CompileError, RuntimeFailure

object Errors:
  private val RED   = "\u001b[31m"
  private val RESET = "\u001b[0m"

  def format(err: WLError): String = err match
    case ScanError(line, msg) =>
      s"[line $line] Error: $msg"
    case ParseError(t, msg, _) =>
      val where = if t.tokenType == TokenType.EOF then "at end" else s"at '${t.lexeme}'"
      s"[line ${t.line}] Error $where: $msg"
    case RuntimeError(t, msg) =>
      val where = if t.tokenType == TokenType.EOF then "at end" else s"at '${t.lexeme}'"
      s"[line ${t.line}] Error $where: $msg"

  def report(err: WLError): Unit =
    System.err.println(s"$RED${format(err)}$RESET")