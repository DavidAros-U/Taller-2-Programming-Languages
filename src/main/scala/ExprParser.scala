import scala.util.parsing.combinator.RegexParsers

object ExprParser extends RegexParsers {

  def expr: Parser[Expr] = term ~ rep("+" ~ term | "-" ~ term) ^^ {
    case primero ~ resto =>
      resto.foldLeft(primero) {
        case (acc, "+" ~ t) => Suma(acc, t)
        case (acc, "-" ~ t) => Resta(acc, t)
      }
  }

  def term: Parser[Expr] = factor ~ rep("*" ~ factor) ^^ {
    case primero ~ resto =>
      resto.foldLeft(primero) {
        case (acc, "*" ~ f) => Mult(acc, f)
      }
  }

  def factor: Parser[Expr] =
    "++" ~> factor ^^ { e => Suma(e, Num(1)) } | // Azúcar sintáctico: ++ e => e + 1
    "(" ~> expr <~ ")" |
    numero

  def numero: Parser[Expr] = """\d+""".r ^^ { n => Num(n.toInt) }

  def parsear(entrada: String): Either[String, Expr] = {
    parseAll(expr, entrada) match {
      case Success(ast, _) => Right(ast)
      case Failure(msg, _) => Left(s"Error de sintaxis: $msg")
      case Error(msg, _)   => Left(s"Error crítico: $msg")
    }
  }
}