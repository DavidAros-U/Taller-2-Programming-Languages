sealed trait Expr
case class Num(valor: Int) extends Expr
case class Suma(izq: Expr, der: Expr) extends Expr
case class Resta(izq: Expr, der: Expr) extends Expr
case class Mult(izq: Expr, der: Expr) extends Expr

object Interprete {
  def eval(expr: Expr): Int = expr match {
    case Num(n)      => n
    case Suma(i, d)  => eval(i) + eval(d)
    case Resta(i, d) => eval(i) - eval(d)
    case Mult(i, d)  => eval(i) * eval(d)
  }
}