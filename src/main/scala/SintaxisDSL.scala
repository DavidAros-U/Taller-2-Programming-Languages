trait Mostrable[A] {
  def formatear(valor: A): String
}

object Mostrable {
  implicit val mostrableInt: Mostrable[Int] = new Mostrable[Int] {
    def formatear(valor: Int): String = s"Resultado entero: $valor"
  }

  implicit val mostrableResultado: Mostrable[Either[String, Int]] =
    new Mostrable[Either[String, Int]] {
      def formatear(res: Either[String, Int]): String = res match {
        case Right(n)  => s"OK -> Resultado entero: $n"
        case Left(err) => s"FALLO -> $err"
      }
    }
}

object SintaxisDSL {
  implicit class StringCalcOps(val texto: String) extends AnyVal {
    def aAST(): Either[String, Expr] = ExprParser.parsear(texto)

    def evaluar(): Either[String, Int] = {
      ExprParser.parsear(texto).map(ast => Interprete.eval(ast))
    }
  }

  implicit class MostrableOps[A](val valor: A) extends AnyVal {
    def mostrar()(implicit m: Mostrable[A]): String = m.formatear(valor)
  }
}