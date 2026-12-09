import SintaxisDSL._

object Main extends App {
  println("=== Prototipo CalcDSL (Taller02) ===\n")

  val ejemplos = List(
    "2 + 3 * 4",
    "(2 + 3) * 4",
    "++ 4 + 3 * 2",
    "++ ++ 5",
    "10 - 3 - 2",
    "5 + abc"
  )

  for (exp <- ejemplos) {
    val ast = exp.aAST()
    val res = exp.evaluar()
    println(s"Entrada:   $exp")
    println(s"AST:       $ast")
    println(s"Salida:    ${res.mostrar()}")
    println("-" * 45)
  }
}