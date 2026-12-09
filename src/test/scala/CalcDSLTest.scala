import org.scalatest.funsuite.AnyFunSuite
import SintaxisDSL._

class CalcDSLTest extends AnyFunSuite {

  test("1. Operaciones básicas: suma, resta y multiplicación") {
    assert("5 + 3".evaluar() == Right(8))
    assert("10 - 4".evaluar() == Right(6))
    assert("3 * 7".evaluar() == Right(21))
  }

  test("2. Precedencia de operadores y paréntesis") {
    assert("2 + 3 * 4".evaluar() == Right(14))
    assert("(2 + 3) * 4".evaluar() == Right(20))
  }

  test("3. Azúcar sintáctico ++ se resuelve en el parser como Suma(e, Num(1))") {
    assert("++ 5".aAST() == Right(Suma(Num(5), Num(1))))
    assert("++ 5".evaluar() == Right(6))
    assert("++ ++ 5".evaluar() == Right(7))
  }

  test("4. Expresión combinada con azúcar sintáctico y precedencia") {
    assert("++ 4 + 3 * 2".evaluar() == Right(11))
  }

  test("5. Formateo seguro mediante Type Class Mostrable") {
    assert("10 + 5".evaluar().mostrar() == "OK -> Resultado entero: 15")
    assert(42.mostrar() == "Resultado entero: 42")
  }

  test("6. Casos límite y errores de sintaxis") {
    assert("".evaluar().isLeft)
    assert("5 + abc".evaluar().isLeft)
    assert("(2 + 3".evaluar().isLeft)
    assert("4 +".evaluar().isLeft)
  }
}