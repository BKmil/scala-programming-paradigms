import scala.annotation.tailrec

@tailrec
def fibonnaciNumber(num: Int, fib: Int = 1, prevFib: Int = 0): BigInt =
  require(num >= 1, "Number has to be >= 1")
  num match
  case 1 => fib
  case _ => fibonnaciNumber(num-1, fib+prevFib, fib)

@main
def run(): Unit = {
  val num1: Int = 2

  println(fibonnaciNumber(num1))

  val num2: Int = 8

  println(fibonnaciNumber(num2))
}

run()
