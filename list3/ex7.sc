import scala.annotation.tailrec

@tailrec
def factorial(num: Int, fac: BigInt = 1): BigInt = num match
  case 1 => fac
  case _ => factorial(num-1, fac*num)

def run(): Unit = {
  val num1: Int = 4

  println(factorial(num1))

  val num2: Int = 10

  println(factorial(num2))
}

run()