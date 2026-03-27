import scala.annotation.tailrec

def functionNth(n: Int): Int =
  if(n <= 1) {-2}
  else {(n-1) * functionNth(n-1) + 3}

@main
def run(): Unit = {
  val num1: Int = 2

  println(functionNth(num1))

  val num2: Int = 6

  println(functionNth(num2))
}

run()
