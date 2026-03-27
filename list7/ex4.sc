import scala.util.Try

def applyFunction[A, B](x: A, f: A => B): Unit = {
  println(f(x))
}

def isEven(x: Int): Boolean =
  x % 2 == 0

def parseInt(s: String): Try[Int] = {
  Try(s.toInt)
}

def run(): Unit = {
  applyFunction(5, isEven)
  applyFunction("6187", parseInt)
}

run()