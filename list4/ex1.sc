def applyTwice(f: Int => Int, x: Int): Int =
  f(f(x))

def square(x: Int): Int =
  x*x

def run(): Unit = {
  println(applyTwice(square, 2))
  println(applyTwice(_ + 2, 2))
  println(applyTwice(x=>x-4, 2))
}

run()