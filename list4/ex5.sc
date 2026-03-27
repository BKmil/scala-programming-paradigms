def compose[A](f: A => A, g: A => A)(x: A): A =
  g(f(x))

def square(x: Int): Int = x*x
  
def half(x: Int): Int = x/2

def run(): Unit = {
  println(compose(square, half)(10))
  println(compose(half, square)(10))
  println(compose(half, half)(9))
  println(compose(square, square)(9))
}

run()