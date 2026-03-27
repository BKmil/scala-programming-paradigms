lazy val fibbonaci: LazyList[Int] = {
  def fib(a: Int, b: Int): LazyList[Int] = {
    a #:: fib(b, a+b)
  }
  fib(1, 1)
}

def run(): Unit = {
  println(fibbonaci(120))
  println(fibbonaci.take(10).toList)
}

run()