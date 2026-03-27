lazy val lazyPrime: LazyList[Int] =
  def sieve(list: LazyList[Int]): LazyList[Int] = {
    list.head #:: sieve(list.filter(_ % list.head != 0))
  }
  sieve(LazyList.from(2))

def run(): Unit = {
  println(lazyPrime.take(12).toList)
  println(lazyPrime(10))
}

run()