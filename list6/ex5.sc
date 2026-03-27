lazy val lazyPrime: LazyList[Int] =
  def sieve(list: LazyList[Int]): LazyList[Int] = {
    list.head #:: sieve(list.filter(_ % list.head != 0))
  }
  sieve(LazyList.from(2))

def nPrime(n: Int): Int = {
  lazyPrime.drop(n-1).head
  //lazyPrime(n-1)??
}

def run(): Unit = {
  println(nPrime(12))
  println(nPrime(10))
}

run()