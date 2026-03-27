def splitAtPivot[A](list: List[A], p: A => Boolean): (List[A], List[A]) =

  @annotation.tailrec
  def loop(remaining: List[A], before: List[A]): (List[A], List[A]) = remaining match
    case Nil => (before, Nil)
    case h::t =>
      if(p(h)) then (before.reverse, remaining)
      else loop(t, h::before)

  loop(list, Nil)

def isBiggerThan3(x: Int): Boolean = x>3
def isOdd(x: Int): Boolean = x%2 != 0

def run(): Unit = {
  val list1: List[Int] = List(1, 2, 3, 4, 5)
  val list2: List[Int] = List(0, -2, 10, 6, 7)
  val list3: List[Int] = List()

  println(splitAtPivot(list1, isBiggerThan3))
  println(splitAtPivot(list2, isOdd))
  println(splitAtPivot(list3, isOdd))
}

run()