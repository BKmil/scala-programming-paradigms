import scala.annotation.tailrec

@tailrec
def ifSorted(list: List[Int]): Boolean = list match
  case Nil | _::Nil => true
  case head :: tail => head <= tail.min() && ifSorted(tail)
    

def run(): Unit = {
  val list1: List[Int] = List(2, 3, 3, 6, 7)

  println(ifSorted(list1))

  val list2: List[Int] = List(2, 4, 3, 6, 7)

  println(ifSorted(list2))
}

run()