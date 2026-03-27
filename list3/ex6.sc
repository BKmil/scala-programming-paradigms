import scala.annotation.tailrec

@tailrec
def ifDescending(list: List[Int]): Boolean = list match
  case Nil | _::Nil => true
  case head :: tail => head > tail.max() && ifDescending(tail)


def run(): Unit = {
  val list1: List[Int] = List(8, 7, 5, 3, 2)

  println(ifDescending(list1))

  val list2: List[Int] = List(7, 6, 5, 6, 7)

  println(ifDescending(list2))
}

run()