import scala.annotation.tailrec

@tailrec
def sumList(list: List[Int], acc: Int = 0): Int = list match
  case Nil => acc
  case head :: tail => {
    sumList(tail, acc+head)
  }

def run(): Unit = {
  val list1: List[Int] = List(2, 6, 3, 3, 6, 7)

  println(sumList(list1))

  val list2: List[Int] = List()

  println(sumList(list2))
}

run()