import scala.annotation.tailrec

def reverseRegular(list: List[Int]): List[Int] = list match
  case Nil => Nil
  case head :: tail => reverseRegular(tail) :+ head

@tailrec
def reverseTail(list: List[Int], acc: List[Int] = Nil): List[Int] = list match
  case Nil => acc
  case head :: tail => {
    println(tail)
    reverseTail(tail, head :: acc)
  }

def run(): Unit = {
  val list1: List[Int] = List(2, 6, 3, 3, 6, 7)

  //println(reverseRegular(list1))
  println(reverseTail(list1))

  val list2: List[Int] = List()

  //println(reverseRegular(list2))
  //println(reverseTail(list2))
}

run()