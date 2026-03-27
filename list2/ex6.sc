import scala.annotation.tailrec

def multiplyList(list: List[Int]): Int = {

  @tailrec
  def recursiveLoop(list: List[Int], i: Int, total_sum: Int): Int = {
    var sum: Int = total_sum
    
    if list(i) % 2 == 1 then
      if(sum == 0) sum = 1 
      sum *= list(i)

    if i > 0 then  recursiveLoop(list, i-1, sum)
    else sum

  }
  if list.nonEmpty then
    recursiveLoop(list, list.length-1, 0)

  else 0
}

@main
def run(): Unit = {
  val list1: List[Int] = List(2, 6, 3, 3, 6, 7)

  println(multiplyList(list1))

  val list2: List[Int] = List()

  println(multiplyList(list2))
}

run()
