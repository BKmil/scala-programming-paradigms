def multiplyList(list: List[Int]): Int = {
  var sum: Int = 0
  
  for i <- list do {
    if(sum == 0) sum = 1
    if i % 2 == 1 then
      sum *= i
  }

  sum
}

@main
def run(): Unit = {
  val list1: List[Int] = List(2, 6, 3, 3, 6, 7)

  println(multiplyList(list1))

  val list2: List[Int] = List()

  println(multiplyList(list2))
}

run()
