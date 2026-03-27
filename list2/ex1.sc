def sumList(list: List[Int]): Int = {
  var sum: Int = 0

  for i <- list do {
    if i % 2 == 1 then
      sum += i
  }

  sum
}

@main
def run(): Unit = {
  val list1: List[Int] = List(2, 6, 3, 3, 6, 7)

  println(sumList(list1))

  val list2: List[Int] = List()

  println(sumList(list2))
}

run()
