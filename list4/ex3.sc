def squareList(numbers: List[Int]): List[Int] =
  numbers.map(x => x*x)

def run(): Unit = {
  val list1: List[Int] = List(1, 2, 3, 4, 5)
  val list2: List[Int] = List(0, -2, 10, 6, 7)
  val list3: List[Int] = List()
  
  println(squareList(list1))
  println(squareList(list2))
  println(squareList(list3))
}

run()