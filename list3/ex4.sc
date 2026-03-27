def mergeAlternate[A](list1: List[A], list2: List[A]): List[A] = (list1, list2) match
  case (Nil, _) => list2
  case (_, Nil) => list1
  case (h1 :: t1, h2 :: t2) => h1 :: h2 :: mergeAlternate(t1, t2)


def run(): Unit = {
  val list1: List[Int] = List(0, 2, 4, 6, 8)
  val list2: List[Int] = List(1, 3, 5, 7, 9)

  println(mergeAlternate(list1, list2))
}

run()