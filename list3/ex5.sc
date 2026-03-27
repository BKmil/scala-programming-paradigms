def mergeTwoAtOnce[A](list1: List[A], list2: List[A]): List[A] = (list1, list2) match
  case (Nil, _) => list2
  case (_, Nil) => list1
  case (a1 :: Nil, a2 :: b2 :: t2) => a1 :: a2 :: b2 :: t2 // if list1 is odd
  case (a1 :: b1 :: t1, a2 :: Nil) => a1 :: b1 :: a2 :: t1 // if list2 is odd
  case (a1 :: b1 :: t1, a2 :: b2 :: t2) => a1 :: b1 :: a2 :: b2 :: mergeTwoAtOnce(t1, t2)


def run(): Unit = {
  val list1: List[Int] = List(0, 1, 4, 5, 8)
  val list2: List[Int] = List(2, 3, 6, 7, 9, 10)

  println(mergeTwoAtOnce(list1, list2))
}

run()