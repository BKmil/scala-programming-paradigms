def lazyCartesianProduct[A, B](l1: LazyList[A], l2: LazyList[B]): LazyList[(A, B)] =
  for
    x <- l1
    y <- l2
  yield (x, y)

def run(): Unit = {
  println(lazyCartesianProduct(LazyList(2, 6, 7), LazyList(6, 7)).toList)
}

run()