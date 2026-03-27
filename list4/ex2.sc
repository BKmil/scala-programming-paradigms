def createMultiplier(factor: Int): Int => Int =
  (x: Int) => x * factor

def run(): Unit = {
  val double = createMultiplier(2)
  val triple = createMultiplier(3)
  val negative = createMultiplier(-1)

  println(double(4))
  println(triple(4))
  println(negative(4))
}

run()