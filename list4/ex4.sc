def createMultiplierRec(n: Int): Int => Int =
  (x: Int) =>
    @annotation.tailrec
    def recMultiply(acc: Int = 0, count: Int = n): Int = count match
    case 0 => acc
    case _ => recMultiply(acc+x, count-1)
    
    recMultiply()

def run(): Unit = {
  val double = createMultiplierRec(2)
  val triple = createMultiplierRec(3)
  val negative = createMultiplierRec(-2)

  println(double(4))
  println(triple(4))
  println(negative(4))
}

run()