def sumArray(sample_array: Array[Int]): Int = {
  sample_array.sum
}

@main
def run(): Unit = {
  val a1: Array[Int] = Array(6, 7, 54)
  println(sumArray(a1))

  val a2: Array[Int] = Array()
  println(sumArray(a2))
}

run()