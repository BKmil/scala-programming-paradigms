def helloWorld(sample_array: Array[String]): Unit = {
  if !sample_array.isEmpty then
    println("Hello, " + sample_array(0) + "!")
  else
    println("Hello, world!")
}

@main
def run(): Unit = {
  val a1: Array[String] = Array("test", "test2", "test3")
  helloWorld(a1)

  val a2: Array[String] = Array()
  helloWorld(a2)
}

run()