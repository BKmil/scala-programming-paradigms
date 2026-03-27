object MyObject:
  def method(): Int = // returns type Int
    val x = 2 * 5
    x + 3

@main
def run(): Unit =
  println(MyObject.method()) // prints 13

run()