def divide(x: Int, y: Int): Option[Int] =
  y match
    case 0 => None
    case _ => Some(x / y)

def run(): Unit = {
  println(divide(12, 3))
  println(divide(10, 0))
}

run()