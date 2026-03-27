import scala.util.Try

def parseInt(s: String): Try[Int] = {
  Try(s.toInt)
}
  

def run(): Unit = {
  println(parseInt("6767"))
  println(parseInt("52d"))
}

run()