import scala.annotation.tailrec

def makeString(list: List[String], sep: Char): String = list match
  case Nil => ""
  case h::Nil => h
  case h::t => h + sep + makeString(t, sep)

@main
def run(): Unit = {
  val list1: List[String] = List("dsa", "heag", "lhm")

  println(makeString(list1, '/'))

  val list2: List[String] = List("popopopo", "f")

  println(makeString(list2, ','))
}

run()
