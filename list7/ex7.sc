import cats.data.Validated
import cats.data.Validated.{Valid, Invalid}
import cats.syntax.apply._

def validateAge(age: Int): Validated[List[String], Int] =
  age match
    case a if a >= 0 => Valid(a)
    case _ => Invalid(List("Age must be non-negative!"))

def validateEmail(email: String): Validated[List[String], String]  =
  email match
    case e if e.contains("@") => Valid(e)
    case _ => Invalid(List("Email must contain '@'!"))

def validateUser(age: Int, email: String) =
  (validateAge(age), validateEmail(email)).mapN((a, e) => (a, e))

def run(): Unit = {
  println(validateUser(20, "example@ex.com"))
  println(validateUser(-20, "example@ex.com"))
  println(validateUser(20, "exampleex.com"))
  println(validateUser(-20, "exampleex.com"))
}

run()