import cats.data.State

def increment: State[Int, Int] =
  State(x => (x+1, x+1))


def run(): Unit = {
  val (newState, result) = increment.run(9).value
  println("State after increment: " + newState)
  println("Result: " + result)
}

run()