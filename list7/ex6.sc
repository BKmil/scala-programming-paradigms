import cats.data.State

type Counter[A] = State[Int, A]

val increment: Counter[Int] =
  State(s => (s+1, s+1))

val decrement: Counter[Int] =
  State(s => (s-1, s-1))

val getValue: Counter[Int] = State(s => (s, s))

val program =
  for 
    _ <- increment
    _ <- increment
    _ <- decrement
    c <- getValue
  yield c

def run(): Unit = {
  println(program.run(2).value)
}

run()