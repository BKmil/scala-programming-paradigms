sealed trait Animal {
  def name(): String
  def introduce(): Unit = println("Hello, I am " + name())
}

trait CanSwim {
  def swim(): Unit = println("Swimming...")
}

trait CanClimb {
  def climb(): Unit = println("Climbing...")
}

class Fish() extends Animal with CanSwim {
  override def name(): String = "Fish"
}

class Monkey() extends Animal with CanClimb {
  override def name(): String = "Monkey"
}

class Otter() extends Animal with CanSwim with CanClimb {
  override def name(): String = "Otter"
}

def run(): Unit = {
  val fish = new Fish()
  val monkey = new Monkey() with CanSwim
  val otter = new Otter()

  val animals: List[Animal] = List(fish, monkey, otter)

  for(animal<-animals)
    animal.introduce()

    animal match
      case s: CanSwim => s.swim()
      case _ => ()

    animal match
      case c: CanClimb => c.climb()
      case _ => ()
}


@main
def main(): Unit = {
  run()
}