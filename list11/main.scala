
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

// LAB 11

trait CanDoTricks {
  def trick(): Unit = println("Performing a trick...")
}

trait Cage[+A] {
  def getAnimal: A

  def printOccupantName: A =
    val animal: A = getAnimal
    animal match
      case a: Animal => println("Animal name: " + a.name())
      case _ => ()
    animal
}

trait Trainer[-A] {
  def performTricks(animal: A): Unit

  def train(animal: A): Unit =
    animal match
      case a: Animal => println("Animal trained: " + a.name())
      case _ => println("Not an animal")
}

class AnimalTrainer extends Trainer[Animal] {
  override def performTricks(animal: Animal): Unit = {
    animal match
      case t: CanDoTricks => t.trick()
      case _ => println(animal.name() + " is not smart enough")
  }
}

class FishCage extends Cage[Fish] {
  override def getAnimal: Fish = {
    new Fish
  }
}

// END OF LAB 11

class Fish extends Animal with CanSwim {
  override def name(): String = "Fish"
}

class Monkey extends Animal with CanClimb {
  override def name(): String = "Monkey"
}

class Otter extends Animal with CanSwim with CanClimb {
  override def name(): String = "Otter"
}

class Dog extends Animal with CanDoTricks {
  override def name(): String = "Dog"
}

def run(): Unit = {
  val fishCage: Cage[Animal] = new FishCage
  fishCage.printOccupantName

  val fish = fishCage.getAnimal
  val monkey = new Monkey with CanSwim
  val monkeyTrained = new Monkey with CanDoTricks
  val otter = new Otter

  val animals: List[Animal] = List(fish, monkey, monkeyTrained, otter)
  val monkeys: List[Monkey] = List(monkey, monkeyTrained)

  for(animal<-animals) {
    animal.introduce()

    animal match
      case s: CanSwim => s.swim()
      case _ => ()

    animal match
      case c: CanClimb => c.climb()
      case _ => ()

    animal match
      case t: CanDoTricks => t.trick()
      case _ => ()
  }

  val trainer = new AnimalTrainer

  for (m <- monkeys) {
    m.introduce()

    trainer.train(m)

    trainer.performTricks(m)
  }
}


@main
def main(): Unit = {
  run()
}