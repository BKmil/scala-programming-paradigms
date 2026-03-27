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

// lab 12

// ex 1

class MutableCage {
  private var animal: Animal | Null = null

  def put(a: Animal): Unit = {
    animal = a
    println("New animal: " + animal.name())
  }

  def take(): Animal | Null = {
    val a = animal
    animal = null
    println("Cage empty")
    a
  }
}

class CountingTrainer extends Trainer[Animal] {
  var count = 0

  override def performTricks(animal: Animal): Unit = ()

  override def train(animal: Animal): Unit = {
    animal match
      case null => ()
      case _ =>
        count += 1
    println("Training count: " + count)
  }
}

// threads

def threads(): Unit = {
  val cage = new MutableCage
  val trainer = new CountingTrainer

  val animals = List(new Dog, new Otter, new Monkey, new Fish, new Dog, new Monkey, new Fish, new Fish)

//  val producer = new Thread(() => {
//    while (true) cage.put(new Fish)
//  })
//
//  val consumer = new Thread(() => {
//    while (true) trainer.train(cage.take())
//  })

  val producer = new Thread(() => {
    for (a <- animals) cage.put(a)
  })

  val consumer = new Thread(() => {
    for (_ <- animals) {
      val a = cage.take()
      trainer.train(a)
    }
  })


  producer.start()
  consumer.start()

  producer.join()
  consumer.join()
}

// ex 2

class BlockingCage {
  private var animal: Animal | Null = null

  def put(a: Animal): Unit = synchronized {
    while (animal != null) wait()
    animal = a
    println("New animal: " + animal.name())
    notifyAll()
  }

  def take(): Animal | Null = synchronized {
    while (animal == null) wait()
    val a = animal
    animal = null
    println("Cage empty")
    notifyAll()
    a
  }
}

class BlockingTrainer extends Trainer[Animal] {
  var count = 0

  override def performTricks(animal: Animal): Unit = ()

  override def train(animal: Animal): Unit = synchronized {
    count += 1
    println("Training count: " + count)
  }
}

def fixedThreads(): Unit = {
  val cage = new BlockingCage
  val trainer = new BlockingTrainer

  val animals = List(new Dog, new Otter, new Monkey, new Fish, new Dog, new Monkey, new Fish, new Fish)

  val producer = new Thread(() => {
    for (a <- animals) cage.put(a)
  })

  val consumer = new Thread(() => {
    for (_ <- animals) {
      val a = cage.take()
      trainer.train(a)
    }
  })

  producer.start()
  consumer.start()

  producer.join()
  consumer.join()
}

// end of lab 12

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

/*def run(): Unit = {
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
}*/


@main
def main(): Unit = {
  threads()
}