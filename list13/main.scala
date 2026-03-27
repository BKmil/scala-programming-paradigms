import java.util.concurrent.ConcurrentLinkedQueue
import scala.collection.mutable
import scala.util.Random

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

// lab 13

sealed trait Message
case class NewAnimal(animal: Animal, priority: Int) extends Message

class TrainerAgent(name: String) extends Runnable {
  private var running = true

  var count = 0

  private val thread = new Thread(this, name)

  def order(animal: NewAnimal) = animal.priority
  implicit val ord: Ordering[NewAnimal] = Ordering.by(order)

  private val animals = new mutable.PriorityQueue[NewAnimal]()(ord)

  def getLength: Int = animals.length

  def start(): Unit = thread.start()

  def send(msg: Message): Unit = msg match
    case animalMessage: NewAnimal => animals.enqueue(animalMessage)
    case _ => Thread.sleep(10)

  override def run(): Unit = {
    while (running) {
      if animals.nonEmpty then
        handle(animals.dequeue())
      else Thread.sleep(1)
    }
  }

  private def handle(msg: Message): Unit = msg match
    case NewAnimal(a, p) =>
      println(name + " is training " + a.name())
      train(a)
      Thread.sleep(50)

  private def train(animal: Animal): Unit = {
    count += 1
    println("Training count: " + count)
  }

  def stop(): Unit = running = false
}

class ProducerAgent(trainers: List[TrainerAgent]) extends Runnable {
  private val thread = new Thread(this, "Producer")
  private var running = true

  def start(): Unit = thread.start()

  override def run(): Unit = {
    Thread.sleep(50)
    while running do
      val rnd = new Random()
      val animal = rnd.nextInt(4) match {
        case 0 => (new Otter, 1)
        case 1 => (new Fish, 2)
        case 2 => (new Monkey, 3)
        case _ => (new Dog, 4)
      }

      val trainer = trainers(rnd.nextInt(trainers.size))
      println("New animal: " + animal(0).name() + " with priority: " + animal(1))
      trainer send(NewAnimal(animal(0), animal(1)))
      Thread.sleep(5)

    trainers.foreach(_.stop())
  }

  def stop(): Unit = running = false
}

// threads

def threads(): Unit = {
  val t1 = new TrainerAgent("Trainer1")
  val t2 = new TrainerAgent("Trainer2")

  t1.start()
  t2.start()

  val producer = new ProducerAgent(List(t1, t2))
  producer.start()

  Thread.sleep(1000)
  producer.stop()
}

// end of lab 13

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