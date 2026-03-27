import scala.collection.mutable
import akka.actor.typed.*
import akka.actor.typed.scaladsl.*

import scala.util.Random
import scala.concurrent.duration.*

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

// lab 14
// TODO

trait Message
case class NewAnimal(animal: Animal, priority: Int, reply: ActorRef[Message]) extends Message
case class Rejected(animal: Animal, priority: Int) extends Message
case object Produce extends Message
case object Stop extends Message

trait State
case object Idle extends State
case object Busy extends State

// trainer

object TrainerAgent {
  private var state: State = Idle

  def apply(name: String) =
    active(name, 0)

  private def active(name: String, count: Int): Behavior[Message] =
    Behaviors.receive{ (_, msg) =>
      msg match
        case NewAnimal(a, p, r) =>
          state match
            case Idle =>
              state = Busy
              val newCount = count + 1
              println(name + " is training: " + a.name())
              Thread.sleep(100)
              state = Idle
              active(name, newCount)
            case Busy =>
              println(name + " is busy, " + a.name() + " rejected")
              r ! Rejected(a, p)
              Behaviors.same
    }
}

// producer

object ProducerAgent {
  def apply(trainers: Vector[ActorRef[Message]]): Behavior[Message] =
    Behaviors.setup { context =>
      val rnd = new Random()

      Behaviors.receiveMessage {
        case Produce =>
          val (a, p) = rnd.nextInt(4) match
            case 0 => (new Dog, 4)
            case 1 => (new Monkey, 3)
            case 2 => (new Fish, 2)
            case _ => (new Otter, 1)

          val trainer = trainers(rnd.nextInt(trainers.size))
          println("New animal: " + a.name() + " with priority: " + p)
          trainer ! NewAnimal(a, p, context.self)

          context.scheduleOnce(10.millis, context.self, Produce)
          Thread.sleep(50)
          Behaviors.same

        case Rejected(a: Animal, p: Int) =>
          val trainer = trainers(rnd.nextInt(trainers.size))

          println("Renewing call with " + a.name())
          trainer ! NewAnimal(a, p, context.self)

          context.scheduleOnce(10.millis, context.self, Produce)
          Thread.sleep(50)
          Behaviors.same
      }
    }
}

// threads

def threads(): Unit = {
  val rootBehavior: Behavior[Nothing] =
    Behaviors.setup[Nothing] { context =>
      val t1 = context.spawn(TrainerAgent("Trainer1"), "t1")
      val t2 = context.spawn(TrainerAgent("Trainer2"), "t2")

      val producer = context.spawn(ProducerAgent(Vector(t1, t2)), "producer")

      producer ! Produce

      val terminator = context.spawnAnonymous(Behaviors.receiveMessage[Message] {
        case Stop =>
          context.system.terminate()
          Behaviors.stopped
        case _ => Behaviors.same
      })

      context.scheduleOnce(1200.millis, terminator, Stop)

      Behaviors.empty
    }

  ActorSystem[Nothing](rootBehavior, "simulation")
}

// TODO
// end of lab 14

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