import scala.annotation.tailrec

sealed trait LinkedList[+A]
case object Nil extends LinkedList[Nothing]
case class Cons[A](head: A, tail: LinkedList[A]) extends LinkedList[A]

object LinkedList:
  
  def length[A](list: LinkedList[A]): Int = list match
    case Nil => 0
    case Cons(_, tail) => 1 + length(tail)
  
  def map[A, B](list: LinkedList[A])(f: A => B): LinkedList[B] = list match
    case Nil => Nil
    case Cons(h, t) => Cons(f(h), map(t)(f))
  
  def reverse[A](list: LinkedList[A]): LinkedList[A] =
    @tailrec
    def loop(src: LinkedList[A], acc: LinkedList[A]): LinkedList[A] = src match
      case Nil => acc
      case Cons(h, t) => loop(t, Cons(h, acc))
    loop(list, Nil)
  
  def filter[A](list: LinkedList[A])(p: A => Boolean): LinkedList[A] = list match
    case Nil => Nil
    case Cons(h, t) =>
      if p(h) then Cons(h, filter(t)(p)) else filter(t)(p)
  
  def toList[A](list: LinkedList[A]): List[A] = list match
    case Nil => List.empty
    case Cons(h, t) => h :: toList(t)
  
  @tailrec
  def contains[A](list: LinkedList[A], elem: A): Boolean = list match
    case Nil => false
    case Cons(h, t) => h == elem || contains(t, elem)

  def zipWith[A, B, C](list1: LinkedList[A], list2: LinkedList[B])(f: (A, B) => C): LinkedList[C] =
    (list1, list2) match
      case (Cons(h1, t1), Cons(h2, t2)) => Cons(f(h1, h2), zipWith(t1, t2)(f))
      case _ => Nil

def run(): Unit = {
  import LinkedList.*
  val list = Cons(1, Cons(2, Cons(3, Nil)))
  println("Length: " + length(list))
  println("Map *2: " + toList(map(list)(_ * 2)))
  println("Filter even: " + toList(filter(list)(_ % 2 == 0)))
  println("Reverse: " + toList(reverse(list)))
  println("Contains 2: " + contains(list, 2))
  println("ZipWith (+): " + toList(zipWith(list, list)(_ + _)))
}

run()