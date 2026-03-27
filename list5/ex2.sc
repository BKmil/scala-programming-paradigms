sealed trait IntTree
case object Empty extends IntTree
case class Node(value: Int, left: IntTree, right: IntTree) extends IntTree

def sumTree(tree: IntTree): Int = tree match
  case Empty => 0
  case Node(value, left, right) => value + sumTree(left) + sumTree(right)

def run(): Unit = {
  val tree = Node(5, Node(3, Empty, Empty), Node(7, Node(1, Empty, Empty), Empty))
  println(s"Sum of tree: " + sumTree(tree))
}

run()