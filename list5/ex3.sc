sealed trait Tree[+A]
case object Leaf extends Tree[Nothing]
case class Branch[A](value: A, left: Tree[A], right: Tree[A]) extends Tree[A]

def maxDepth[A](tree: Tree[A]): Int = tree match
  case Leaf => 0
  case Branch(_, left, right) => 1 + math.max(maxDepth(left), maxDepth(right))

def isBalanced[A](tree: Tree[A]): Boolean = tree match
  case Leaf => true
  case Branch(_, left, right) =>
    math.abs(maxDepth(left) - maxDepth(right)) <= 1 &&
      isBalanced(left) && isBalanced(right)

def transformTree[A, B](tree: Tree[A])(f: A => B): Tree[B] = tree match
  case Leaf => Leaf
  case Branch(value, left, right) =>
    Branch(f(value), transformTree(left)(f), transformTree(right)(f))

def run(): Unit = {
  val tree = Branch(10, Branch(5, Leaf, Leaf), Branch(20, Leaf, Leaf))
  println(s"Depth: " + maxDepth(tree))
  println(s"Balanced: " + isBalanced(tree))
  println(s"Transformed: " + transformTree(tree)(_ * 2))
}

run()