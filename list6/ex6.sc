sealed trait LazyTree
case object Empty extends LazyTree
case class Node(value: Int, leftExpr: () => LazyTree, rightExpr: () => LazyTree) extends LazyTree:
  lazy val left: LazyTree = leftExpr()
  lazy val right: LazyTree = rightExpr()

lazy val factorialTree: LazyTree =
  def fac(n: Int, acc: Int): LazyTree =
    Node(acc, () => fac(n+1, (n+1) * acc), () => fac(n+1, (n+1) * acc))
  fac(1, 1)