sealed trait LazyTree
case object Empty extends LazyTree
case class Node(value: Int, leftExpr: () => LazyTree, rightExpr: () => LazyTree) extends LazyTree:
  lazy val left: LazyTree = leftExpr()
  lazy val right: LazyTree = rightExpr()

lazy val LazyFibTree: LazyTree =
  def fibTree(a: Int, b: Int): LazyTree =
    Node(a, () => fibTree(b, a+b), () => fibTree(b, a+b))
  fibTree(1, 1)