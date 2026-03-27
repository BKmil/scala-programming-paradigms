sealed trait LazyTree
case object Empty extends LazyTree
case class Node(value: Int, leftExpr: () => LazyTree, rightExpr: () => LazyTree) extends LazyTree:
  lazy val left: LazyTree = leftExpr()
  lazy val right: LazyTree = rightExpr()