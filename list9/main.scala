import math.Pi

sealed trait Shape {
  def area: Double
  def description: String = "This is a shape."
}

trait Colorable {
  var color: Option[String] = None

  def setColor(c: String): Unit = {
    color = Some(c)
  }

  def coloredDescription: String = {
    color match
      case None => "No color set."
      case Some(col) => s"The shape's color is $col."
  }
}

trait Scalable {
  def scale(factor: Double): Unit
}

class Circle(private var radius: Double) extends Shape with Scalable {
  protected def diameter: Double = radius * 2

  override def area: Double = Pi * radius * radius

  override def description: String = s"This is a circle with radius = $radius, diameter = $diameter and area = $area."

  override def scale(factor: Double): Unit = {
    radius *= factor
  }
}

class Rectangle(private var width: Double, private var height: Double) extends Shape with Scalable {
  protected def perimeter: Double = 2 * (width + height)

  override def area: Double = width * height

  override def description: String = s"This is a rectangle with width = $width, height = $height, perimeter = $perimeter and area = $area."

  override def scale(factor: Double): Unit = {
    width *= factor
    height *= factor
  }
}

class Triangle(private var base: Double, private var height: Double) extends Shape with Scalable {
  override def area: Double = base * height / 2

  override def description: String = s"This is a triangle with base = $base, height = $height and area = $area."

  override def scale(factor: Double): Unit = {
    base *= factor
    height *= factor
  }
}

def describeShapes(shapes: List[Shape]): Unit =
  for (shape<-shapes)
    val info = shape.description
    val colorInfo = shape match
      case c: Colorable => c.coloredDescription
      case _ => "Not colorable."
    println(info + " " + colorInfo)

// EX 2

def totalArea(shapes: List[Shape]): Double =
  shapes match
    case Nil => 0
    case h :: t => h.area + totalArea(t)

// EX 3

def totalColored(shapes: List[Shape]): Int =
  shapes match
    case Nil => 0
    case h::t => h match
      case c: Colorable => 1 + totalColored(t)
      case _ => totalColored(t)


// TESTING

def run(): Unit = {
  val t = new Triangle(3, 4)
  val c = new Circle(5) with Colorable
  val r = new Rectangle(6, 7) with Colorable

  val list: List[Shape] = List(t, c, r)

  describeShapes(list)

  println()

  r.setColor("Red")

  t.scale(5)

  describeShapes(list)

  println()

  println("Total area: " + totalArea(list))
  println("Total colored: " + totalColored(list))
}

@main
def main(): Unit = {
  run()
}

