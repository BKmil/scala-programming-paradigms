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

  override def description: String = s"This is a circle with radius = $radius and diameter = $diameter."

  override def scale(factor: Double): Unit = {
    radius *= factor
  }
}

class Rectangle(private var width: Double, private var height: Double) extends Shape with Scalable {
  protected def perimeter: Double = 2 * (width + height)

  override def area: Double = width * height

  override def description: String = s"This is a rectangle with width = $width, height = $height and perimeter = $perimeter."

  override def scale(factor: Double): Unit = {
    width *= factor
    height *= factor
  }
}

class Triangle(private var base: Double, private var height: Double) extends Shape with Scalable {
  override def area: Double = base * height / 2

  override def description: String = s"This is a triangle with base = $base and height = $height."

  override def scale(factor: Double): Unit = {
    base *= factor
    height *= factor
  }
}

// TESTING

def run(): Unit = {
  val t = new Triangle(3, 4)
  val c = new Circle(5) with Colorable
  val r = new Rectangle(6, 7) with Colorable

  r.setColor("Red")

  println(t.description)
  t.scale(5)
  println(t.description)

  println(c.description)
  println(c.coloredDescription)

  println(r.description)
  println(r.coloredDescription)
}

run()