sealed trait TrafficLight
case object Red extends TrafficLight
case object Yellow extends TrafficLight
case object Green extends TrafficLight

def trafficAction(light: TrafficLight): String = light match
  case Red    => "Stop"
  case Yellow => "Slow down"
  case Green  => "Go"

def run(): Unit = {
  val lights = List(Red, Yellow, Green)
  lights.foreach(l => println("" + l + " -> " + trafficAction(l)))
}

run()