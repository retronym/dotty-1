object Ex:
  def unapply(x: Int)(using y: => Int): Option[Int] = Some(x + y)

object Ex2:
  def unapply(x: Int)(using a: Int)(using b: => String): Option[String] = Some(s"$x$a$b")

def viaByName(using y: => Int): Int = 1 match
  case Ex(n) => n
  case _ => 0

@main def Test(): Unit =
  given Int = 41
  val res = 1 match
    case Ex(n) => n
    case _ => 0
  assert(res == 42, res)
  var count = 0
  assert(viaByName(using { count += 1; 2 }) == 3)
  assert(count == 1)
  given String = "s"
  val res2 = 1 match
    case Ex2(s) => s
  assert(res2 == "141s", res2)
