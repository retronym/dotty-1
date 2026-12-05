object Ex:
  def unapply(x: Int)(using y: => Int): Option[Int] = Some(x + y)

def viaByName(using y: => Int): Int = 1 match
  case Ex(n) => n
  case _ => 0

def test(using Int) = 1 match
  case Ex(n) => n
  case _ => 0
