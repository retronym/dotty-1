import language.experimental.captureChecking

object ByNameScrut:
  def unapply(x: => Int): Option[Int] = Some(x + 1)

class ByNameInstance(k: Int):
  def unapply(x: => Int): Option[Int] = Some(x + k)

def test(io: Object^): Int =
  val x: Any = 1
  val Add10 = ByNameInstance(10)
  val a = x match { case ByNameScrut(n) => n; case _ => 0 }
  val b = 1 match { case Add10(n) => n }
  a + b
