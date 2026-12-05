object ByNameScrut:
  def unapply(x: => Int): Option[Int] = Some(x + 1)

object ByNamePoly:
  def unapply[T](x: => T): Some[T] = Some(x)

class ByNameInstance(k: Int):
  def unapply(x: => Int): Option[Int] = Some(x + k)

@main def Test(): Unit =
  val x: Any = 1
  assert((x match { case ByNameScrut(n) => n; case _ => 0 }) == 2)
  assert((1 match { case ByNameScrut(n) => n }) == 2)
  assert(("a" match { case ByNamePoly(s) => s }) == "a")
  val Add10 = ByNameInstance(10)
  assert((1 match { case Add10(n) => n }) == 11)
  val ByNameScrut(m) = 41
  assert(m == 42)
