//> using options -opt

object Test {
  def f(c: Boolean, e1: Throwable, e2: Throwable): String = {
    val e = if (c) e1 else e2
    try { throw e } catch { case t: Exception => "caught " + t.getMessage }
  }
  def g(c: Boolean, e1: Throwable, e2: Throwable): Unit = {
    val e = if (c) e1 else e2
    try { throw e } finally println("finally")
  }
  def main(args: Array[String]): Unit = {
    for (c <- List(true, false))
      try println(f(c, new Exception("one"), new Exception("two")))
      catch { case t: Exception => println("escaped " + t.getMessage) }
    try g(true, new Exception("one"), new Exception("two"))
    catch { case t: Exception => println("outer " + t.getMessage) }
  }
}
