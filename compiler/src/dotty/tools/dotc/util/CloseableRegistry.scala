package dotty.tools.dotc.util

import java.io.Closeable
import scala.util.control.NonFatal

/** The resources to close when a compiler instance is closed. */
final class CloseableRegistry extends Closeable:
  private var closeables: List[AutoCloseable] = Nil

  def register(c: AutoCloseable): Unit = synchronized:
    closeables ::= c

  /** Closes the registered resources, most recently registered first.
   *  Further resources can be registered and closed afterwards.
   */
  def close(): Unit =
    val toClose = synchronized:
      val cs = closeables
      closeables = Nil
      cs
    for c <- toClose do
      try c.close()
      catch case NonFatal(_) => ()
