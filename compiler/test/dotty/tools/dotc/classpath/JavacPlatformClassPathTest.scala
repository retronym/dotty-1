package dotty.tools.dotc.classpath

import org.junit.Assert.*
import org.junit.Assume.assumeTrue
import org.junit.Test

class JavacPlatformClassPathTest:

  private def withClassPath[T](options: String*)(op: JavacPlatformClassPath => T): T =
    assumeTrue("needs Elements.getFileObjectOf, Java 18", JavacPlatformClassPath.isSupported)
    val cp = new JavacPlatformClassPath(options.toList, null)
    try op(cp) finally cp.close()

  private def classVersion(cp: ClassPath, name: String): Int =
    val bytes = cp.findClassFile(name).get.toByteArray
    ((bytes(6) & 0xff) << 8) | (bytes(7) & 0xff)

  @Test def runningJdk(): Unit = withClassPath(): cp =>
    assertEquals(Nil, cp.problems)
    assertTrue(cp.packages("").toSeq.contains("java"))
    assertTrue(cp.packages("java").toSeq.contains("java.util"))
    assertTrue(cp.classes("java.util").exists(_.fileName == "Map.class"))
    assertFalse(cp.classes("java.util").exists(_.fileName.contains("$")))
    assertEquals(Runtime.version().feature() + 44, classVersion(cp, "java.lang.String"))
    assertEquals("Map$Entry.class", cp.findClassFile("java.util.Map$Entry").get.name)
    assertTrue(cp.findClassFile("java.lang.invoke.MethodHandles$Lookup$ClassOption").isDefined)
    assertTrue(cp.findClassFile("java.util.NoSuchClass").isEmpty)
    // A file of the JDK image is the same file as `JrtClassPath` gives.
    assertEquals("jrt", cp.findClassFile("java.lang.String").get.jpath.nn.toUri.getScheme)

  @Test def exportedPackages(): Unit =
    withClassPath(): cp =>
      // Not exported, and still found: class files of exported packages refer to it.
      assertFalse(cp.isExported("sun.nio.ch"))
      assertTrue(cp.findClassFile("sun.nio.ch.DirectBuffer").isDefined)
      assertTrue(cp.packages("sun.nio").toSeq.contains("sun.nio.ch"))
      assertTrue(cp.isExported("sun.misc")) // by jdk.unsupported
      assertTrue(cp.isExported("java.util"))
    for options <- Seq(Seq("--add-exports", "java.base/sun.nio.ch=ALL-UNNAMED"), Seq("--add-exports=java.base/sun.nio.ch=ALL-UNNAMED")) do
      withClassPath(options*): cp =>
        assertEquals(Nil, cp.problems)
        assertTrue(cp.isExported("sun.nio.ch"))
        assertTrue(cp.findClassFile("sun.nio.ch.DirectBuffer").isDefined)

  @Test def release(): Unit =
    assumeTrue(Runtime.version().feature() > 17)
    withClassPath("--release", "17"): cp =>
      assertEquals(Nil, cp.problems)
      // Introduced in Java 21.
      assertTrue(cp.findClassFile("java.util.SequencedCollection").isEmpty)
      assertFalse(cp.classes("java.util").exists(_.name == "SequencedCollection"))
      val string = cp.findClassFile("java.lang.String").get
      assertEquals("String.sig", string.name)
      assertTrue(string.toByteArray.length > 0)
      assertTrue(cp.findClassFile("java.util.Map$Entry").isDefined)
    withClassPath(): cp =>
      assertTrue(cp.findClassFile("java.util.SequencedCollection").isDefined)

  @Test def moduleGraph(): Unit =
    withClassPath(): cp =>
      assertTrue(cp.hasPackage("java.sql"))
      assertFalse(cp.hasPackage("jdk.incubator.vector"))
    withClassPath("--limit-modules", "java.base"): cp =>
      assertFalse(cp.hasPackage("java.sql"))
      assertTrue(cp.hasPackage("java.util"))
    withClassPath("--add-modules", "jdk.incubator.vector"): cp =>
      assertTrue(cp.classes("jdk.incubator.vector").nonEmpty)
      assertTrue(cp.findClassFile("jdk.internal.vm.vector.VectorSupport").isDefined)

  @Test def optionsThatJavacRejects(): Unit =
    withClassPath("--release", "17", "--add-exports", "java.base/sun.nio.ch=ALL-UNNAMED"): cp =>
      assertTrue(cp.problems.toString, cp.problems.exists(_.contains("--release")))
    withClassPath("--no-such-option"): cp =>
      assertTrue(cp.problems.nonEmpty)
end JavacPlatformClassPathTest
