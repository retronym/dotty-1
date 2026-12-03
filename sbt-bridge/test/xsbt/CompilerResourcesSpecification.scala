package xsbt

import java.nio.file.{Files, Path}
import java.util.function.Supplier

import scala.collection.mutable
import scala.jdk.CollectionConverters.*

import org.junit.Assert.*
import org.junit.Test

import dotty.tools.io.Directory
import xsbti.{TestCallback, TestCompileProgress, VirtualFile}
import xsbti.compile.{CompilerInterface3, CompilerResources, SingleOutput}

class CompilerResourcesSpecification:

  /** A build tool that keeps what the compiler leases until told otherwise, and records what was asked of it. */
  private class Resources(classpath: Seq[VirtualFile]) extends CompilerResources:
    val acquired = mutable.ListBuffer.empty[(String, List[String])]
    val created = mutable.ListBuffer.empty[(String, Object, List[String])]
    private val values = mutable.Map.empty[(String, Object, List[String]), AutoCloseable]
    private var leases = 0
    def openLeases: Int = synchronized(leases)

    def acquire[V <: AutoCloseable](kind: String, key: Object, inputs: java.util.List[VirtualFile], create: Supplier[V]): CompilerResources.Lease[V] = synchronized:
      val ids = inputs.asScala.toList.map(_.id)
      acquired += ((kind, ids))
      val v = values.getOrElseUpdate((kind, key, ids), { created += ((kind, key, ids)); create.get() }).asInstanceOf[V]
      leases += 1
      new CompilerResources.Lease[V]:
        private var open = true
        def value(): V = v
        def close(): Unit = Resources.this.synchronized { if open then { open = false; leases -= 1 } }

    def isStable(entry: VirtualFile): Boolean = entry.id.endsWith(".jar")
    def resolve(path: String): VirtualFile | Null = classpath.find(_.id == Path.of(path).toAbsolutePath.toString).orNull

  private class InMemoryFile(id: String, content: Array[Byte]) extends xsbti.BasicVirtualFileRef(id), VirtualFile:
    def contentHash(): Long = java.util.Arrays.hashCode(content).toLong
    def input(): java.io.InputStream = new java.io.ByteArrayInputStream(content)

  private def compile(dir: Path, name: String, source: String, classpath: Seq[Path], resources: CompilerResources | Null, callback: TestCallback = new TestCallback): Path =
    val src = Files.write(dir.resolve(s"$name.scala"), source.getBytes)
    val out = Files.createDirectories(dir.resolve(s"out-$name"))
    val output = new SingleOutput:
      def getOutputDirectory(): java.io.File = out.toFile
    val cp = (classpath.map(_.toString) :+ out.toString).mkString(java.io.File.pathSeparator)
    val reporter = new TestReporter
    val bridge = java.util.ServiceLoader.load(classOf[CompilerInterface3], getClass.getClassLoader).iterator.next()
    val sources = Array[VirtualFile](new TestVirtualFile(src))
    val options = Array("-classpath", cp, "-usejavacp", "-d", out.toString)
    if resources == null then
      bridge.run(sources, new TestDependencyChanges, options, output, callback, reporter, new TestCompileProgress, new TestLogger)
    else
      bridge.run(sources, new TestDependencyChanges, options, output, callback, reporter, new TestCompileProgress, new TestLogger, resources)
    assertFalse(reporter.problems().mkString("\n"), reporter.hasErrors())
    out

  private def jar(classes: Path, target: Path): Path =
    val out = new java.util.jar.JarOutputStream(Files.newOutputStream(target))
    try
      Files.walk(classes).iterator.asScala.filter(Files.isRegularFile(_)).foreach: file =>
        out.putNextEntry(new java.util.jar.JarEntry(classes.relativize(file).iterator.asScala.mkString("/")))
        out.write(Files.readAllBytes(file))
    finally out.close()
    target

  @Test def theCompilerLeasesItsClasspathJarsFromZinc(): Unit =
    val dir = Files.createTempDirectory("CompilerResourcesSpecification")
    try
      val library = jar(compile(dir, "Lib", "package lib\nobject Lib { def answer: Int = 42 }", Nil, null), dir.resolve("lib.jar"))
      val libraryFile = new TestVirtualFile(library)
      val resources = new Resources(Seq(libraryFile))

      compile(dir, "A", "object A { val x: Int = lib.Lib.answer }", Seq(library), resources)
      compile(dir, "B", "object B { val x: Int = lib.Lib.answer }", Seq(library), resources)

      val leased = resources.acquired.toList.collect { case ("classpath-jar", ids) if ids.contains(libraryFile.id) => ids }
      // A compiler instance builds its class path once per platform, of which it makes more than one.
      assertTrue("each compiler leases the JAR, under the id Zinc knows it by", leased.size >= 2 && leased.forall(_ == List(libraryFile.id)))
      assertEquals("every lease is given back when its compiler is done", 0, resources.openLeases)
      assertEquals("each resource is created once", resources.created.toList.distinct.size, resources.created.size)
    finally Directory(dir).deleteRecursively()

  @Test def theCompilerReadsAJarThatZincHoldsInMemory(): Unit =
    val dir = Files.createTempDirectory("CompilerResourcesSpecification")
    try
      val onDisk = jar(compile(dir, "Lib", "package lib\nobject Lib { def answer: Int = 42 }", Nil, null), dir.resolve("lib.jar"))
      val path = dir.resolve("not-on-disk.jar")
      val resources = new Resources(Seq(new InMemoryFile(path.toString, Files.readAllBytes(onDisk))))
      val callback = new TestCallback

      compile(dir, "A", "object A { val x: Int = lib.Lib.answer }", Seq(path), resources, callback)

      assertFalse(Files.exists(path))
      assertEquals(0, resources.openLeases)
      assertTrue("the dependency is attributed to the JAR, by the path Zinc knows it by",
        callback.binaryDependencies.exists((binary, onClass, _, _, _) => binary == path && onClass == "lib.Lib$"))
    finally Directory(dir).deleteRecursively()

