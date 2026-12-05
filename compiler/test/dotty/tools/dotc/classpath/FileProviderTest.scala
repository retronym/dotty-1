package dotty.tools.dotc.classpath

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, InputStream}
import java.nio.file.{Files, Path}
import java.util.jar.{JarEntry, JarOutputStream}

import scala.jdk.CollectionConverters.*
import scala.jdk.StreamConverters.*

import org.junit.Assert.*
import org.junit.Test

import dotty.tools.dotc.Driver
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.interfaces.{CacheManager, FileProvider, InputFile}
import dotty.tools.dotc.util.DefaultCacheManager
import dotty.tools.vulpix.TestConfiguration

class FileProviderTest:
  /** A file that the build tool holds in memory, versioned by a counter. */
  private final class MemoryFile(val id: String, @volatile var bytes: Array[Byte]) extends InputFile:
    @volatile var opened = 0
    @volatile var revision = 0
    def version(): Object = Integer.valueOf(revision)
    def open(): InputStream = { opened += 1; new ByteArrayInputStream(bytes) }

  private final class MemoryFiles(files: MemoryFile*) extends FileProvider:
    def resolve(path: String): InputFile | Null = files.find(_.id == path).orNull

  private def withTempDir[A](body: Path => A): A =
    val dir = Files.createTempDirectory("FileProviderTest")
    try body(dir)
    finally Files.walk(dir).toScala(List).reverse.foreach(Files.delete)

  private def compile(args: List[String], provider: FileProvider | Null, manager: CacheManager | Null): Boolean =
    val base = new ContextBase
    val ctx = base.initialCtx.fresh
    if provider != null then ctx.setFileProvider(provider)
    if manager != null then ctx.setCacheManager(manager)
    try !new Driver().process(args.toArray, ctx).hasErrors
    finally base.close()

  /** The bytes of a JAR of the classes compiled from `source`, and of `resources` by name. */
  private def libraryJar(source: String, classpath: String = TestConfiguration.basicClasspath, resources: Map[String, String] = Map.empty): Array[Byte] = withTempDir: dir =>
    val src = Files.write(dir.resolve("Lib.scala"), source.getBytes)
    val out = Files.createDirectory(dir.resolve("out"))
    assertTrue(compile(List("-classpath", classpath, "-d", out.toString, src.toString), null, null))
    val bytes = new ByteArrayOutputStream
    val jar = new JarOutputStream(bytes)
    for file <- Files.walk(out).toScala(List) if Files.isRegularFile(file) do
      jar.putNextEntry(new JarEntry(out.relativize(file).iterator.asScala.mkString("/")))
      jar.write(Files.readAllBytes(file))
    for (name, content) <- resources do
      jar.putNextEntry(new JarEntry(name))
      jar.write(content.getBytes)
    jar.close()
    bytes.toByteArray

  @Test def loadsAPluginFromAJarInMemory(): Unit = withTempDir: out =>
    val pluginSource =
      """package memplugin
        |import dotty.tools.dotc.core.Contexts.Context
        |import dotty.tools.dotc.plugins.{PluginPhase, StandardPlugin}
        |class InMemory extends StandardPlugin:
        |  val name = "inmemory"
        |  val description = "records that it was loaded"
        |  override def initialize(options: List[String])(using Context): List[PluginPhase] =
        |    System.setProperty("FileProviderTest.plugin", options.mkString(","))
        |    Nil
        |""".stripMargin
    val plugin = new MemoryFile("/memory/plugin.jar",
      libraryJar(pluginSource, TestConfiguration.withCompilerClasspath, Map("plugin.properties" -> "pluginClass=memplugin.InMemory\n")))
    val use = new MemoryFile("/memory/Use.scala", "object Use".getBytes)
    val args = List("-classpath", TestConfiguration.basicClasspath, "-d", out.toString, s"-Xplugin:${plugin.id}", "-P:inmemory:ran", use.id)
    System.clearProperty("FileProviderTest.plugin")
    try
      for policy <- List(CachedClassLoaders.NoCaching, CachedClassLoaders.LastModified) do
        assertTrue(policy, compile(s"-Ycache-plugin-class-loader:$policy" :: args, new MemoryFiles(plugin, use), new DefaultCacheManager(deferCloseMillis = 0)))
        assertEquals(policy, "ran", System.clearProperty("FileProviderTest.plugin"))
    finally System.clearProperty("FileProviderTest.plugin")

  @Test def compilesSourcesAgainstAJarThatAreBothInMemory(): Unit = withTempDir: out =>
    val lib = new MemoryFile("/memory/lib.jar", libraryJar("package lib\nobject Lib { def answer: Int = 42 }"))
    val use = new MemoryFile("/memory/Use.scala", "object Use { val x: Int = lib.Lib.answer }".getBytes)
    val bad = new MemoryFile("/memory/Bad.scala", "object Bad { val x: String = lib.Lib.answer }".getBytes)
    val provider = new MemoryFiles(lib, use, bad)
    val manager = new DefaultCacheManager(deferCloseMillis = -1)
    val args = List("-classpath", TestConfiguration.basicClasspath + java.io.File.pathSeparator + lib.id, "-d", out.toString)

    assertTrue(compile(args :+ use.id, provider, manager))
    assertTrue(Files.exists(out.resolve("Use.class")))
    assertFalse("the classes of the JAR are typed", compile(args :+ bad.id, provider, manager))
    assertEquals("the JAR is read once and shared through the cache manager", 1, lib.opened)

    lib.bytes = libraryJar("package lib\nobject Lib { def answer: String = \"42\" }")
    lib.revision += 1
    assertTrue("a new version of the JAR replaces the cached one", compile(args :+ bad.id, provider, manager))
    assertEquals(2, lib.opened)
    manager.close()

  @Test def sourcepathJarInMemory(): Unit = withTempDir: out =>
    val bytes = new ByteArrayOutputStream
    val jar = new JarOutputStream(bytes)
    jar.putNextEntry(new JarEntry("lib/Lib.scala"))
    jar.write("package lib\nobject Lib { def answer: Int = 42 }".getBytes)
    jar.close()
    val sources = new MemoryFile("/memory/lib-sources.jar", bytes.toByteArray)
    val use = new MemoryFile("/memory/Use.scala", "object Use { val x: Int = lib.Lib.answer }".getBytes)
    val args = List("-classpath", TestConfiguration.basicClasspath, "-sourcepath", sources.id, "-d", out.toString, use.id)
    assertTrue(compile(args, new MemoryFiles(sources, use), new DefaultCacheManager(deferCloseMillis = 0)))
    assertEquals(1, sources.opened)
    assertFalse("the reference is not resolved without the sourcepath", compile(args.patch(2, Nil, 2), new MemoryFiles(sources, use), new DefaultCacheManager(deferCloseMillis = 0)))

  @Test def withoutAProviderTheSamePathsAreNotFound(): Unit = withTempDir: out =>
    assertFalse(compile(List("-classpath", TestConfiguration.basicClasspath, "-d", out.toString, "/memory/Use.scala"), null, null))

  @Test def macroClassLoaderReadsAJarInMemory(): Unit =
    val bytes = new ByteArrayOutputStream
    val jar = new JarOutputStream(bytes)
    jar.putNextEntry(new JarEntry("marker.txt"))
    jar.write("in memory".getBytes)
    jar.close()
    val file = new MemoryFile("/memory/macros.jar", bytes.toByteArray)
    val manager = new DefaultCacheManager(deferCloseMillis = -1)

    def macroLoader(policy: String): (ClassLoader, ContextBase) =
      val base = new ContextBase
      val ctx = base.initialCtx.fresh.setFileProvider(new MemoryFiles(file)).setCacheManager(manager)
      ctx.setSetting(ctx.settings.YcacheMacroClassLoader, policy)
      ctx.setSetting(ctx.settings.classpath, file.id)
      (dotty.tools.dotc.core.MacroClassLoader.fromContext(using dotty.tools.dotc.core.MacroClassLoader.init(ctx)), base)

    val (unshared, compiler0) = macroLoader(CachedClassLoaders.NoCaching)
    assertNotNull(unshared.getResource("marker.txt"))
    compiler0.close()

    for policy <- List(CachedClassLoaders.LastModified, CachedClassLoaders.Always) do
      val (loader1, compiler1) = macroLoader(policy)
      val (loader2, compiler2) = macroLoader(policy)
      assertSame(policy, loader1.getParent, loader2.getParent)
      assertNotNull(policy, loader1.getParent.getResource("marker.txt"))
      compiler1.close(); compiler2.close()

      file.revision += 1
      val (loader3, compiler3) = macroLoader(policy)
      if policy == CachedClassLoaders.Always then assertSame("reused whatever its version", loader1.getParent, loader3.getParent)
      else assertNotSame("replaced when its version changes", loader1.getParent, loader3.getParent)
      compiler3.close()
    manager.close()

  @Test def multiReleaseJarInMemoryReadsLikeOneOnDisk(): Unit = withTempDir: dir =>
    val bytes = new ByteArrayOutputStream
    val manifest = new java.util.jar.Manifest
    manifest.getMainAttributes.put(java.util.jar.Attributes.Name.MANIFEST_VERSION, "1.0")
    manifest.getMainAttributes.put(java.util.jar.Attributes.Name.MULTI_RELEASE, "true")
    val jar = new JarOutputStream(bytes, manifest)
    for (name, content) <- List("a.txt" -> "base", "META-INF/versions/9/a.txt" -> "nine", "META-INF/versions/9/b.txt" -> "nine", "META-INF/versions/99/a.txt" -> "future") do
      jar.putNextEntry(new JarEntry(name))
      jar.write(content.getBytes)
    jar.close()
    val onDisk = Files.write(dir.resolve("mr.jar"), bytes.toByteArray)

    def read(file: dotty.tools.io.AbstractFile | Null): String | Null =
      if file == null then null else new String(file.toByteArray)
    for release <- List("", "17") do
      val inMemory = new dotty.tools.io.InMemoryArchive("/memory/mr.jar", () => new ByteArrayInputStream(bytes.toByteArray), release)
      val reference = dotty.tools.io.AbstractFile.getDirectory(onDisk.toString, release).nn
      for name <- List("a.txt", "b.txt") do
        assertEquals(s"$name with release '$release'", read(reference.lookupName(name, directory = false)), read(inMemory.lookupName(name, directory = false)))
      assertEquals(if release.isEmpty then "base" else "nine", read(inMemory.lookupName("a.txt", directory = false)))

