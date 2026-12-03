package dotty.tools.dotc.classpath

import java.nio.file.{Files, Path}
import java.util.jar.{JarEntry, JarOutputStream}

import org.junit.Assert.*
import org.junit.Test

import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.MacroClassLoader
import scala.jdk.CollectionConverters.*

import dotty.tools.dotc.interfaces.{CacheManager, InputFile}
import dotty.tools.dotc.util.DefaultCacheManager
import dotty.tools.io.AbstractFile

class CachedClassLoadersTest:
  private def withJar[A](body: Path => A): A =
    val jar = Files.createTempFile("CachedClassLoadersTest", ".jar")
    val out = new JarOutputStream(Files.newOutputStream(jar))
    try
      out.putNextEntry(new JarEntry("marker.txt"))
      out.write("in the jar".getBytes)
    finally out.close()
    try body(jar) finally Files.deleteIfExists(jar)

  /** The macro class loader of a new compiler instance, with the instance to close. */
  private def macroLoader(policy: String, classpath: Path, manager: CacheManager | Null = null): (ClassLoader, ContextBase) =
    val base = new ContextBase
    val ctx = base.initialCtx.fresh
    if manager != null then ctx.setCacheManager(manager)
    ctx.setSetting(ctx.settings.YcacheMacroClassLoader, policy)
    ctx.setSetting(ctx.settings.classpath, classpath.toString)
    (MacroClassLoader.fromContext(using MacroClassLoader.init(ctx)), base)

  private val compilerLoader = classOf[ContextBase].getClassLoader

  @Test def jarsAreBehindASharedLoaderUntilTheirCompilersClose(): Unit = withJar: jar =>
    val (loader1, compiler1) = macroLoader(CachedClassLoaders.LastModified, jar)
    val (loader2, compiler2) = macroLoader(CachedClassLoaders.LastModified, jar)
    assertNotSame("each compiler has its own loader for directories", loader1, loader2)
    assertNotSame(compilerLoader, loader1.getParent)
    assertSame("the JARs are loaded once", loader1.getParent, loader2.getParent)
    assertNotNull(loader1.getResource("marker.txt"))

    compiler1.close()
    compiler2.close()
    Thread.sleep(2500) // past the default of scalac.filebasedcache.defer.close.ms
    val (loader3, compiler3) = macroLoader(CachedClassLoaders.LastModified, jar)
    assertNotSame("evicted once unused", loader1.getParent, loader3.getParent)
    compiler3.close()

  @Test def notSharedByDefault(): Unit = withJar: jar =>
    val (loader, compiler) = macroLoader(CachedClassLoaders.NoCaching, jar)
    assertSame(compilerLoader, loader.getParent)
    assertNotNull(loader.getResource("marker.txt"))
    compiler.close()

  /** A manager of a build tool that keeps values until told otherwise, and records what the compiler asks for. */
  private class ToolManager(stableDir: Path | Null = null) extends DefaultCacheManager(deferCloseMillis = -1):
    val acquired = collection.mutable.ListBuffer.empty[(String, List[Path])]
    override def acquire[V <: AutoCloseable](kind: String, key: Object, inputs: java.util.List[? <: InputFile], create: java.util.function.Supplier[V]): CacheManager.Lease[V] =
      acquired += ((kind, inputs.asScala.toList.map(_.path.get)))
      super.acquire(kind, key, inputs, create)
    override def isStable(entry: InputFile): Boolean = entry.path.filter(_ == stableDir).isPresent || super.isStable(entry)

  @Test def managerOfTheContextDecidesTheLifetime(): Unit = withJar: jar =>
    val manager = new ToolManager
    val (loader1, compiler1) = macroLoader(CachedClassLoaders.LastModified, jar, manager)
    compiler1.close()
    Thread.sleep(2500) // past the default of scalac.filebasedcache.defer.close.ms
    val (loader2, compiler2) = macroLoader(CachedClassLoaders.LastModified, jar, manager)
    assertSame("kept between compilers by this manager", loader1.getParent, loader2.getParent)
    assertEquals(List((CacheManager.MACRO_CLASS_LOADER, List(jar)), (CacheManager.MACRO_CLASS_LOADER, List(jar))), manager.acquired.toList)
    compiler2.close()

    manager.invalidate(jar)
    val (loader3, compiler3) = macroLoader(CachedClassLoaders.LastModified, jar, manager)
    assertNotSame(loader1.getParent, loader3.getParent)
    compiler3.close()
    manager.close()

    val (loader4, compiler4) = macroLoader(CachedClassLoaders.LastModified, jar)
    assertNotSame("not shared with the compilers of other managers", loader3.getParent, loader4.getParent)
    compiler4.close()

  @Test def managerDecidesWhichEntriesAreStable(): Unit =
    val dir = Files.createTempDirectory("CachedClassLoadersTest")
    Files.write(dir.resolve("marker.txt"), "in the directory".getBytes)
    try
      val (default, compiler1) = macroLoader(CachedClassLoaders.LastModified, dir, new ToolManager)
      assertSame("a directory is not stable by default", compilerLoader, default.getParent)
      compiler1.close()

      val manager = new ToolManager(stableDir = dir)
      val (loader2, compiler2) = macroLoader(CachedClassLoaders.LastModified, dir, manager)
      val (loader3, compiler3) = macroLoader(CachedClassLoaders.LastModified, dir, manager)
      assertNotSame(compilerLoader, loader2.getParent)
      assertSame(loader2.getParent, loader3.getParent)
      assertNotNull(loader2.getParent.getResource("marker.txt"))
      compiler2.close(); compiler3.close()
      manager.close()

      val (ignored, compiler4) = macroLoader(CachedClassLoaders.NoCaching, dir, new ToolManager(stableDir = dir))
      assertSame("the policy none takes precedence", compilerLoader, ignored.getParent)
      compiler4.close()
    finally
      Files.deleteIfExists(dir.resolve("marker.txt"))
      Files.deleteIfExists(dir)

  @Test def classpathJarsAreLeasedFromTheManagerOfTheContext(): Unit = withJar: jar =>
    val manager = new ToolManager
    val base = new ContextBase
    val ctx = base.initialCtx.fresh.setCacheManager(manager)
    ClassPathFactory.newClassPath(AbstractFile.getFile(jar).nn)(using ctx)
    assertEquals(List((CacheManager.CLASSPATH_JAR, List(jar))), manager.acquired.toList)
    assertEquals(1, manager.size)
    base.close()
    manager.releaseUnused()
    assertEquals(0, manager.size)
