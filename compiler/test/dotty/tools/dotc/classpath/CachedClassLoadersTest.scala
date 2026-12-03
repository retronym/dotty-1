package dotty.tools.dotc.classpath

import java.nio.file.{Files, Path}
import java.util.jar.{JarEntry, JarOutputStream}

import org.junit.Assert.*
import org.junit.Test

import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.MacroClassLoader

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
  private def macroLoader(policy: String, jar: Path): (ClassLoader, ContextBase) =
    val base = new ContextBase
    val ctx = base.initialCtx.fresh
    ctx.setSetting(ctx.settings.YcacheMacroClassLoader, policy)
    ctx.setSetting(ctx.settings.classpath, jar.toString)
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
