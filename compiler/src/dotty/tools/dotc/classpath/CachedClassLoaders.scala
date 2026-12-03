package dotty.tools.dotc.classpath

import java.nio.file.{Files, Path}

import dotty.tools.dotc.core.Contexts.*
import dotty.tools.io.{AbstractFileClassLoader, PlainFile}

/** Classloaders for the JARs that macros and compiler plugins are loaded from.
 *
 *  Sharing such a loader between the compilers in a JVM avoids repeating the classloading,
 *  static initialization and JIT warmup of macros and plugins in each of them.
 */
private[dotc] object CachedClassLoaders:
  /** The values of the settings that choose whether a loader is shared. */
  val NoCaching = "none"
  val LastModified = "last-modified"
  val policies: List[String] = List(NoCaching, LastModified)

  // Keyed by `-release`, which selects the entries seen in a multi-release JAR.
  private val cache = new FileBasedCache[String, AbstractFileClassLoader]

  // Captured here because every cached loader must have the same parent.
  private val compilerLoader = getClass.getClassLoader

  /** Whether a classpath entry can be part of a shared loader. A directory cannot,
   *  as its contents can change without its attributes changing.
   */
  def isCacheable(entry: Path): Boolean =
    val name = entry.getFileName
    name != null && (name.toString.endsWith(".jar") || name.toString.endsWith(".zip")) && Files.isRegularFile(entry)

  /** A loader for `jars` whose parent is the loader of the compiler, closed along with the current compiler instance.
   *  Under the `last-modified` policy it is shared with the other compilers that ask for the same JARs,
   *  for as long as those JARs are unchanged.
   */
  def jarLoader(jars: Seq[Path], release: String, policy: String)(using Context): AbstractFileClassLoader =
    def create() = new AbstractFileClassLoader(jars.map(jar => PlainFile(dotty.tools.io.Path(jar))), release, compilerLoader)
    val registry = ctx.base.closeableRegistry
    if policy == LastModified then
      cache.getOrCreate(release, jars, create, registry)
    else
      val loader = create()
      registry.register(loader)
      loader
