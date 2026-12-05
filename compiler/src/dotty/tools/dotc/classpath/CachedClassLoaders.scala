package dotty.tools.dotc.classpath

import scala.jdk.CollectionConverters.*

import dotty.tools.dotc.core.Contexts.*
import dotty.tools.io.{AbstractFile, AbstractFileClassLoader, InMemoryArchive}

/** Classloaders for the class path entries that macros and compiler plugins are loaded from.
 *
 *  Sharing such a loader between the compilers in a JVM avoids repeating the classloading,
 *  static initialization and JIT warmup of macros and plugins in each of them.
 */
private[dotc] object CachedClassLoaders:
  /** The values of the settings that choose whether a loader is shared. */
  val NoCaching = "none"
  val LastModified = "last-modified"
  val Always = "always"
  val policies: List[String] = List(NoCaching, LastModified, Always)

  // Captured here because every cached loader must have the same parent.
  private val compilerLoader = getClass.getClassLoader

  /** Whether a classpath entry can be part of a shared loader under the given policy. */
  def isStable(entry: AbstractFile, policy: String)(using Context): Boolean =
    policy != NoCaching && (entry.jpath != null || entry.isInstanceOf[InMemoryArchive])
    && (policy == Always || ctx.cacheManager.isStable(InputFiles.of(entry)))

  /** A loader for `entries` whose parent is the loader of the compiler, released along with the current compiler instance.
   *  Under the `last-modified` policy it is obtained from the `CacheManager`, as the given kind,
   *  which by default shares it with the other compilers that ask for the same entries while those are unchanged.
   *  Under `always` the user asks for it to be reused whatever happens to its entries, so the manager
   *  is given no input to validate.
   */
  def loader(kind: String, entries: Seq[AbstractFile], release: String, policy: String)(using Context): AbstractFileClassLoader =
    def create() = new AbstractFileClassLoader(entries, release, compilerLoader)
    val registry = ctx.base.closeableRegistry
    if policy == Always then
      val lease = ctx.cacheManager.acquire[AbstractFileClassLoader](
        kind, UnvalidatedKey(release, entries.map(InputFiles.of(_).id)), java.util.List.of(), () => create())
      registry.register(lease)
      lease.value
    else if policy == LastModified then
      val lease = ctx.cacheManager.acquire[AbstractFileClassLoader](kind, ReleaseKey(release), entries.map(InputFiles.of).asJava, () => create())
      registry.register(lease)
      lease.value
    else
      val loader = create()
      registry.register(loader)
      loader

/** The cache key of a value that is not to be validated against the files it was made from. */
private final case class UnvalidatedKey(release: String, files: Seq[String])
