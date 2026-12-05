package dotty.tools.io

import java.io.{InputStream, OutputStream}
import java.util.jar.{Attributes, Manifest}
import java.util.zip.ZipInputStream

import scala.collection.mutable

/** The contents of a JAR that is not a file on disk, read into memory on first use.
 *
 *  @param path    Names the archive in messages and positions.
 *  @param open    Opens the bytes of the archive.
 *  @param release The `-release` in effect, which selects the entries seen in a multi-release JAR.
 */
final class InMemoryArchive(override val path: String, open: () => InputStream, release: String) extends AbstractFile:
  import InMemoryArchive.*

  private lazy val root: Dir =
    val contents = mutable.LinkedHashMap.empty[String, Array[Byte]]
    val in = new ZipInputStream(open())
    try
      var entry = in.getNextEntry
      while entry != null do
        if !entry.isDirectory then contents(entry.getName) = in.readAllBytes()
        entry = in.getNextEntry
    finally in.close()

    val root = new Dir(this, "", path, None)
    for (name, bytes) <- selectRelease(contents, release) do
      val segments = name.split('/').filter(_.nonEmpty)
      if segments.nonEmpty then
        val dir = segments.init.foldLeft(root)(_.subdirectory(_))
        dir.entries(segments.last) = new File(this, segments.last, s"$path($name)", bytes, dir)
    root

  override def name: String = path.substring(path.lastIndexOf('/') + 1)
  override def jpath: JPath | Null = null
  override def exists: Boolean = true
  override def isDirectory: Boolean = true
  override def isVirtual: Boolean = true
  override def lastModified: Long = 0
  override def input: InputStream = open()
  override def output: OutputStream = unsupported()
  override def iterator: Iterator[AbstractFile] = root.iterator
  override def lookupName(name: String, directory: Boolean): AbstractFile | Null =
    if name.isEmpty then root else root.lookupName(name, directory)

  override def hashCode: Int = path.hashCode
  override def equals(that: Any): Boolean = that match
    case that: InMemoryArchive => path == that.path
    case _ => false

object InMemoryArchive:
  private val VersionsPrefix = "META-INF/versions/"

  // What `java.util.jar.JarFile` shows of a multi-release JAR for a given release.
  private def selectRelease(contents: collection.Map[String, Array[Byte]], release: String): collection.Map[String, Array[Byte]] =
    def isMultiRelease = contents.get("META-INF/MANIFEST.MF").exists: bytes =>
      "true".equalsIgnoreCase(new Manifest(new java.io.ByteArrayInputStream(bytes)).getMainAttributes.getValue(Attributes.Name.MULTI_RELEASE))
    val (versioned, base) = contents.partition((name, _) => name.startsWith(VersionsPrefix))
    if release.isEmpty || versioned.isEmpty || !isMultiRelease then base
    else
      val target = release.toInt
      val result = mutable.LinkedHashMap.from(base)
      val applicable =
        for
          (name, bytes) <- versioned.toList
          rest = name.stripPrefix(VersionsPrefix)
          slash = rest.indexOf('/')
          if slash > 0
          version <- rest.substring(0, slash).toIntOption
          if version <= target
        yield (version, rest.substring(slash + 1), bytes)
      // Like the reader of a JAR on disk, which lists the unversioned entries and reads the version that applies.
      for (_, name, bytes) <- applicable.sortBy(_._1) if base.contains(name) do result(name) = bytes
      result

  private final class Dir(archive: InMemoryArchive, override val name: String, override val path: String, parent: Option[Dir]) extends AbstractFile:
    val entries = mutable.LinkedHashMap.empty[String, AbstractFile]
    def subdirectory(name: String): Dir = entries.get(name) match
      case Some(dir: Dir) => dir
      case _ => // also for an archive with a file where a later entry has a directory
        val dir = new Dir(archive, name, s"$path/$name", Some(this))
        entries(name) = dir
        dir
    override def container: Option[AbstractFile] = parent
    override def enclosing: Option[AbstractFile] = Some(archive)
    override def jpath: JPath | Null = null
    override def exists: Boolean = true
    override def isDirectory: Boolean = true
    override def isVirtual: Boolean = true
    override def lastModified: Long = 0
    override def input: InputStream = unsupported()
    override def output: OutputStream = unsupported()
    override def iterator: Iterator[AbstractFile] = entries.valuesIterator
    override def lookupName(name: String, directory: Boolean): AbstractFile | Null =
      entries.get(name).filter(_.isDirectory == directory).orNull

  private final class File(archive: InMemoryArchive, override val name: String, path: String, bytes: Array[Byte], parent: Dir) extends VirtualFile(path, bytes):
    override def enclosing: Option[AbstractFile] = Some(archive)
    override def jpath: JPath | Null = null
    override def container: Option[AbstractFile] = Some(parent)
