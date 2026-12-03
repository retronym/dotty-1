package dotty.tools.dotc
package classpath

import java.io.{Closeable, InputStream, OutputStream}
import java.net.URI
import java.nio.file.Path as JPath
import java.util.{EnumSet, LinkedHashMap, Objects}
import java.util.concurrent.ConcurrentHashMap
import javax.tools.{JavaFileManager, JavaFileObject, StandardJavaFileManager, StandardLocation, ToolProvider}
import javax.tools.JavaFileManager.Location
import javax.tools.JavaFileObject.Kind

import scala.collection.mutable
import scala.jdk.CollectionConverters.*

import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.interfaces.CacheManager
import dotty.tools.io.{AbstractFile, FileExtension}
import dotty.tools.io.PlainFile.toPlainFile

/** A classpath that takes its contents from a `javax.tools.JavaFileManager`, the abstraction through
 *  which javac sees files. Archive handling, multi-release JARs and the module image of the JDK are
 *  then those of the file manager, and a tool that already configures one for javac can hand the
 *  same one to this compiler.
 *
 *  A file manager can list the files of a package but not its sub-packages, so the locations are
 *  listed in full, once, on first use. Changes made to a class directory after that are not seen.
 *
 *  Files are expected to be listed in classpath order, as javac's file manager does, so that the
 *  first of several files of the same name is the one that shadows the others.
 *
 *  @param classPath     Consult the `CLASS_PATH` location of the file manager. Left unset, that
 *                       location is the classpath of the running JVM.
 *  @param systemModules Consult the modules of its `SYSTEM_MODULES` location.
 *  @param owned         Whether closing this classpath closes the file manager.
 */
private[dotc] final class JavaFileManagerClassPath(
    fileManager: JavaFileManager, classPath: Boolean, systemModules: Boolean, owned: Boolean
) extends ClassPath, Closeable:
  import JavaFileManagerClassPath.*

  private val files = new JavaFileObjectFiles(fileManager)
  import files.sameDirectory

  /** A file found in a location, and where it stood in the listing. */
  private final class Listed(val fileName: String, val obj: JavaFileObject, val seq: Int, pkg: Package):
    lazy val file: AbstractFile = files.wrap(fileName, obj, pkg)

  /** The files of one package across all locations. As a directory, it resolves siblings of its files. */
  private final class Package(override val name: String) extends AbstractFile:
    val subpackages = mutable.LinkedHashSet.empty[String]
    val binaries = new LinkedHashMap[String, Listed]
    val sources = new LinkedHashMap[String, Listed]

    /** TASTy files, and the class files that have no TASTy file next to them in the same classpath entry. */
    lazy val classEntries: Seq[BinaryFileEntry] =
      val seen = mutable.HashSet.empty[String]
      val result = mutable.ArrayBuffer.empty[BinaryFileEntry]
      binaries.values.forEach: listed =>
        val required =
          if listed.fileName.endsWith(ClassExt) then
            val tasty = binaries.get(ClassPath.classNameToTasty(listed.fileName))
            // A TASTy file of the same name from a later entry does not make this class file redundant.
            tasty == null || (!sameDirectory(listed.obj, tasty.obj) && listed.seq < tasty.seq)
          else true
        if required && seen.add(FileUtils.stripExtension(listed.fileName)) then
          result += BinaryFileEntry(listed.file)
      result.toSeq

    lazy val sourceEntries: Seq[SourceFileEntry] =
      sources.values.asScala.map(listed => SourceFileEntry(listed.file)).toSeq

    def path: String = name
    def jpath: JPath | Null = null
    def isDirectory: Boolean = true
    def lastModified: Long = 0
    def input: InputStream = unsupported()
    def output: OutputStream = unsupported()
    def iterator: Iterator[AbstractFile] =
      binaries.values.asScala.iterator.map(_.file) ++ sources.values.asScala.iterator.map(_.file)
    def lookupName(name: String, directory: Boolean): AbstractFile | Null =
      if directory then null
      else
        val listed = binaries.get(name) match
          case null => sources.get(name)
          case l => l
        if listed == null then null else listed.file
  end Package

  private lazy val index: java.util.HashMap[String, Package] =
    val packages = new java.util.HashMap[String, Package]
    def packageNamed(name: String): Package = packages.get(name) match
      case null =>
        val pkg = new Package(name)
        packages.put(name, pkg)
        if name != ClassPath.RootPackage then
          packageNamed(PackageNameUtils.separatePackageName(name)).subpackages += name
        pkg
      case pkg => pkg
    packageNamed(ClassPath.RootPackage)

    var seq = 0
    def scan(location: Location, kinds: java.util.Set[Kind], isSource: Boolean, isModule: Boolean): Unit =
      val files = fileManager.list(location, "", kinds, /* recurse = */ true).iterator
      while files.hasNext do
        val obj = files.next()
        val ext = extensionOf(obj)
        val wanted =
          if isSource then ext == ".scala" || ext == ".java"
          else ext == ClassExt || ext == ".tasty" || ext == ".betasty"
        if wanted then
          val binaryName = fileManager.inferBinaryName(location, obj)
          if binaryName != null && !(isModule && binaryName == "module-info") then
            val pkg = packageNamed(PackageNameUtils.separatePackageName(binaryName))
            val fileName = PackageNameUtils.separateClassName(binaryName) + ext
            val listed = new Listed(fileName, obj, seq, pkg)
            seq += 1
            (if isSource then pkg.sources else pkg.binaries).putIfAbsent(fileName, listed)

    if systemModules then
      for modules <- fileManager.listLocationsForModules(StandardLocation.SYSTEM_MODULES).asScala; module <- modules.asScala do
        scan(module, EnumSet.of(Kind.CLASS), isSource = false, isModule = true)
    if classPath then
      // TASTy files have no `Kind` of their own.
      scan(StandardLocation.CLASS_PATH, EnumSet.of(Kind.CLASS, Kind.OTHER), isSource = false, isModule = false)
    if fileManager.hasLocation(StandardLocation.SOURCE_PATH) then
      scan(StandardLocation.SOURCE_PATH, EnumSet.of(Kind.SOURCE, Kind.OTHER), isSource = true, isModule = false)
    packages
  end index

  override def hasPackage(pkg: String): Boolean = index.containsKey(pkg)

  override def packages(inPackage: String): Iterable[String] = index.get(inPackage) match
    case null => Nil
    case pkg => pkg.subpackages

  override def classes(inPackage: String): Iterable[BinaryFileEntry] = index.get(inPackage) match
    case null => Nil
    case pkg => pkg.classEntries

  override def sources(inPackage: String): Iterable[SourceFileEntry] = index.get(inPackage) match
    case null => Nil
    case pkg => pkg.sourceEntries

  override def findClassFile(className: String): Option[AbstractFile] =
    index.get(PackageNameUtils.separatePackageName(className)) match
      case null => None
      case pkg =>
        pkg.binaries.get(PackageNameUtils.separateClassName(className) + ClassExt) match
          case null => None
          case listed => Some(listed.file)

  override def searchLocations: Iterable[AbstractFile] =
    fileManager match
      case standard: StandardJavaFileManager if classPath =>
        standard.getLocationAsPaths(StandardLocation.CLASS_PATH).asScala.map(_.toPlainFile).toList
      case _ => Nil

  override def close(): Unit = if owned then fileManager.close()

  override def toString: String = s"JavaFileManagerClassPath(${searchLocations.mkString(java.io.File.pathSeparator)})"
end JavaFileManagerClassPath

/** Presents the files of a file manager as the compiler's own kind of file. */
private final class JavaFileObjectFiles(fileManager: JavaFileManager):
  private val standard: StandardJavaFileManager | Null = fileManager match
    case fm: StandardJavaFileManager => fm
    case _ => null

  private val archives = new ConcurrentHashMap[String, AbstractFile]

  /** @param container The directory in which siblings of the file are looked up, if any. */
  def wrap(name: String, obj: JavaFileObject, container: AbstractFile | Null): AbstractFile =
    val path = pathOf(obj)
    // A file in a directory or in the JDK image is the same file as the one a `DirectoryClassPath`
    // or a source given on the command line would denote, so it has to compare equal to it.
    if path != null && path.getFileSystem.provider.getScheme != "jar" then path.toPlainFile
    else new FileObjectFile(name, obj, container)

  /** A member of an archive, or any other file that the file manager cannot say the path of. */
  private final class FileObjectFile(override val name: String, obj: JavaFileObject, dir: AbstractFile | Null) extends AbstractFile:
    def path: String = obj.getName
    def jpath: JPath | Null = null
    override def container: Option[AbstractFile] = Option(dir)
    // Incremental compilation records a dependency on a class in a JAR as one on the JAR.
    override lazy val enclosing: Option[AbstractFile] =
      val uri = obj.toUri
      val member = if uri.getScheme == "jar" then uri.getRawSchemeSpecificPart.indexOf("!/") else -1
      if member < 0 then None
      else
        val archive = uri.getRawSchemeSpecificPart.substring(0, member)
        Some(archives.computeIfAbsent(archive, a => JPath.of(URI.create(a)).toPlainFile))
    override def isVirtual: Boolean = true
    def isDirectory: Boolean = false
    def lastModified: Long = obj.getLastModified
    def input: InputStream = obj.openInputStream()
    def output: OutputStream = unsupported()
    def iterator: Iterator[AbstractFile] = Iterator.empty
    def lookupName(name: String, directory: Boolean): AbstractFile | Null = null
    override def toString: String = path

  private def pathOf(obj: JavaFileObject): JPath | Null =
    if standard == null then null
    else
      // Thrown for a file object that is not the file manager's own, such as javac's view of a `ct.sym` entry.
      try standard.asPath(obj)
      catch case _: UnsupportedOperationException | _: IllegalArgumentException => null

  def sameDirectory(a: JavaFileObject, b: JavaFileObject): Boolean =
    val pathA = pathOf(a)
    val pathB = pathOf(b)
    if pathA != null && pathB != null then Objects.equals(pathA.getParent, pathB.getParent)
    else a.toUri.resolve(".") == b.toUri.resolve(".")
end JavaFileObjectFiles

private[dotc] object JavaFileManagerClassPath:
  /** The values of `-Yclasspath-file-manager`. */
  val Off = "off"
  val ClassPathOnly = "classpath"
  val All = "all"
  val modes: List[String] = List(Off, ClassPathOnly, All)

  private val ClassExt = FileExtension.Class.withDot

  /** How much of the classpath comes from a file manager. A tool that supplies one means it to be used. */
  def mode(using Context): String =
    val setting = ctx.settings.YclasspathFileManager.value
    if setting == Off && ctx.javaFileManager != null then ClassPathOnly else setting

  /** Whether the classes of the JDK also come from the file manager. Its public API cannot select
   *  the API of an older release, which is left to `CtSymClassPath`.
   */
  def coversJdk(release: Option[String])(using Context): Boolean =
    mode == All && release.forall(_.toInt == Runtime.version().feature())

  /** The classpath of the file manager supplied by the tool that embeds the compiler, which stays in charge of closing it. */
  def supplied(fileManager: JavaFileManager, systemModules: Boolean): ClassPath =
    new JavaFileManagerClassPath(fileManager, classPath = true, systemModules, owned = false)

  /** Classpaths for the given entries, in order.
   *
   *  One file manager covers each run of consecutive entries that the `CacheManager` considers
   *  stable, and is shared with other compilers through it. The entries in between, typically the
   *  class directories of other projects, get a file manager for this compiler alone, as nothing
   *  tells when the listing of a directory is out of date.
   */
  def create(classes: List[JPath], sources: List[JPath], systemModules: Boolean)(using Context): List[ClassPath] =
    val release = ctx.settings.javaOutputVersion.value
    val manager = ctx.cacheManager
    val registry = ctx.base.closeableRegistry

    def owned(classes: List[JPath], sources: List[JPath], systemModules: Boolean): ClassPath =
      val result = open(classes, sources, release, systemModules)
      registry.register(result)
      result

    def shareable(entry: JPath) = !ctx.settings.YdisableFlatCpCaching.value && manager.isStable(entry)

    def runs(entries: List[JPath]): List[ClassPath] = entries match
      case Nil => Nil
      case head :: _ =>
        val stable = shareable(head)
        val (run, rest) = entries.span(shareable(_) == stable)
        val classPath =
          if stable then
            val lease = manager.acquire[JavaFileManagerClassPath](
              CacheManager.CLASSPATH_FILE_MANAGER, ReleaseKey(release), run.asJava, () => open(run, Nil, release, systemModules = false))
            registry.register(lease)
            lease.value
          else owned(run, Nil, systemModules = false)
        classPath :: runs(rest)

    // The image of the running JDK does not change, so its listing has no inputs to validate.
    val jdk =
      if !systemModules then Nil
      else if ctx.settings.YdisableFlatCpCaching.value then owned(Nil, Nil, systemModules = true) :: Nil
      else
        val lease = manager.acquire[JavaFileManagerClassPath](
          CacheManager.CLASSPATH_FILE_MANAGER, ReleaseKey("system-modules"), java.util.List.of(), () => open(Nil, Nil, release, systemModules = true))
        registry.register(lease)
        lease.value :: Nil
    jdk ::: runs(classes) ::: (if sources.isEmpty then Nil else owned(Nil, sources, systemModules = false) :: Nil)

  private def open(classes: List[JPath], sources: List[JPath], release: String, systemModules: Boolean): JavaFileManagerClassPath =
    val compiler = ToolProvider.getSystemJavaCompiler
    if compiler == null then
      throw new dotty.tools.FatalError("-Yclasspath-file-manager needs the Java compiler (module jdk.compiler) at run time")
    val fileManager = compiler.getStandardFileManager(null, null, null)
    // Without `-release`, the base entries of a multi-release JAR are seen, as with the compiler's own JAR handling.
    if release.nonEmpty then fileManager.handleOption("--multi-release", java.util.List.of(release).iterator)
    if classes.nonEmpty then fileManager.setLocationFromPaths(StandardLocation.CLASS_PATH, classes.asJava)
    if sources.nonEmpty then fileManager.setLocationFromPaths(StandardLocation.SOURCE_PATH, sources.asJava)
    new JavaFileManagerClassPath(fileManager, classes.nonEmpty, systemModules, owned = true)

  /** A file manager names an archive member `archive(member)`, and other files by their path.
   *  Short of building its URI, that name is the only way to tell the extension of a file that is
   *  neither a class nor a Java source.
   */
  private def extensionOf(obj: JavaFileObject): String = obj.getKind match
    case Kind.CLASS => ClassExt
    case Kind.SOURCE => ".java"
    case _ =>
      val name = obj.getName
      val end = if name.endsWith(")") then name.length - 1 else name.length
      val dot = name.lastIndexOf('.', end - 1)
      if dot < 0 then "" else name.substring(dot, end)
end JavaFileManagerClassPath
