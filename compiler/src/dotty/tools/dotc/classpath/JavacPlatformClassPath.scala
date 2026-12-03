package dotty.tools.dotc
package classpath

import java.io.Closeable
import java.net.URI
import javax.lang.model.element.{Element, ModuleElement, PackageElement, TypeElement}
import javax.lang.model.util.Elements
import javax.tools.{Diagnostic, JavaFileManager, JavaFileObject, SimpleJavaFileObject, ToolProvider}

import scala.collection.mutable
import scala.jdk.CollectionConverters.*

import com.sun.source.util.JavacTask

import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.interfaces.CacheManager
import dotty.tools.dotc.report
import dotty.tools.io.AbstractFile

/** The classes of the JDK and of the module path, as javac resolves them for a set of its own options.
 *
 *  Which release of the platform is seen (`--release`), which JDK it comes from (`--system`), which
 *  modules are resolved (`--module-path`, `--add-modules`, `--limit-modules`), what they contain
 *  (`--patch-module`) and which of their packages are visible (`exports` in their descriptors,
 *  `--add-exports`) is all decided by javac, so that the options mean here what they mean there.
 *
 *  javac's file manager does not take `--release`, which is implemented by the compiler around it.
 *  This classpath therefore asks a compilation task of javac for its modules, packages and classes,
 *  and for the file each class was read from.
 *
 *  The packages that a module does not export are listed too, because the class files of exported
 *  packages refer to them (`jdk.incubator.vector` to `jdk.internal.vm.vector`). Rejecting a reference
 *  from source to such a package, as javac does, is left to a check that asks `isExported`.
 *
 *  @param options     Options of javac.
 *  @param fileManager The file manager of the tool that embeds the compiler, if it supplies one. It may
 *                     already hold a module path or a system location, and is not closed here.
 */
private[dotc] final class JavacPlatformClassPath(options: List[String], fileManager: JavaFileManager | Null) extends ClassPath, Closeable:
  import JavacPlatformClassPath.*

  private val compiler = ToolProvider.getSystemJavaCompiler match
    case null => throw new dotty.tools.FatalError("-Yclasspath-file-manager needs the Java compiler (module jdk.compiler) at run time")
    case c => c
  private val ownFileManager = if fileManager == null then compiler.getStandardFileManager(null, null, null) else null
  private val usedFileManager = if fileManager == null then ownFileManager.nn else fileManager
  private val files = new JavaFileObjectFiles(usedFileManager)

  private val errors = mutable.ListBuffer.empty[String]

  /** What javac had to say about the options. */
  def problems: List[String] = errors.toList

  // javac's symbol table is not thread-safe. All use of `elements` holds the monitor of this classpath.
  private val elements: Elements | Null =
    // A task resolves modules only once it has something to compile.
    val nothing = new SimpleJavaFileObject(URI.create("string:///Nothing.java"), JavaFileObject.Kind.SOURCE):
      override def getCharContent(ignoreEncodingErrors: Boolean): CharSequence = "class Nothing {}"
    try
      val task = compiler.getTask(
        null, usedFileManager,
        d => if d.getKind == Diagnostic.Kind.ERROR then errors += d.getMessage(null),
        options.asJava, null, java.util.List.of(nothing)).asInstanceOf[JavacTask]
      task.analyze()
      task.getElements
    catch case e: (IllegalArgumentException | IllegalStateException) =>
      errors += e.getMessage
      null

  private final class Package(val name: String):
    val subpackages = mutable.LinkedHashSet.empty[String]
    var exported = false
    // Of a package that no module exports, only the name and the module are known until it is asked for.
    var module: ModuleElement | Null = null
    private var myElement: PackageElement | Null = null
    def element: PackageElement | Null =
      if myElement == null && module != null then myElement = elements.nn.getPackageElement(module, name)
      myElement
    def exportAs(element: PackageElement): Unit =
      exported = true
      myElement = element

    lazy val topLevel: Map[String, TypeElement] = element match
      case null => Map.empty
      case element =>
        element.getEnclosedElements.asScala.collect { case t: TypeElement => t.getSimpleName.toString -> t }.toMap

    lazy val classEntries: Seq[BinaryFileEntry] =
      topLevel.valuesIterator.flatMap(fileOf).map(BinaryFileEntry(_)).toSeq

  private val classFiles = mutable.HashMap.empty[TypeElement, Option[AbstractFile]]

  private def fileOf(tpe: TypeElement): Option[AbstractFile] = classFiles.getOrElseUpdate(tpe,
    getFileObjectOf.nn.invoke(elements, tpe) match
      case obj: JavaFileObject =>
        // The API of an older release is stored in `ct.sym` as `.sig` files.
        val name = obj.getName
        val ext = if name.endsWith(".sig") || name.endsWith(".sig)") then ".sig" else ".class"
        Some(files.wrap(binarySimpleName(tpe) + ext, obj, null))
      case _ => None)

  private def binarySimpleName(tpe: TypeElement): String = tpe.getEnclosingElement match
    case outer: TypeElement => binarySimpleName(outer) + "$" + tpe.getSimpleName
    case _ => tpe.getSimpleName.toString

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
    if elements != null then
      for module <- elements.getAllModuleElements.asScala; directive <- module.getDirectives.asScala do
        directive match
          case exports: ModuleElement.ExportsDirective if exports.getTargetModules == null =>
            packageNamed(exports.getPackage.getQualifiedName.toString).exportAs(exports.getPackage)
          case _ =>
      for module <- elements.getAllModuleElements.asScala if !module.isUnnamed; name <- concealedPackages(module) do
        val pkg = packageNamed(name)
        if !pkg.exported && pkg.module == null then pkg.module = module
      // javac checks these when it resolves a name, and does not add them to the descriptor of the module.
      for case AddExports(moduleName, packageName) <- addExports(options) do
        val module = elements.getModuleElement(moduleName)
        val pkg = if module == null then null else elements.getPackageElement(module, packageName)
        if pkg != null then packageNamed(packageName).exportAs(pkg)
    packages

  // All packages of a module are named in its descriptor. That of an older release (`ct.sym`) cannot be
  // read, and holds little but the exported packages.
  private def concealedPackages(module: ModuleElement): Iterable[String] =
    try getFileObjectOf.nn.invoke(elements, module) match
      case obj: JavaFileObject =>
        val in = obj.openInputStream()
        try java.lang.module.ModuleDescriptor.read(in).packages.asScala finally in.close()
      case _ => Nil
    catch case _: (java.lang.reflect.InvocationTargetException | java.io.IOException | java.lang.module.InvalidModuleDescriptorException) => Nil

  /** Is the package exported to code on the classpath, by its module or by `--add-exports`? */
  def isExported(pkg: String): Boolean = synchronized:
    index.get(pkg) match
      case null => false
      case pkg => pkg.exported

  override def hasPackage(pkg: String): Boolean = synchronized(index.containsKey(pkg))

  override def packages(inPackage: String): Iterable[String] = synchronized:
    index.get(inPackage) match
      case null => Nil
      case pkg => pkg.subpackages.toList

  override def classes(inPackage: String): Iterable[BinaryFileEntry] = synchronized:
    index.get(inPackage) match
      case null => Nil
      case pkg => pkg.classEntries

  override def findClassFile(className: String): Option[AbstractFile] = synchronized:
    index.get(PackageNameUtils.separatePackageName(className)) match
      case null => None
      case pkg =>
        val simpleName = PackageNameUtils.separateClassName(className)
        // A `$` separates a nested class from its outer class, or is part of a name.
        def nested(outer: TypeElement, names: List[String]): Option[TypeElement] = names match
          case Nil => Some(outer)
          case _ =>
            (1 to names.length).iterator.flatMap: n =>
              val name = names.take(n).mkString("$")
              outer.getEnclosedElements.asScala.collectFirst { case t: TypeElement if t.getSimpleName.contentEquals(name) => t }
                .flatMap(nested(_, names.drop(n)))
            .nextOption()
        val names = simpleName.split('$').toList
        val found = pkg.topLevel.get(simpleName).orElse:
          (1 to names.length).iterator.flatMap: n =>
            pkg.topLevel.get(names.take(n).mkString("$")).flatMap(nested(_, names.drop(n)))
          .nextOption()
        found.flatMap(fileOf)

  override def searchLocations: Iterable[AbstractFile] = Nil

  override def close(): Unit = if ownFileManager != null then ownFileManager.close()

  override def toString: String = s"JavacPlatformClassPath(${options.mkString(" ")})"
end JavacPlatformClassPath

private[dotc] object JavacPlatformClassPath:
  // Since Java 18. Before that, nothing public says which file a class of a javac task was read from.
  private val getFileObjectOf: java.lang.reflect.Method | Null =
    try classOf[Elements].getMethod("getFileObjectOf", classOf[Element])
    catch case _: NoSuchMethodException => null

  def isSupported: Boolean = getFileObjectOf != null

  /** The options that javac is given: `-release`, and those of `-Yclasspath-javac-options`. */
  def options(release: Option[String])(using Context): List[String] =
    release.toList.flatMap(r => List("--release", r))
    ::: ctx.settings.YclasspathJavacOptions.value.split("\\s+").nn.toList.map(_.nn).filter(_.nonEmpty)

  def create(release: Option[String])(using Context): ClassPath =
    val opts = options(release)
    val registry = ctx.base.closeableRegistry
    val classPath = ctx.javaFileManager match
      case null if !ctx.settings.YdisableFlatCpCaching.value && !opts.exists(namesFiles) =>
        // Nothing but the running JDK is read, which does not change.
        val lease = ctx.cacheManager.acquire[JavacPlatformClassPath](
          CacheManager.CLASSPATH_FILE_MANAGER, ReleaseKey("javac " + opts.mkString(" ")), java.util.List.of(),
          () => new JavacPlatformClassPath(opts, null))
        registry.register(lease)
        lease.value
      case fileManager =>
        val result = new JavacPlatformClassPath(opts, fileManager)
        registry.register(result)
        result
    classPath.problems.foreach(problem => report.error(s"javac does not accept the options ${opts.mkString(" ")}: $problem"))
    classPath

  private def namesFiles(option: String): Boolean =
    List("--system", "--module-path", "-p", "--upgrade-module-path", "--patch-module", "--module-source-path").exists: name =>
      option == name || option.startsWith(name + "=")

  private final case class AddExports(module: String, pkg: String)

  /** The packages that `--add-exports` exports to the unnamed module. */
  private def addExports(options: List[String]): List[AddExports] =
    def parse(value: String): Option[AddExports] = value match
      case s"$module/$pkg=$targets" if targets.split(',').contains("ALL-UNNAMED") => Some(AddExports(module, pkg))
      case _ => None
    options match
      case "--add-exports" :: value :: rest => parse(value).toList ::: addExports(rest)
      case s"--add-exports=$value" :: rest => parse(value).toList ::: addExports(rest)
      case _ :: rest => addExports(rest)
      case Nil => Nil
end JavacPlatformClassPath
