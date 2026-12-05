package dotty.tools.dotc
package classpath

import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.interfaces.InputFile
import dotty.tools.dotc.util.DiskFile
import dotty.tools.io.{AbstractFile, InMemoryArchive, PlainFile, VirtualFile}

/** Turns the paths that the compiler is given into files, asking the `FileProvider` of the context first. */
private[dotc] object InputFiles:

  /** The file that the build tool has for `path`, or null if it is left to the disk. */
  def provided(path: String)(using Context): InputFile | Null =
    val provider = ctx.fileProvider
    if provider == null then null
    else ctx.base.providedFiles.getOrElseUpdate(path, Option(provider.resolve(path))).orNull

  /** The JAR or directory of classes at `path`, or null if there is none. */
  def classContainer(path: String)(using Context): AbstractFile | Null =
    val release = ctx.settings.javaOutputVersion.value
    provided(path) match
      case null => AbstractFile.getDirectory(path, release)
      case file => located(file, onDisk = AbstractFile.getDirectory(_, release), inMemory = inMemoryArchive(_, release))

  /** An entry for a class loader at `path`, which need not exist yet. */
  def classLoaderEntry(path: String)(using Context): AbstractFile =
    provided(path) match
      case null => PlainFile(dotty.tools.io.Path(path))
      case file => located(file, onDisk = p => PlainFile(dotty.tools.io.Path(p)), inMemory = inMemoryArchive(_, ctx.settings.javaOutputVersion.value)).nn

  /** The source file at `path`. */
  def source(path: String)(using Context): AbstractFile =
    provided(path) match
      case null => new PlainFile(dotty.tools.io.Path(path))
      case file => located(file, onDisk = p => new PlainFile(dotty.tools.io.Path(p)), inMemory = f => new VirtualFile(f.id, readAll(f))).nn

  /** The file to give the `CacheManager` as the input that `file` was read from. */
  def of(file: AbstractFile)(using Context): InputFile =
    ctx.base.inputFilesByPath.getOrElse(file.path, new DiskFile(file.jpath.nn))

  private def located(file: InputFile, onDisk: java.nio.file.Path => AbstractFile | Null, inMemory: InputFile => AbstractFile)(using Context): AbstractFile | Null =
    val result = if file.path.isPresent then onDisk(file.path.get) else inMemory(file)
    if result != null then ctx.base.inputFilesByPath(result.path) = file
    result

  private def inMemoryArchive(file: InputFile, release: String): AbstractFile =
    new InMemoryArchive(file.id, () => file.open(), release)

  private def readAll(file: InputFile): Array[Byte] =
    val in = file.open()
    try in.readAllBytes() finally in.close()
