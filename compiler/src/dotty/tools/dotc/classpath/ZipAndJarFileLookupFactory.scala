/*
 * Copyright (c) 2014 Contributor. All rights reserved.
 */
package dotty.tools.dotc
package classpath

import java.io.Closeable

import dotty.tools.io.{AbstractFile, InMemoryArchive}
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.interfaces.CacheManager
import FileUtils.*

/**
 * A trait providing an optional cache for classpath entries obtained from zip and jar files.
 * It allows us to e.g. reduce significantly memory used by PresentationCompilers in Scala IDE
 * when there are a lot of projects having a lot of common dependencies.
 */
private sealed trait ZipAndJarFileLookupFactory {
  /** The `CacheManager` kind of the entries this factory creates. */
  protected def kind: String

  def create(zipFile: AbstractFile)(using Context): ClassPath =
    val release = ctx.settings.javaOutputVersion.value
    val registry = ctx.base.closeableRegistry
    if !zipFile.isInstanceOf[InMemoryArchive] && zipFile.file == null then
      throw new IllegalArgumentException(s"Abstract files which don't have an underlying file are not supported. There was $zipFile")
    else if ctx.settings.YdisableFlatCpCaching.value then
      val result = createForZipFile(zipFile, release)
      registry.register(result)
      result
    else
      val lease = ctx.cacheManager.acquire[ClassPath & Closeable](
        kind, ReleaseKey(release), java.util.List.of(InputFiles.of(zipFile)), () => createForZipFile(zipFile, release))
      registry.register(lease)
      lease.value

  protected def createForZipFile(zipFile: AbstractFile, release: String): ClassPath & Closeable

}

/**
 * Manages creation of classpath for class files placed in zip and jar files.
 * It should be the only way of creating them as it provides caching.
 */
private object ZipAndJarClassPathFactory extends ZipAndJarFileLookupFactory {
  protected def kind: String = CacheManager.CLASSPATH_JAR

  private class ZipArchiveClassPath(protected override val zipFile: AbstractFile, protected override val release: String)
    extends ZipArchiveFileLookup[BinaryFileEntry] {

    override def findClassFile(className: String): Option[AbstractFile] =
      file(className).map(_.file)

    override def classes(inPackage: String): Iterable[BinaryFileEntry] = files(inPackage)

    override protected def createFileEntry(file: AbstractFile): BinaryFileEntry = BinaryFileEntry(file)

    override protected def isRequiredFileType(file: AbstractFile): Boolean =
      file.exists && (file.ext.isTasty || (file.ext.isClass && !file.hasSiblingTasty))
  }

  override protected def createForZipFile(zipFile: AbstractFile, release: String): ClassPath & Closeable =
    ZipArchiveClassPath(zipFile, release)
}

/**
 * Manages creation of classpath for source files placed in zip and jar files.
 * It should be the only way of creating them as it provides caching.
 */
private object ZipAndJarSourcePathFactory extends ZipAndJarFileLookupFactory {
  protected def kind: String = CacheManager.SOURCEPATH_JAR

  private class ZipArchiveSourcePath(protected override val zipFile: AbstractFile, protected override val release: String) extends ZipArchiveFileLookup[SourceFileEntry] {
    override def sources(inPackage: String): Iterable[SourceFileEntry] = files(inPackage)

    override protected def createFileEntry(file: AbstractFile): SourceFileEntry = SourceFileEntry(file)
    override protected def isRequiredFileType(file: AbstractFile): Boolean = file.ext.isSourceExtension
  }

  override protected def createForZipFile(zipFile: AbstractFile, release: String): ClassPath & Closeable =
    ZipArchiveSourcePath(zipFile, release)
}

/** The compiler's part of a cache key for a value that depends on `-release`, which selects the
 *  entries seen in a multi-release JAR. As a class of this compiler, it never equals a key made
 *  by another version of the compiler that shares the `CacheManager`.
 */
private[dotc] final case class ReleaseKey(release: String)
