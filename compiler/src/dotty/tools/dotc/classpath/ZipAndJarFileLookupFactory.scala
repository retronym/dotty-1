/*
 * Copyright (c) 2014 Contributor. All rights reserved.
 */
package dotty.tools.dotc
package classpath

import java.io.{Closeable, File}
import java.nio.file.{Files, NoSuchFileException, Path}
import java.nio.file.attribute.{BasicFileAttributes, FileTime}
import java.util.{Timer, TimerTask}
import java.util.concurrent.atomic.AtomicBoolean

import scala.collection.mutable
import scala.util.control.NonFatal

import dotty.tools.io.AbstractFile
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.util.CloseableRegistry
import FileUtils.*

/**
 * A trait providing an optional cache for classpath entries obtained from zip and jar files.
 * It allows us to e.g. reduce significantly memory used by PresentationCompilers in Scala IDE
 * when there are a lot of projects having a lot of common dependencies.
 */
private sealed trait ZipAndJarFileLookupFactory {
  // Keyed by `-release`, which selects the entries seen in a multi-release JAR.
  private val cache = new FileBasedCache[String, ClassPath & Closeable]

  def create(zipFile: AbstractFile)(using Context): ClassPath =
    val release = ctx.settings.javaOutputVersion.value
    val jFile = zipFile.file
    val registry = ctx.base.closeableRegistry
    if ctx.settings.YdisableFlatCpCaching.value || jFile == null then
      val result = createForZipFile(zipFile, jFile, release)
      registry.register(result)
      result
    else
      cache.getOrCreate(release, jFile.toPath :: Nil, () => createForZipFile(zipFile, jFile, release), registry)

  protected def createForZipFile(zipFile: AbstractFile, jFile: File | Null, release: String): ClassPath & Closeable

}

/**
 * Manages creation of classpath for class files placed in zip and jar files.
 * It should be the only way of creating them as it provides caching.
 */
private object ZipAndJarClassPathFactory extends ZipAndJarFileLookupFactory {
  private class ZipArchiveClassPath(protected override val zipFile: File, protected override val release: String)
    extends ZipArchiveFileLookup[BinaryFileEntry] {

    override def findClassFile(className: String): Option[AbstractFile] =
      file(className).map(_.file)

    override def classes(inPackage: String): Iterable[BinaryFileEntry] = files(inPackage)

    override protected def createFileEntry(file: AbstractFile): BinaryFileEntry = BinaryFileEntry(file)

    override protected def isRequiredFileType(file: AbstractFile): Boolean =
      file.exists && (file.ext.isTasty || (file.ext.isClass && !file.hasSiblingTasty))
  }

  override protected def createForZipFile(zipFile: AbstractFile, jFile: File | Null, release: String): ClassPath & Closeable =
    if (jFile == null) throw new IllegalArgumentException(s"Abstract files which don't have an underlying file are not supported. There was $zipFile")
    else ZipArchiveClassPath(jFile, release)
}

/**
 * Manages creation of classpath for source files placed in zip and jar files.
 * It should be the only way of creating them as it provides caching.
 */
private object ZipAndJarSourcePathFactory extends ZipAndJarFileLookupFactory {
  private class ZipArchiveSourcePath(protected override val zipFile: File, protected override val release: String) extends ZipArchiveFileLookup[SourceFileEntry] {
    override def sources(inPackage: String): Iterable[SourceFileEntry] = files(inPackage)

    override protected def createFileEntry(file: AbstractFile): SourceFileEntry = SourceFileEntry(file)
    override protected def isRequiredFileType(file: AbstractFile): Boolean = file.ext.isSourceExtension
  }

  override protected def createForZipFile(zipFile: AbstractFile, jFile: File | Null, release: String): ClassPath & Closeable =
    assert(jFile != null, "Zip file in ZipAndJarSourcePathFactory cannot be null")
    ZipArchiveSourcePath(jFile, release)
}

/** A cache of values derived from a set of files, shared by every compiler in the JVM.
 *
 *  A compiler that obtains a value holds a reference to it until its `CloseableRegistry` is closed.
 *  A value that is no longer referenced is closed and evicted, after a delay that gives the next
 *  compiler a chance to reuse it. A value whose files have since changed is replaced, and closed
 *  as soon as its last reference is released.
 */
private[dotc] final class FileBasedCache[K, T <: Closeable]:
  import FileBasedCache.{deferCloseMs, timer}

  private type Key = (K, Seq[Path])
  private case class Stamp(lastModified: FileTime, size: Long, fileKey: Object)
  private final class Entry(val key: Key, val stamps: Seq[Stamp], val value: T):
    var references = 0
    var deferredClose: TimerTask | Null = null

  // All state, including that of the entries, is guarded by the monitor of `cache`.
  private val cache = mutable.Map.empty[Key, Entry]
  private val NoFileKey = new Object

  def getOrCreate(k: K, paths: Seq[Path], create: () => T, registry: CloseableRegistry): T = cache.synchronized:
    val key: Key = (k, paths)
    val stamps = paths.map(stamp)
    val entry = cache.get(key) match
      case Some(e) if e.stamps == stamps => e
      case stale =>
        stale.foreach(retire)
        val e = new Entry(key, stamps, create())
        cache(key) = e
        e
    entry.references += 1
    cancelDeferredClose(entry)
    registry.register(new Reference(entry))
    entry.value

  /** Evicts all entries. Those still referenced are closed when their last reference is released. */
  def clear(): Unit = cache.synchronized:
    cache.values.toList.foreach(retire)

  private def stamp(path: Path): Stamp =
    try
      val attrs = Files.readAttributes(path, classOf[BasicFileAttributes])
      // The file key is only null on some platforms, where the other attributes have to suffice.
      val fileKey = attrs.fileKey()
      Stamp(attrs.lastModifiedTime(), attrs.size(), if fileKey == null then NoFileKey else fileKey)
    catch case _: NoSuchFileException =>
      // Equal to no other stamp, so that a value created from a missing file is never reused.
      Stamp(FileTime.fromMillis(0), -1, new Object)

  /** One compiler's hold on an entry, released when the compiler is closed. */
  private final class Reference(entry: Entry) extends Closeable:
    private val released = new AtomicBoolean(false)
    override def close(): Unit = if released.compareAndSet(false, true) then cache.synchronized:
      entry.references -= 1
      if entry.references == 0 then
        if isCurrent(entry) && deferCloseMs > 0 then deferClose(entry)
        else retire(entry)

  private def isCurrent(entry: Entry): Boolean = cache.get(entry.key).exists(_ eq entry)

  /** Removes the entry from the cache, and closes its value unless a compiler is still using it. */
  private def retire(entry: Entry): Unit =
    cancelDeferredClose(entry)
    if isCurrent(entry) then cache.remove(entry.key)
    if entry.references == 0 then
      try entry.value.close()
      catch case NonFatal(_) => ()

  private def deferClose(entry: Entry): Unit =
    val task: TimerTask = new TimerTask:
      override def run(): Unit = cache.synchronized:
        if entry.deferredClose eq this then retire(entry)
    entry.deferredClose = task
    timer.schedule(task, deferCloseMs.toLong)

  private def cancelDeferredClose(entry: Entry): Unit =
    val task = entry.deferredClose
    if task != null then
      task.cancel()
      entry.deferredClose = null

private[dotc] object FileBasedCache:
  // How long an unreferenced value stays in the cache. Too long, and (on Windows) the JARs it holds
  // open cannot be overwritten. Too short, and it is evicted before the next sub-project compilation
  // can reuse it. The property is the one read by Scala 2.
  private val deferCloseMs: Int = Integer.getInteger("scalac.filebasedcache.defer.close.ms", 1000).nn
  private lazy val timer = new Timer("scalac-filebasedcache-close", true)
