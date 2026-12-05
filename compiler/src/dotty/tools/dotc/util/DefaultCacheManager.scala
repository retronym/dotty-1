package dotty.tools.dotc.util

import java.io.Closeable
import java.io.InputStream
import java.nio.file.{Files, NoSuchFileException, Path}
import java.nio.file.attribute.{BasicFileAttributes, FileTime}
import java.util.Optional
import java.util.{Timer, TimerTask}
import java.util.concurrent.atomic.AtomicBoolean
import java.util.function.Supplier

import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.{Success, Try}
import scala.util.control.NonFatal

import dotty.tools.dotc.interfaces.{CacheManager, InputFile}
import dotty.tools.dotc.interfaces.CacheManager.Lease

/** A `CacheManager` that shares a value between the compilers that lease it, and closes it once none does.
 *
 *  @param deferCloseMillis  How long a value that is no longer leased stays available for reuse.
 *                           Zero closes it at once. A negative value keeps it until `releaseUnused`,
 *                           `invalidate` or `close` is called, which suits a build tool that knows when
 *                           a build ends or a file is about to be overwritten.
 *  @param checkStamps       Whether a value is replaced when the version of one of its input files has changed.
 *                           A tool whose inputs are immutable can turn this off.
 */
class DefaultCacheManager(deferCloseMillis: Long, checkStamps: Boolean = true) extends CacheManager, Closeable:
  import DefaultCacheManager.timer

  private case class Key(kind: String, key: Object, inputs: Seq[String])
  private final class Entry(val key: Key, val stamps: Seq[Object], create: Supplier[? <: AutoCloseable]):
    var leases = 0
    var deferredClose: TimerTask | Null = null

    // Created on first use under the monitor of the entry, so that compilers creating different
    // values do not wait for each other.
    private var created: Try[AutoCloseable] | Null = null
    def value: AutoCloseable = synchronized:
      if created == null then created = Try(create.get())
      created.nn.get
    def closeValue(): Unit = synchronized:
      created match
        case Success(v) => try v.close() catch case NonFatal(_) => ()
        case _ =>

  // All other state, including that of the entries, is guarded by the monitor of `entries`.
  private val entries = mutable.Map.empty[Key, Entry]

  def acquire[V <: AutoCloseable](kind: String, key: Object, inputs: java.util.List[? <: InputFile], create: Supplier[V]): Lease[V] =
    val entry = entries.synchronized:
      val files = inputs.asScala.toList
      val k = Key(kind, key, files.map(_.id))
      val stamps = if checkStamps then files.map(_.version) else Nil
      val entry = entries.get(k) match
        case Some(e) if e.stamps == stamps => e
        case stale =>
          stale.foreach(retire)
          val e = new Entry(k, stamps, create)
          entries(k) = e
          e
      entry.leases += 1
      cancelDeferredClose(entry)
      entry
    val lease = new EntryLease[V](entry)
    var created = false
    try
      entry.value
      created = true
    finally
      if !created then
        // Not to be handed to the next compiler, which gets to try again.
        entries.synchronized(if isCurrent(entry) then entries.remove(entry.key))
        lease.close()
    lease

  /** Stops sharing every value derived from the file with this id, and closes those that are not leased. */
  def invalidate(id: String): Unit = entries.synchronized:
    entries.values.filter(_.key.inputs.contains(id)).toList.foreach(retire)

  /** Stops sharing every value derived from this file on disk, and closes those that are not leased.
   *  To be called before overwriting or deleting the file.
   */
  def invalidate(file: Path): Unit = invalidate(DiskFile(file).id)

  /** Closes every value that is not leased. */
  def releaseUnused(): Unit = entries.synchronized:
    entries.values.filter(_.leases == 0).toList.foreach(retire)

  /** Stops sharing every value. Those still leased are closed when their last lease ends. */
  def close(): Unit = entries.synchronized:
    entries.values.toList.foreach(retire)

  /** The number of values available for sharing. */
  def size: Int = entries.synchronized(entries.size)

  private final class EntryLease[V](entry: Entry) extends Lease[V]:
    private val ended = new AtomicBoolean(false)
    def value(): V = entry.value.asInstanceOf[V]
    override def close(): Unit = if ended.compareAndSet(false, true) then entries.synchronized:
      entry.leases -= 1
      if entry.leases == 0 then
        if !isCurrent(entry) || deferCloseMillis == 0 then retire(entry)
        else if deferCloseMillis > 0 then deferClose(entry)

  private def isCurrent(entry: Entry): Boolean = entries.get(entry.key).exists(_ eq entry)

  /** Stops sharing the entry, and closes its value unless a compiler is still using it. */
  private def retire(entry: Entry): Unit =
    cancelDeferredClose(entry)
    if isCurrent(entry) then entries.remove(entry.key)
    if entry.leases == 0 then entry.closeValue()

  private def deferClose(entry: Entry): Unit =
    val task: TimerTask = new TimerTask:
      override def run(): Unit = entries.synchronized:
        if entry.deferredClose eq this then retire(entry)
    entry.deferredClose = task
    timer.schedule(task, deferCloseMillis)

  private def cancelDeferredClose(entry: Entry): Unit =
    val task = entry.deferredClose
    if task != null then
      task.cancel()
      entry.deferredClose = null

object DefaultCacheManager:
  // How long an unleased value stays available by default. Too long, and (on Windows) the JARs it
  // holds open cannot be overwritten. Too short, and it is closed before the next sub-project
  // compilation can reuse it. The property is the one read by Scala 2.
  private val defaultDeferCloseMillis: Long = Integer.getInteger("scalac.filebasedcache.defer.close.ms", 1000).nn.toLong
  private lazy val timer = new Timer("scalac-cache-close", true)

  /** The manager used by a compiler that is not given one, shared by all such compilers in the JVM. */
  val global: DefaultCacheManager = new DefaultCacheManager(defaultDeferCloseMillis)

/** A file on disk, as the compiler sees one that no `FileProvider` claims.
 *  Its version is its modification time, size and, where the platform has one, its file key.
 */
final class DiskFile(file: Path) extends InputFile:
  private val absolute = file.toAbsolutePath.normalize
  val id: String = absolute.toString
  def version(): Object =
    try
      val attrs = Files.readAttributes(absolute, classOf[BasicFileAttributes])
      // The file key is only null on some platforms, where the other attributes have to suffice.
      val fileKey = attrs.fileKey()
      DiskFile.Stamp(attrs.lastModifiedTime(), attrs.size(), if fileKey == null then DiskFile.NoFileKey else fileKey)
    catch case _: NoSuchFileException =>
      // Equal to no other version, so that a value created from a missing file is never reused.
      new Object
  def open(): InputStream = Files.newInputStream(absolute)
  override def path(): Optional[Path] = Optional.of(file)

object DiskFile:
  private case class Stamp(lastModified: FileTime, size: Long, fileKey: Object)
  private val NoFileKey = new Object
