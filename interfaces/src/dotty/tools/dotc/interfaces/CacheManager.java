package dotty.tools.dotc.interfaces;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.function.Supplier;

/** Decides how long the compiler's expensive, reusable resources live, and which compilers share them.
 *
 *  The compiler asks for each such resource through `acquire`, and holds the returned lease until the
 *  compiler instance is closed. A build tool can implement this interface to keep resources for the
 *  length of a build, to release a JAR just before overwriting it, to skip validation of inputs it
 *  knows to be immutable, or to limit sharing to one build.
 *
 *  The values are internal to one version of the compiler. An implementation stores and closes them
 *  but must not otherwise use them. Keys from different compilers never compare equal, so one
 *  manager can serve several compiler versions.
 *
 *  Implementations must be thread-safe.
 */
public interface CacheManager {
  /** The contents of a JAR on the class path. */
  String CLASSPATH_JAR = "classpath-jar";
  /** The contents of a JAR on the source path. */
  String SOURCEPATH_JAR = "sourcepath-jar";
  /** The contents of several consecutive class path entries, seen through a `javax.tools.JavaFileManager`. */
  String CLASSPATH_FILE_MANAGER = "classpath-file-manager";
  /** A class loader for the JARs that macros are loaded from. */
  String MACRO_CLASS_LOADER = "macro-class-loader";
  /** A class loader for a compiler plugin. */
  String PLUGIN_CLASS_LOADER = "plugin-class-loader";

  /** A value of the given kind for `key`, derived from the files `inputs`.
   *
   *  Returns a value created earlier for an equal kind, key and inputs if the implementation still
   *  holds one and considers it valid for the current state of `inputs`. Otherwise it calls `create`.
   *
   *  A value must not be closed while a lease on it is open. The implementation may stop handing
   *  out a value at any time.
   *
   *  @param kind   One of the constants of this interface, or a kind added by a later compiler.
   *  @param key    Distinguishes values of one kind derived from the same inputs. Has value equality.
   *  @param inputs The files that the value is derived from, in an order that is part of its identity.
   *  @param create Creates the value. Called at most once.
   */
  <V extends AutoCloseable> Lease<V> acquire(String kind, Object key, List<Path> inputs, Supplier<V> create);

  /** Whether a class path entry may be part of a class loader that is shared between compilers.
   *
   *  The classes of an entry that is not stable are loaded afresh by each compiler. By default only
   *  JAR files are stable, as the contents of a directory can change without its attributes changing.
   *  A tool that knows more can say so, for example for the class directory of an upstream project
   *  that it will not recompile while compilers that depend on it are open. It is then responsible
   *  for no longer handing out a loader whose entries have changed.
   */
  default boolean isStable(Path classPathEntry) {
    Path name = classPathEntry.getFileName();
    if (name == null) return false;
    String n = name.toString();
    return (n.endsWith(".jar") || n.endsWith(".zip")) && Files.isRegularFile(classPathEntry);
  }

  /** One compiler's hold on a value. */
  interface Lease<V> extends AutoCloseable {
    V value();

    /** Ends this hold. Does not close the value, which the manager does when it sees fit. Idempotent. */
    @Override void close();
  }
}
