package dotty.tools.dotc.interfaces;

/** Supplies the files behind the paths that the compiler is given: class path entries and source files.
 *
 *  Lets a build tool compile against JARs and sources that are not on disk, and tell the compiler
 *  the version of those that are, which saves it from inspecting them.
 */
public interface FileProvider {
  /** The file for a path given in the compiler's arguments, or `null` for the compiler to look on disk.
   *
   *  A file without a `path` is read into memory. As a class path entry it must be a JAR.
   */
  InputFile resolve(String path);
}
