package dotty.tools.dotc.interfaces;

import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Path;
import java.util.Optional;

/** A file that the compiler reads: a JAR on the class path, a source file, a plugin.
 *
 *  A build tool supplies its own through a `FileProvider`, for a file that it holds in memory,
 *  fetches on demand, or already knows the hash of. The compiler uses its own implementation
 *  for the files it finds on disk.
 */
public interface InputFile {
  /** Identifies the file. Two files with equal ids are the same file, perhaps at different times. */
  String id();

  /** Equal to an earlier result if and only if the content is unchanged since: a content hash,
   *  or attributes that change whenever the file is written. Has value equality.
   */
  Object version();

  /** The content. */
  InputStream open() throws IOException;

  /** A file on disk with this content, if there is one, which the compiler then reads in place of `open`. */
  default Optional<Path> path() {
    return Optional.empty();
  }
}
