package dotty.tools.xsbt;

import java.io.IOException;
import java.io.InputStream;
import java.io.UncheckedIOException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;
import java.util.function.Supplier;

import dotty.tools.dotc.interfaces.CacheManager;
import dotty.tools.dotc.interfaces.FileProvider;
import dotty.tools.dotc.interfaces.InputFile;

import xsbti.PathBasedFile;
import xsbti.VirtualFile;
import xsbti.compile.CompilerResources;

/** Hands the compiler's requests for files and for reusable resources to Zinc. */
final class ZincResources implements CacheManager, FileProvider {
  private final CompilerResources resources;

  ZincResources(CompilerResources resources) {
    this.resources = resources;
  }

  @Override
  public InputFile resolve(String path) {
    VirtualFile file = resources.resolve(path);
    return file == null ? null : new ZincFile(file);
  }

  @Override
  public <V extends AutoCloseable> Lease<V> acquire(String kind, Object key, List<? extends InputFile> inputs, Supplier<V> create) {
    List<VirtualFile> files = new ArrayList<>(inputs.size());
    for (InputFile input : inputs) files.add(asVirtualFile(input));
    CompilerResources.Lease<V> lease = resources.acquire(kind, key, files, create);
    return new Lease<V>() {
      @Override public V value() { return lease.value(); }
      @Override public void close() { lease.close(); }
    };
  }

  @Override
  public boolean isStable(InputFile classPathEntry) {
    return resources.isStable(asVirtualFile(classPathEntry));
  }

  private static VirtualFile asVirtualFile(InputFile input) {
    if (input instanceof ZincFile) return ((ZincFile) input).file;
    else if (input.path().isPresent()) return new OnDisk(input, input.path().get());
    else return new Unknown(input);
  }

  /** A file that Zinc told the compiler about. */
  private static final class ZincFile implements InputFile {
    final VirtualFile file;
    ZincFile(VirtualFile file) { this.file = file; }
    @Override public String id() { return file.id(); }
    // Not consulted, as it is Zinc that validates what it caches.
    @Override public Object version() { return Long.valueOf(file.contentHash()); }
    @Override public InputStream open() { return file.input(); }
    @Override public Optional<Path> path() {
      return file instanceof PathBasedFile ? Optional.of(((PathBasedFile) file).toPath()) : Optional.empty();
    }
  }

  /** A file that the compiler found by itself, such as `ct.sym` or a plugin. */
  private static class Unknown implements VirtualFile {
    final InputFile input;
    Unknown(InputFile input) { this.input = input; }
    @Override public String id() { return input.id(); }
    @Override public String name() { return id().substring(id().lastIndexOf('/') + 1); }
    @Override public String[] names() { return id().split("/"); }
    @Override public long contentHash() { return input.version().hashCode(); }
    @Override public InputStream input() {
      try { return input.open(); }
      catch (IOException e) { throw new UncheckedIOException(e); }
    }
    // Required by xsbti.HashedVirtualFileRef in compiler-interface 2.x.
    public String contentHashStr() { return Long.toString(contentHash()); }
    public long sizeBytes() { return -1; }
  }

  private static final class OnDisk extends Unknown implements PathBasedFile {
    private final Path path;
    OnDisk(InputFile input, Path path) { super(input); this.path = path; }
    @Override public Path toPath() { return path; }
  }
}
