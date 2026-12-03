/*
 * Zinc - The incremental compiler for Scala.
 * Copyright Lightbend, Inc. and Mark Harrah
 */

package dotty.tools.xsbt;

import xsbti.AnalysisCallback;
import xsbti.Logger;
import xsbti.Reporter;
import xsbti.VirtualFile;
import xsbti.compile.CompileProgress;
import xsbti.compile.CompilerInterface3;
import xsbti.compile.CompilerResources;
import xsbti.compile.DependencyChanges;
import xsbti.compile.Output;

public final class CompilerBridge implements CompilerInterface3 {
  @Override
  public void run(VirtualFile[] sources, DependencyChanges changes, String[] options, Output output,
    AnalysisCallback callback, Reporter delegate, CompileProgress progress, Logger log) {
    run(sources, changes, options, output, callback, delegate, progress, log, null);
  }

  @Override
  public void run(VirtualFile[] sources, DependencyChanges changes, String[] options, Output output,
    AnalysisCallback callback, Reporter delegate, CompileProgress progress, Logger log, CompilerResources resources) {
    CompilerBridgeDriver driver = new CompilerBridgeDriver(options, output);
    driver.run(sources, callback, log, delegate, progress, resources);
  }
}
