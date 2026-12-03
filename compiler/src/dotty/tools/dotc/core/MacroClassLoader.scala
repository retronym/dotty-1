package dotty.tools.dotc.core

import dotty.tools.io.{AbstractFile, AbstractFileClassLoader}
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Mode
import dotty.tools.dotc.util.Property
import dotty.tools.dotc.reporting.trace
import dotty.tools.dotc.classpath.{CachedClassLoaders, ClassPath}

object MacroClassLoader {

  /** A key to be used in a context property that caches the class loader used for macro expansion */
  private val MacroClassLoaderKey = new Property.Key[ClassLoader]

  /** Get the macro class loader */
  def fromContext(using Context): ClassLoader =
    if ctx.mode.is(Mode.Interactive) then
      // In interactive mode (:dep/:jar), classpath can change during the session.
      // Recompute on demand from the current platform classpath.
      makeMacroClassLoader
    else
      ctx.property(MacroClassLoaderKey).getOrElse(makeMacroClassLoader)

  /** Context with a cached macro class loader that can be accessed with `macroClassLoader` */
  def init(ctx: FreshContext): ctx.type =
    ctx.setProperty(MacroClassLoaderKey, makeMacroClassLoader(using ctx))

  private def makeMacroClassLoader(using Context): ClassLoader = trace("new macro class loader") {
    val dirs: List[AbstractFile] =
      def settingsUrls: List[AbstractFile] =
        val entries = ClassPath.expandPath(ctx.settings.classpath.value, expandStar=true)
        entries.map(cp => dotty.tools.io.PlainFile(dotty.tools.io.Path(cp))) // may not exist, that's OK

      if ctx.mode.is(Mode.Interactive) then
        try
          ctx.platform.classPath.searchLocations.toList
        catch
          case _: IllegalStateException =>
            settingsUrls
      else
        settingsUrls
    val out = ctx.settings.outputDir.value // to find classes in case of suspended compilation
    val release = ctx.settings.javaOutputVersion.value
    val policy = ctx.settings.YcacheMacroClassLoader.value
    if ctx.mode.is(Mode.Interactive) then
      // Created on each use and never closed explicitly, as the compiler instance lives on.
      new AbstractFileClassLoader(dirs ++ Seq(out), release, getClass.getClassLoader)
    else if policy == CachedClassLoaders.NoCaching then
      val loader = new AbstractFileClassLoader(dirs ++ Seq(out), release, getClass.getClassLoader)
      ctx.base.closeableRegistry.register(loader)
      loader
    else
      // The output directory, and any other directory, changes between runs, so only the JARs
      // are behind the shared loader. This loader sees them as its parent.
      val (jars, others) = dirs.partition(dir => CachedClassLoaders.isCacheable(dir.jpath.nn))
      val parent =
        if jars.isEmpty then getClass.getClassLoader
        else CachedClassLoaders.jarLoader(jars.map(_.jpath.nn), release, policy)
      val loader = new AbstractFileClassLoader(others ++ Seq(out), release, parent)
      ctx.base.closeableRegistry.register(loader)
      loader
  }
}
