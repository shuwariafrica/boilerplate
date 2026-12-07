import sbt.*
import sbt.Keys.*

import org.scalajs.sbtplugin.ScalaJSPlugin
import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport.*
import snx.sbt.SNXImports.SNX
import snx.sbt.SNXPlugin

/** Whether the edit-run loop asked for a faster link: `BOILERPLATE_FAST_LINK` set and non-empty in
  * the environment sbt starts in. Tests and every gate otherwise link as a release does.
  */
object FastLink:
  val requested: Boolean = sys.env.get("BOILERPLATE_FAST_LINK").exists(_.nonEmpty)

/** Scala.js tests run on the fully optimised link, as a consumer's production build does. */
object JSLinking extends AutoPlugin:
  override def requires: Plugins = ScalaJSPlugin
  override def trigger: PluginTrigger = allRequirements

  override def projectSettings: Seq[Setting[?]] =
    List(Test / scalaJSStage := (if FastLink.requested then FastOptStage else FullOptStage))

/** Scala Native test binaries link in release-full mode with full LTO, as a consumer's release
  * does.
  */
object NativeLinking extends AutoPlugin:
  override def requires: Plugins = SNXPlugin
  override def trigger: PluginTrigger = allRequirements

  override def projectSettings: Seq[Setting[?]] =
    if FastLink.requested then List(SNX.mode := scala.scalanative.build.Mode.debug, SNX.lto := scala.scalanative.build.LTO.none)
    else List(SNX.mode := scala.scalanative.build.Mode.releaseFull, SNX.lto := scala.scalanative.build.LTO.full)
