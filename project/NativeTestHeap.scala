import sbt.*
import sbt.Keys.*

import snx.sbt.SNXPlugin

/** Caps the garbage-collected heap of every Scala Native test binary. On Windows, Scala Native's
  * Immix collector commits its block, line and bytemap metadata for the whole maximum heap when the
  * process starts (`gc/immix/Heap.c`, 0.5.13), and the default maximum is the machine's memory,
  * which on a hosted runner exceeds the commit limit. The default cap is four times the largest
  * test binary's measured peak resident set (156 MiB); a project whose suite needs more sets
  * `nativeTestHeap` itself. Retire it once Scala Native commits that metadata as the heap grows.
  */
object NativeTestHeap extends AutoPlugin:
  override def requires: Plugins = SNXPlugin
  override def trigger: PluginTrigger = allRequirements

  object autoImport:
    val nativeTestHeap = settingKey[String]("The heap cap of this project's Scala Native test binary.")

  import autoImport.*

  override def projectSettings: Seq[Setting[?]] = List(
    nativeTestHeap := "640m",
    Test / test / envVars := Def.uncached(
      (Test / test / envVars).value.updated("GC_MAXIMUM_HEAP_SIZE", nativeTestHeap.value)
    )
  )
end NativeTestHeap
