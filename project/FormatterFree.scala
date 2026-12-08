import sbt.*
import sbt.Keys.*

import snx.sbt.SNXImports.SNX

/** The check that a program using `EnumSet` links no `java.util.Formatter` on Scala Native, as the
  * library `Set` does: it links `boilerplate-formatter-free`'s executable as a release links it and
  * reads its symbols with `nm`.
  */
object FormatterFree:
  val checkFormatterFree =
    taskKey[Unit]("Refuse a java.util.Formatter symbol in the linked binary of the program that uses EnumSet.")

  // Uncached, as the other checks are: a cached success would outlive the binary it read.
  def settings: Seq[Def.Setting[?]] = List(
    checkFormatterFree := Def.uncached {
      val binary = (Compile / SNX.link).value
      val found =
        scala.sys.process.Process(List("nm", "--", binary.getAbsolutePath)).!!.linesIterator.count(_.contains("java.util.Formatter"))
      if found > 0 then sys.error(s"${binary.getName} links $found java.util.Formatter symbols")
      streams.value.log.info(s"${binary.getName} links no java.util.Formatter symbol")
    }
  )
end FormatterFree
