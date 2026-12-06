package power

import scala.io.Source

// Files shipped with the program (the folder resources/), read once when first used.
// The dashboard inlines them, so the page stays one self-contained file that works offline.
object Asset:
  def text(name: String): String =
    val in = Option(getClass.getResourceAsStream(s"/$name"))
      .getOrElse(sys.error(s"resource '$name' is missing from resources/"))
    try Source.fromInputStream(in, "UTF-8").mkString.stripTrailing()
    finally in.close()
