package setun.web

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64
import scala.util.Try

/** A link that carries a whole program. The text goes after the `#`, a part of
  * the address that browsers keep to themselves, and is written in letters,
  * digits, `-` and `_` only, so that nothing it is pasted into changes it.
  *
  * Links stay around in blog posts, so what was once written here has to stay
  * readable.
  */
object ShareLink:
  private val Start = "#program="

  /** The end of the address, from the `#` on. */
  def hash(text: String): String =
    Start + Base64.getUrlEncoder.withoutPadding.encodeToString(text.getBytes(UTF_8))

  def isLink(hash: String): Boolean = hash.startsWith(Start)

  /** The program in a link, or nothing if the link is damaged. */
  def read(hash: String): Option[String] =
    if !isLink(hash) then None
    else Try(String(Base64.getUrlDecoder.decode(hash.drop(Start.length)), UTF_8)).toOption
