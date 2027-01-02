package setun.web

import org.scalajs.dom
import scala.util.Try

/** The browser's local storage. A browser can refuse to store anything; the
  * page then works without it.
  */
object Storage:
  def read(key: String): Option[String] =
    Try(Option(dom.window.localStorage.getItem(key))).toOption.flatten

  def write(key: String, value: Option[String]): Unit =
    Try:
      value match
        case Some(text) => dom.window.localStorage.setItem(key, text)
        case None       => dom.window.localStorage.removeItem(key)
