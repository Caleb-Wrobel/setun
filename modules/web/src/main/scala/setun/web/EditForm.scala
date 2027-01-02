package setun.web

import com.raquo.laminar.api.L.*
import setun.core.*
import setun.machine.*

/** Changes one value in the machine, which starts a new branch. */
object EditForm:
  /** What can be changed. */
  enum Target(val name: String):
    case T extends Target("T, top of the stack")
    case S extends Target("S, second on the stack")
    case R extends Target("R")
    case Y extends Target("Y")
    case E extends Target("e")
    case Cell extends Target("Memory cell")

  /** The form as typed; page and address only matter for a memory cell. */
  final case class Fields(target: Target, page: String, address: String, value: String)

  /** The edit the fields describe, or what is wrong with them. */
  def read(f: Fields): Either[String, Edit] =
    def word = number("The value", f.value, Word.MaxValue).map(Word.fromLong)
    def tryte = number("The value", f.value, Tryte.MaxValue).map(n => Tryte.fromInt(n.toInt))
    f.target match
      case Target.T => word.map(Edit.SetStack(0, _))
      case Target.S => word.map(Edit.SetStack(1, _))
      case Target.R => word.map(Edit.SetR(_))
      case Target.Y => word.map(Edit.SetY(_))
      case Target.E => tryte.map(Edit.SetE(_))
      case Target.Cell =>
        for
          page <- number("The page", f.page, 13)
          address <- number("The address", f.address, Memory.MaxAddr)
          value <- tryte
        yield Edit.SetMemory(page.toInt, address.toInt, value)

  /** A whole number between −limit and limit, with either kind of minus. */
  private[web] def number(name: String, text: String, limit: Long): Either[String, Long] =
    text.trim.replace('−', '-').toLongOption
      .filter(n => n >= -limit && n <= limit)
      .toRight(s"$name must be a whole number from ${Show.decimal(-limit)} to ${Show.decimal(limit)}.")

  /** Make the change, or say in words why it can't be made. */
  def submit(s: Session, f: Fields): Either[String, Session] =
    read(f).flatMap(edit => s.edit(edit).left.map(refusal(s, _)))

  private[web] def refusal(s: Session, f: Fault): String = f match
    case _ if s.machine.fault.isDefined => "The machine has stopped. Step back first, then change something."
    case Fault.StackUnderflow           => "The stack doesn't hold that word right now."
    case Fault.ReadOnlyPage             => "That page is ROM. Only pages +5 to +13 can be changed."
    case other                          => Show.fault(other)

  def apply(session: Var[Session]): HtmlElement =
    val fields = Var(Fields(Target.T, page = "5", address = "0", value = ""))
    val problem = Var("")
    val isCell = fields.signal.map(_.target == Target.Cell)

    def textField(name: String, get: Fields => String, set: (Fields, String) => Fields) =
      label(
        span(name),
        input(
          typ := "text",
          autoComplete := "off",
          controlled(
            value <-- fields.signal.map(get),
            onInput.mapToValue --> (text => fields.update(set(_, text))),
          ),
        ),
      )

    form(
      cls := "edit",
      h3("Change something here"),
      p(cls := "about", "The run so far is kept, and the change carries on as a branch."),
      div(
        cls := "fields",
        label(
          span("What"),
          select(
            Target.values.toList.map(t => option(value := t.ordinal.toString, t.name)),
            onChange.mapToValue --> (v => fields.update(_.copy(target = Target.fromOrdinal(v.toInt)))),
          ),
        ),
        children <-- isCell.distinct.map: cell =>
          if !cell then Nil
          else
            List(
              textField("Page", _.page, (f, text) => f.copy(page = text)),
              textField("Address", _.address, (f, text) => f.copy(address = text)),
            ).map(_.amend(cls := "short")),
        textField("New value", _.value, (f, text) => f.copy(value = text)),
        button(typ := "submit", "Change and branch"),
      ),
      p(cls := "problem", role := "alert", child.text <-- problem),
      onSubmit.preventDefault --> { _ =>
        submit(session.now(), fields.now()) match
          case Left(message) => problem.set(message)
          case Right(changed) =>
            problem.set("")
            session.set(changed)
      },
    )
