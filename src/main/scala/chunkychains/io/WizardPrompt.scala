// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.io

import java.io.{BufferedReader, PrintWriter}
import org.jline.keymap.{BindingReader, KeyMap}
import org.jline.reader.{EndOfFileException, LineReaderBuilder, UserInterruptException}
import org.jline.terminal.Terminal
import org.jline.utils.{AttributedStringBuilder, AttributedStyle, InfoCmp}

/** Prompts use a terminal menu when available, and line input otherwise. */
class WizardPrompt(
    input: BufferedReader,
    output: PrintWriter,
    interactive: Boolean,
    terminal: Option[Terminal] = None
):
  private val richTerminal = terminal.filter: t =>
    t.getType != Terminal.TYPE_DUMB &&
      t.getStringCapability(InfoCmp.Capability.cursor_up) != null &&
      t.getStringCapability(InfoCmp.Capability.clr_eos) != null
  private lazy val lineReader =
    richTerminal.map(t => LineReaderBuilder.builder().terminal(t).build())

  private def readLine(message: String): Either[String, String] =
    lineReader match
      case Some(reader) =>
        try Right(reader.readLine(message))
        catch
          case _: EndOfFileException     => Left("Input ended while waiting for a response")
          case _: UserInterruptException => Left("Input cancelled")
      case None =>
        output.print(message)
        output.flush()
        Option(input.readLine()).toRight("Input ended while waiting for a response")

  def choose(
      label: String,
      options: IndexedSeq[String],
      default: String,
      explicit: Option[String] = None
  ): Either[String, String] =
    require(options.nonEmpty && options.contains(default), "Default must be an available option")
    def validate(value: String) = options.find(_.equalsIgnoreCase(value.trim))
    explicit match
      case Some(value)                   => validate(value).toRight(s"Invalid $label: $value")
      case None if !interactive          => Right(default)
      case None if richTerminal.nonEmpty =>
        chooseWithArrows(richTerminal.get, label, options, default)
      case None =>
        var result: Option[String] = None
        while result.isEmpty do
          readLine(s"$label (${options.mkString("/")}) [$default]: ") match
            case Left(error)  => return Left(error)
            case Right(value) =>
              if value.trim.isEmpty then result = Some(default)
              else
                result = validate(value)
                if result.isEmpty then output.println(s"Choose one of: ${options.mkString(", ")}")
        Right(result.get)
    end match
  end choose

  private enum MenuKey:
    case Up, Down, Select, Cancel

  private def chooseWithArrows(
      t: Terminal,
      label: String,
      options: IndexedSeq[String],
      default: String
  ): Either[String, String] =
    val bindings = new KeyMap[MenuKey]()
    def bind(key: MenuKey, sequence: String): Unit =
      if sequence != null && sequence.nonEmpty then bindings.bind(key, sequence)
    bind(MenuKey.Up, t.getStringCapability(InfoCmp.Capability.key_up))
    bind(MenuKey.Down, t.getStringCapability(InfoCmp.Capability.key_down))
    bind(MenuKey.Up, "\u001b[A")
    bind(MenuKey.Down, "\u001b[B")
    bind(MenuKey.Select, "\r")
    bind(MenuKey.Select, "\n")
    bind(MenuKey.Cancel, "\u0003")
    bind(MenuKey.Cancel, "\u0004")
    val reader = new BindingReader(t.reader())
    val previous = t.enterRawMode()
    val writer = t.writer()
    var selected = options.indexOf(default)
    var drawn = false
    def render(): Unit =
      if drawn then
        for _ <- 0 to options.size do t.puts(InfoCmp.Capability.cursor_up)
        t.puts(InfoCmp.Capability.clr_eos)
      writer.println(s"$label (↑/↓, Enter to select):")
      for (option, index) <- options.zipWithIndex do
        val line = new AttributedStringBuilder()
        if index == selected then line.style(AttributedStyle.DEFAULT.inverse())
        line.append(if index == selected then s"  > $option  " else s"    $option  ")
        writer.println(line.toAnsi(t))
      writer.flush()
      drawn = true
    end render
    try
      render()
      while true do
        reader.readBinding(bindings) match
          case MenuKey.Up =>
            selected = (selected + options.size - 1) % options.size
            render()
          case MenuKey.Down =>
            selected = (selected + 1) % options.size
            render()
          case MenuKey.Select        => return Right(options(selected))
          case MenuKey.Cancel | null => return Left("Input cancelled or ended")
      end while
      Left("Input ended while waiting for a response")
    catch
      case _: EndOfFileException     => Left("Input ended while waiting for a response")
      case _: UserInterruptException => Left("Input cancelled")
    finally t.setAttributes(previous)
    end try
  end chooseWithArrows

  def integer(
      label: String,
      minimum: Int,
      maximum: Int,
      default: Int,
      explicit: Option[Int] = None
  ): Either[String, Int] =
    require(minimum <= default && default <= maximum, "Default must be within the allowed range")
    def valid(value: Int) = minimum <= value && value <= maximum
    explicit match
      case Some(value) =>
        if valid(value) then Right(value)
        else Left(s"$label must be between $minimum and $maximum")
      case None if !interactive => Right(default)
      case None                 =>
        while true do
          readLine(s"$label ($minimum..$maximum) [$default]: ") match
            case Left(error)                        => return Left(error)
            case Right(value) if value.trim.isEmpty => return Right(default)
            case Right(value)                       =>
              value.trim.toIntOption.filter(valid) match
                case Some(n) => return Right(n)
                case None    => output.println(s"Enter an integer between $minimum and $maximum.")
        Left("Input ended while waiting for a response")
    end match
  end integer

  def confirm(
      label: String,
      default: Boolean,
      explicit: Option[Boolean] = None
  ): Either[String, Boolean] =
    explicit match
      case Some(value)          => Right(value)
      case None if !interactive => Right(default)
      case None                 =>
        val suffix = if default then " [Y/n]: " else " [y/N]: "
        while true do
          readLine(label + suffix) match
            case Left(error)  => return Left(error)
            case Right(value) =>
              value.trim.toLowerCase(java.util.Locale.ROOT) match
                case ""          => return Right(default)
                case "y" | "yes" => return Right(true)
                case "n" | "no"  => return Right(false)
                case _           => output.println("Please answer yes or no.")
        Left("Input ended while waiting for a response")
  end confirm
end WizardPrompt

object WizardPrompt:
  /** The caller owns and closes the supplied terminal. Dumb terminals use line input. */
  def fromTerminal(terminal: Terminal, interactive: Boolean): WizardPrompt =
    new WizardPrompt(
      new BufferedReader(terminal.reader()),
      terminal.writer(),
      interactive,
      Some(terminal)
    )
