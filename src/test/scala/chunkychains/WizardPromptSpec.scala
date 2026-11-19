// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import chunkychains.io.WizardPrompt
import java.io.{
  BufferedReader,
  ByteArrayInputStream,
  ByteArrayOutputStream,
  PrintWriter,
  StringReader,
  StringWriter
}
import java.nio.charset.StandardCharsets
import org.jline.terminal.impl.DumbTerminal
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class WizardPromptSpec extends AnyFlatSpec with Matchers:
  private def prompt(text: String, interactive: Boolean) =
    val output = new StringWriter
    (
      new WizardPrompt(
        new BufferedReader(new StringReader(text)),
        new PrintWriter(output),
        interactive
      ),
      output
    )
  end prompt

  "Wizard prompts" should "use defaults without reading in non-interactive mode" in:
    val (p, output) = prompt("", false)
    p.choose("method", IndexedSeq("sat", "heuristic"), "sat") shouldBe Right("sat")
    p.confirm("Continue?", default = true) shouldBe Right(true)
    output.toString shouldBe ""

  it should "skip prompts for explicit choices" in:
    val (p, output) = prompt("", true)
    p.choose("method", IndexedSeq("sat", "heuristic"), "sat", Some("HEURISTIC")) shouldBe Right(
      "heuristic"
    )
    p.confirm("Continue?", default = true, Some(false)) shouldBe Right(false)
    output.toString shouldBe ""

  it should "accept Enter for defaults and retry invalid input" in:
    val (p, _) = prompt("wrong\nheuristic\nmaybe\nyes\n\n", true)
    p.choose("method", IndexedSeq("sat", "heuristic"), "sat") shouldBe Right("heuristic")
    p.confirm("Continue?", default = false) shouldBe Right(true)
    p.confirm("Continue?", default = false) shouldBe Right(false)

  it should "validate integer prompts and explicit capacities" in:
    val (p, _) = prompt("0\ninvalid\n3\n", true)
    p.integer("Capacity", 1, 4, 2) shouldBe Right(3)
    p.integer("Capacity", 1, 4, 2, Some(5)).isLeft shouldBe true
    val (automatic, _) = prompt("", false)
    automatic.integer("Capacity", 1, 4, 2) shouldBe Right(2)

  it should "report invalid flags and end-of-input" in:
    val (p, _) = prompt("", true)
    p.choose("method", IndexedSeq("sat", "heuristic"), "sat", Some("other")).isLeft shouldBe true
    p.confirm("Continue?", default = false).isLeft shouldBe true

  it should "navigate a highlighted terminal menu with arrow keys" in:
    val input = new ByteArrayInputStream("\u001b[B\r".getBytes(StandardCharsets.UTF_8))
    val output = new ByteArrayOutputStream()
    val terminal = new DumbTerminal("test", "xterm", input, output, StandardCharsets.UTF_8)
    try
      val p = WizardPrompt.fromTerminal(terminal, interactive = true)
      p.choose("method", IndexedSeq("sat", "heuristic"), "sat") shouldBe Right("heuristic")
      terminal.flush()
      val rendered = output.toString(StandardCharsets.UTF_8)
      rendered should include("> sat")
      rendered should include("> heuristic")
    finally terminal.close()

  it should "wrap from the first option to the last on Up" in:
    val input = new ByteArrayInputStream("\u001b[A\r".getBytes(StandardCharsets.UTF_8))
    val output = new ByteArrayOutputStream()
    val terminal = new DumbTerminal("test", "xterm", input, output, StandardCharsets.UTF_8)
    try
      val p = WizardPrompt.fromTerminal(terminal, interactive = true)
      p.choose("method", IndexedSeq("sat", "heuristic"), "sat") shouldBe Right("heuristic")
    finally terminal.close()

  it should "use line input for a dumb terminal" in:
    val input = new ByteArrayInputStream("heuristic\n".getBytes(StandardCharsets.UTF_8))
    val output = new ByteArrayOutputStream()
    val terminal = new DumbTerminal("test", "dumb", input, output, StandardCharsets.UTF_8)
    try
      val p = WizardPrompt.fromTerminal(terminal, interactive = true)
      p.choose("method", IndexedSeq("sat", "heuristic"), "sat") shouldBe Right("heuristic")
    finally terminal.close()

  it should "cancel a terminal menu on Ctrl-C" in:
    val input = new ByteArrayInputStream(Array[Byte](3))
    val output = new ByteArrayOutputStream()
    val terminal = new DumbTerminal("test", "xterm", input, output, StandardCharsets.UTF_8)
    try
      val p = WizardPrompt.fromTerminal(terminal, interactive = true)
      p.choose("method", IndexedSeq("sat", "heuristic"), "sat").isLeft shouldBe true
    finally terminal.close()
end WizardPromptSpec
