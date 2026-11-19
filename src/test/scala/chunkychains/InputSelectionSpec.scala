// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import chunkychains.io.InputSelection
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class InputSelectionSpec extends AnyFlatSpec with Matchers:
  "Input selection" should "plan a single graph in the working directory by default" in:
    val dir = os.temp.dir(prefix = "chunky-input-")
    try
      val path = dir / "graph.gv"
      os.write(path, "graph { 0; }")
      val plan = InputSelection.plan(path).toOption.get
      plan.isDirectory shouldBe false
      plan.items shouldBe Vector(InputSelection.Item(path, os.pwd / "graph.html"))
      InputSelection
        .plan(path, Some(dir / "out.html"))
        .toOption
        .get
        .items
        .head
        .output shouldBe (dir / "out.html")
    finally os.remove.all(dir)
    end try

  it should "plan only immediate gv files in sorted order without creating the output directory" in:
    val dir = os.temp.dir(prefix = "chunky-input-")
    try
      os.write(dir / "z.gv", "graph { 0; }")
      os.write(dir / "a.gv", "graph { 0; }")
      os.write(dir / "ignore.txt", "x")
      os.makeDir(dir / "nested")
      os.write(dir / "nested" / "inner.gv", "graph { 0; }")
      val dest = dir / "not-created"
      val plan = InputSelection.plan(dir, Some(dest)).toOption.get
      plan.isDirectory shouldBe true
      plan.items.map(_.input.last) shouldBe Vector("a.gv", "z.gv")
      plan.items.map(_.output) shouldBe Vector(dest / "a.html", dest / "z.html")
      os.exists(dest) shouldBe false
      InputSelection.plan(dir).toOption.get.items.head.output shouldBe (dir / "a.html")
    finally os.remove.all(dir)
    end try

  it should "reject missing inputs, empty directories and invalid output types" in:
    val dir = os.temp.dir(prefix = "chunky-input-")
    try
      InputSelection.plan(dir / "missing.gv").isLeft shouldBe true
      InputSelection.plan(dir).isLeft shouldBe true
      os.write(dir / "file.txt", "x")
      InputSelection.plan(dir / "file.txt").isLeft shouldBe true
      os.write(dir / "graph.gv", "graph { 0; }")
      InputSelection.plan(dir, Some(dir / "file.txt")).isLeft shouldBe true
      InputSelection.plan(dir / "graph.gv", Some(dir)).isLeft shouldBe true
      InputSelection.plan(dir / "graph.gv", Some(dir / "graph.gv")).isLeft shouldBe true
    finally os.remove.all(dir)
    end try
end InputSelectionSpec
