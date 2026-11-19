// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import chunkychains.io.{Chunky, DrawingPipeline, GraphIO, WizardPrompt}
import chunkychains.core.ClusterGraph
import java.io.{BufferedReader, PrintWriter, StringReader, StringWriter}
import java.nio.file.Files
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ChunkyInputSpec extends AnyFlatSpec with Matchers:
  private def run(args: Seq[String], answers: String = "", interactive: Boolean = false) =
    val stdout = new StringWriter
    val stderr = new StringWriter
    val out = new PrintWriter(stdout, true)
    val err = new PrintWriter(stderr, true)
    val prompt = new WizardPrompt(new BufferedReader(new StringReader(answers)), out, interactive)
    val code = Chunky.run(args, prompt, out, err)
    (code, stdout.toString, stderr.toString)

  "The drawing CLI" should "draw a graph and create its output directory" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "new" / "graph.html"
      os.write(graph, "graph { 0 [label=\"a\"]; 1 [label=\"b\"]; 0 -- 1; }")
      val (code, out, err) = run(Seq("--non-interactive", "-o", output.toString, graph.toString))
      withClue(err)(code shouldBe 0)
      out should include("Vertices: 2; edges: 1")
      out should include("Degree: min 1; max 1")
      out should include(s"Wrote: $output")
      os.read(output) should include("<svg")
      os.read(output) should include("<!doctype html>")
    finally os.remove.all(dir)
    end try

  it should "continue after invalid graphs and report partial batch failure" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      os.write(dir / "a.gv", "graph { 0 -- 1; }")
      os.write(dir / "b.gv", "graph { a -- b; }")
      val (code, out, _) = run(Seq("--non-interactive", dir.toString))
      code shouldBe 1
      out should include("a.gv")
      out should include("b.gv")
      out should include("1 written; 1 failed or skipped")
      os.read(dir / "a.html") should include("<svg")
      os.exists(dir / "b.html") shouldBe false
    finally os.remove.all(dir)
    end try

  it should "require permission for existing output in non-interactive mode" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { 0 -- 1; }")
      os.write(output, "keep")
      val args = Seq("--non-interactive", "-o", output.toString, graph.toString)
      val (code, _, error) = run(args)
      code shouldBe 1
      error should include("--overwrite")
      os.read(output) shouldBe "keep"
      val (success, _, err) = run("--overwrite" +: args)
      withClue(err)(success shouldBe 0)
      os.read(output) should include("<svg")
    finally os.remove.all(dir)
    end try

  it should "ask before overwriting interactively" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { 0 -- 1; }")
      os.write(output, "keep")
      val args =
        Seq(
          "--bucketwidth",
          "skip",
          "--arrangement",
          "adaptive",
          "--capacity",
          "1",
          "-o",
          output.toString,
          graph.toString
        )
      run(args, "\n", interactive = true)._1 shouldBe 1
      os.read(output) shouldBe "keep"
      val (success, _, err) = run(args, "yes\n", interactive = true)
      withClue(err)(success shouldBe 0)
      os.read(output) should include("<svg")
    finally os.remove.all(dir)
    end try

  it should "reuse an existing assignment without refinement" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(
        graph,
        "graph { bucketCap=2; 0 [bucket=1]; 1 [bucket=0]; 2 [bucket=1]; 3 [bucket=0]; 0 -- 1; 1 -- 2; 2 -- 3; }"
      )
      val in = GraphIO.readGv(graph)
      val original = ClusterGraph.fromBuckets(in.simpleGraph, in.vertexAttributes.map(_.bucket))
      val expected = DrawingPipeline.html(in, original, "graph")
      val (code, _, err) = run(Seq("--non-interactive", "-o", output.toString, graph.toString))
      withClue(err)(code shouldBe 0)
      os.read(output) shouldBe expected
    finally os.remove.all(dir)
    end try

  it should "draw disconnected graphs with isolates and long edges" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(
        graph,
        "graph { bucketCap=1; 0 [bucket=0]; 1 [bucket=1]; 2 [bucket=2]; 3 [bucket=3]; 4 [bucket=4]; 0 -- 4; }"
      )
      val (code, _, err) = run(Seq("--non-interactive", "-o", output.toString, graph.toString))
      withClue(err)(code shouldBe 0)
      val html = os.read(output)
      for v <- 0 until 5 do html should include(s"id=\"v$v\"")
      html should include("long-edge")
    finally os.remove.all(dir)
    end try

  it should "draw an edgeless disconnected graph with adaptive buckets" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { 0; 1; 2; 3; }")
      val (code, _, err) = run(Seq("--non-interactive", "-o", output.toString, graph.toString))
      withClue(err)(code shouldBe 0)
      for v <- 0 until 4 do os.read(output) should include(s"id=\"v$v\"")
    finally os.remove.all(dir)

  it should "ask for missing capacity when reusing assignments" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { 0 [bucket=0]; 1 [bucket=1]; 0 -- 1; }")
      val (code, out, err) = run(
        Seq("--arrangement", "reuse", "-o", output.toString, graph.toString),
        "1\n",
        interactive = true
      )
      withClue(err)(code shouldBe 0)
      out should include("Bucket capacity")
      os.read(output) should include("<svg")
    finally os.remove.all(dir)
    end try

  it should "normalize consecutive bucket IDs that do not start at zero" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { bucketCap=1; 0 [bucket=7]; 1 [bucket=8]; 0 -- 1; }")
      val (code, _, err) = run(
        Seq("--non-interactive", "--arrangement", "reuse", "-o", output.toString, graph.toString)
      )
      withClue(err)(code shouldBe 0)
      os.read(output) should include("<svg")
    finally os.remove.all(dir)
    end try

  it should "reject a request to reuse incomplete or gapped assignments" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { bucketCap=1; 0 [bucket=0]; 1 [bucket=2]; 0 -- 1; }")
      val (code, _, err) = run(
        Seq("--non-interactive", "--arrangement", "reuse", "-o", output.toString, graph.toString)
      )
      code shouldBe 1
      err should include("noncontiguous")
      os.exists(output) shouldBe false
    finally os.remove.all(dir)
    end try

  it should "skip single-bucket drawings without overwriting existing output" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { bucketCap=2; 0 [bucket=0]; 1 [bucket=0]; 0 -- 1; }")
      os.write(output, "keep")
      val (code, _, err) =
        run(Seq("--non-interactive", "--overwrite", "-o", output.toString, graph.toString))
      code shouldBe 1
      err should include("Single-bucket")
      os.read(output) shouldBe "keep"
    finally os.remove.all(dir)
    end try

  it should "reject an output that is a symbolic link to its input" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { 0 -- 1; }")
      Files.createSymbolicLink(output.toNIO, graph.toNIO)
      val (code, _, error) =
        run(Seq("--non-interactive", "--overwrite", "-o", output.toString, graph.toString))
      code shouldBe 1
      error should include("same file")
      os.read(graph) shouldBe "graph { 0 -- 1; }"
    finally os.remove.all(dir)
    end try

  it should "offer SAT and heuristic bucketwidth searches and ordered arrangements" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      os.write(graph, "graph { 0 -- 1; 1 -- 2; 2 -- 3; }")
      for method <- Seq("sat", "heuristic") do
        val output = dir / s"$method.html"
        val (code, out, err) = run(
          Seq(
            "--non-interactive",
            "--bucketwidth",
            method,
            "--arrangement",
            "ordered",
            "--capacity",
            "1",
            "--time-limit",
            "2",
            "--bucketwidth-time-limit",
            "2",
            "-o",
            output.toString,
            graph.toString
          )
        )
        withClue(err)(code shouldBe 0)
        out.toLowerCase should include("bucketwidth")
        os.read(output) should include("<svg")
      end for
    finally os.remove.all(dir)
    end try

  it should "default capacity to the computed bucketwidth or heuristic bound" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      os.write(graph, "graph { 0 -- 1; 1 -- 2; 2 -- 3; 3 -- 4; 4 -- 5; }")
      for method <- Seq("sat", "heuristic") do
        val output = dir / s"$method.html"
        val args = Seq(
          "--bucketwidth",
          method,
          "--arrangement",
          "adaptive",
          "-o",
          output.toString,
          graph.toString
        )
        val (code, out, err) = run(args, "\n", interactive = true)
        withClue(err)(code shouldBe 0)
        out should include("Bucket capacity (1..3) [1]:")
        out should include("Bucket capacity: 1")
        val nonInteractive = dir / s"$method-auto.html"
        val (autoCode, autoOut, autoErr) = run(
          Seq(
            "--non-interactive",
            "--bucketwidth",
            method,
            "--arrangement",
            "adaptive",
            "-o",
            nonInteractive.toString,
            graph.toString
          )
        )
        withClue(autoErr)(autoCode shouldBe 0)
        autoOut should include("Bucket capacity: 1")
      end for
    finally os.remove.all(dir)
    end try

  it should "allow overriding the bucketwidth default and retain the degree default when skipped" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      os.write(graph, "graph { 0 -- 1; 1 -- 2; 2 -- 3; 3 -- 4; 4 -- 5; }")
      val (overrideCode, overrideOut, overrideErr) = run(
        Seq(
          "--non-interactive",
          "--bucketwidth",
          "sat",
          "--arrangement",
          "adaptive",
          "--capacity",
          "2",
          "-o",
          (dir / "override.html").toString,
          graph.toString
        )
      )
      withClue(overrideErr)(overrideCode shouldBe 0)
      overrideOut should include("Bucket capacity: 2")
      val (skipCode, skipOut, skipErr) = run(
        Seq(
          "--non-interactive",
          "--bucketwidth",
          "skip",
          "--arrangement",
          "adaptive",
          "-o",
          (dir / "skip.html").toString,
          graph.toString
        )
      )
      withClue(skipErr)(skipCode shouldBe 0)
      skipOut should include("Bucket capacity: 3")
    finally os.remove.all(dir)
    end try

  it should "distinguish a proven width from a heuristic bound when capacity is smaller" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      os.write(graph, "graph { 0 -- 1; 1 -- 2; 0 -- 2; 3; }")
      for method <- Seq("sat", "heuristic") do
        val output = dir / s"$method.html"
        val (code, out, err) = run(
          Seq(
            "--non-interactive",
            "--bucketwidth",
            method,
            "--arrangement",
            "ordered",
            "--capacity",
            "1",
            "-o",
            output.toString,
            graph.toString
          )
        )
        withClue(err)(code shouldBe 0)
        if method == "sat" then out should include("long edges are unavoidable")
        else out should include("not guaranteed")
      end for
    finally os.remove.all(dir)
    end try

  it should "draw disconnected graphs with dense SAT bucket integrity" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { 0 -- 2; 1 -- 3; 4; 5; }")
      val (code, out, err) = run(
        Seq(
          "--non-interactive",
          "--bucketwidth",
          "skip",
          "--arrangement",
          "sat",
          "--capacity",
          "2",
          "--dense",
          "--integrity-time-limit",
          "5",
          "-o",
          output.toString,
          graph.toString
        )
      )
      withClue(err)(code shouldBe 0)
      out should include("Bucket integrity: optimal")
      val html = os.read(output)
      for v <- 0 until 6 do html should include(s"id=\"v$v\"")
    finally os.remove.all(dir)
    end try

  it should "not enable dense mode for a non-SAT arrangement" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { 0 -- 1; }")
      val (code, _, err) = run(
        Seq(
          "--non-interactive",
          "--bucketwidth",
          "skip",
          "--arrangement",
          "adaptive",
          "--dense",
          "-o",
          output.toString,
          graph.toString
        )
      )
      code shouldBe 1
      err should include("--dense requires SAT")
      os.exists(output) shouldBe false
    finally os.remove.all(dir)
    end try

  it should "report argument errors and provide help" in:
    run(Seq.empty)._1 shouldBe 2
    run(Seq("--unknown"))._1 shouldBe 2
    run(Seq("--output"))._1 shouldBe 2
    run(Seq("--capacity", "0", "graph.gv"))._1 shouldBe 2
    run(Seq("--time-limit", "0", "graph.gv"))._1 shouldBe 2
    run(Seq("--bucketwidth", "unknown", "graph.gv"))._1 shouldBe 2
    val (code, out, _) = run(Seq("--help"))
    code shouldBe 0
    out should include("Usage: chunky")
end ChunkyInputSpec
