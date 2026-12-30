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

  "The drawing CLI" should "offer drawing styles, geometry and label modes" in:
    val dir = os.temp.dir(prefix = "chunky-drawing-options-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(
        graph,
        "graph { bucketCap=1; 0 [bucket=0, label=\"NamedVertex\", node_color=\"#abcdef\"]; 1 [bucket=1]; 2 [bucket=2]; 0 -- 2; }"
      )
      val base = Seq(
        "--non-interactive",
        "--arrangement",
        "reuse",
        "--optimization",
        "none",
        "--no-confluent",
        "--crossings",
        "greedy",
        "--overwrite",
        "-o",
        output.toString,
        graph.toString
      )
      val (code, out, err) = run(base)
      withClue(err)(code shouldBe 0)
      out should include("missing vertex labels")
      os.read(output) should include("NamedVertex")
      os.read(output) should include("#abcdef")
      val (ids, idsOut, idsErr) =
        run(Seq("--labels", "id-fallback", "--style", "default", "--safe-geometry") ++ base)
      withClue(idsErr)(ids shouldBe 0)
      idsOut should not include "missing vertex labels"
      os.read(output) should not include "#abcdef"
      os.read(output) should include("NamedVertex")
      val (none, noneOut, noneErr) = run(Seq("--labels", "none") ++ base)
      withClue(noneErr)(none shouldBe 0)
      noneOut should include("missing vertex labels")
      os.read(output) should not include "NamedVertex"
      os.read(output) should not include "class=\"vertex-label"
      run(Seq("--style", "bad") ++ base)._1 shouldBe 2
      run(Seq("--labels", "bad") ++ base)._1 shouldBe 2
    finally os.remove.all(dir)
    end try

  it should "skip drawing prompts when all drawing options are explicit" in:
    val dir = os.temp.dir(prefix = "chunky-drawing-prompts-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { bucketCap=1; 0 [bucket=0]; 1 [bucket=1]; 0 -- 1; }")
      val args = Seq(
        "--arrangement",
        "reuse",
        "--optimization",
        "none",
        "--no-confluent",
        "--crossings",
        "greedy",
        "--safe-geometry",
        "--style",
        "default",
        "--labels",
        "none",
        "-o",
        output.toString,
        graph.toString
      )
      val (code, out, err) = run(args, interactive = true)
      withClue(err)(code shouldBe 0)
      out should not include "Use safe geometry?"
      out should not include "Drawing style"
      out should not include "Vertex labels"
    finally os.remove.all(dir)
    end try

  it should "draw a graph and create its output directory" in:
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
      out should include("Confluent tracks:")
      out should include("SAT crossing minimization")
      val html = os.read(output)
      html should include("<svg")
      html should include("<!doctype html>")
      val paths = """\sd="([^"]*)"""".r.findAllMatchIn(html).map(_.group(1)).toSeq
      paths should not be empty
      all(paths.map(_.contains("}"))) shouldBe false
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
          "--optimization",
          "none",
          "--no-confluent",
          "--crossings",
          "greedy",
          "-o",
          output.toString,
          graph.toString
        )
      run(args, "\n", interactive = true)._1 shouldBe 1
      os.read(output) shouldBe "keep"
      val (success, _, err) = run(args, "yes\n\n\n\n", interactive = true)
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
      val (code, _, err) = run(
        Seq(
          "--non-interactive",
          "--optimization",
          "none",
          "--no-confluent",
          "--crossings",
          "greedy",
          "-o",
          output.toString,
          graph.toString
        )
      )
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
        Seq(
          "--arrangement",
          "reuse",
          "--optimization",
          "none",
          "--no-confluent",
          "--crossings",
          "greedy",
          "-o",
          output.toString,
          graph.toString
        ),
        "1\n\n\n\n",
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
          "--optimization",
          "none",
          "--no-confluent",
          "--crossings",
          "greedy",
          "-o",
          output.toString,
          graph.toString
        )
        val (code, out, err) = run(args, "\n\n\n\n", interactive = true)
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

  it should "default to heuristic bucket optimization" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(
        graph,
        "graph { bucketCap=2; 0 [bucket=1]; 1 [bucket=0]; 2 [bucket=1]; 3 [bucket=0]; 0 -- 1; 1 -- 2; 2 -- 3; }"
      )
      val (code, out, err) = run(Seq("--non-interactive", "-o", output.toString, graph.toString))
      withClue(err)(code shouldBe 0)
      out should include("Heuristic bucket optimization")
      os.read(output) should include("<svg")
    finally os.remove.all(dir)
    end try

  it should "run exact max-inner and retain long-edge annotations and isolates" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(
        graph,
        "graph { bucketCap=2; 0 [bucket=0]; 1 [bucket=0]; 2 [bucket=1]; 3 [bucket=1]; 4 [bucket=2]; 5 [bucket=2]; 0 -- 1; 2 -- 3; 0 -- 5; }"
      )
      val (code, out, err) = run(
        Seq(
          "--non-interactive",
          "--arrangement",
          "reuse",
          "--optimization",
          "sat",
          "--max-inner-time-limit",
          "5",
          "-o",
          output.toString,
          graph.toString
        )
      )
      withClue(err)(code shouldBe 0)
      out should include("Max-inner: optimal within bucket limit")
      val html = os.read(output)
      for v <- 0 until 6 do html should include(s"id=\"v$v\"")
      html should include("long-edge")
    finally os.remove.all(dir)
    end try

  it should "carry dense SAT bucket integrity into exact max-inner without another prompt" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { 0 -- 1; 2 -- 3; 4 -- 5; 6 -- 7; }")
      val args = Seq(
        "--bucketwidth",
        "skip",
        "--arrangement",
        "sat",
        "--capacity",
        "3",
        "--optimization",
        "sat",
        "--no-confluent",
        "--crossings",
        "greedy",
        "-o",
        output.toString,
        graph.toString
      )
      val (code, out, err) = run(args, "yes\n\n\n\n", interactive = true)
      withClue(err)(code shouldBe 0)
      out should include("Use dense bucket assignment?")
      out should include("Max-inner: optimal within dense bucket limit")
      out should not include "Use dense max-inner bucket assignment?"
      os.read(output) should include("<svg")
    finally os.remove.all(dir)
    end try

  it should "carry non-dense SAT bucket integrity into non-dense max-inner" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { 0 -- 1; 2 -- 3; 4 -- 5; 6 -- 7; }")
      val (code, out, err) = run(
        Seq(
          "--non-interactive",
          "--bucketwidth",
          "skip",
          "--arrangement",
          "sat",
          "--capacity",
          "3",
          "--no-dense",
          "--optimization",
          "sat",
          "-o",
          output.toString,
          graph.toString
        )
      )
      withClue(err)(code shouldBe 0)
      out should include("Max-inner: optimal within bucket limit")
      out should not include "Max-inner: optimal within dense bucket limit"
    finally os.remove.all(dir)
    end try

  it should "use non-dense max-inner for a reused arrangement" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(
        graph,
        "graph { bucketCap=3; 0 [bucket=0]; 1 [bucket=0]; 2 [bucket=1]; 3 [bucket=1]; 4 [bucket=2]; 5 [bucket=2]; 6 [bucket=3]; 7 [bucket=3]; 0 -- 1; 1 -- 2; 2 -- 3; 3 -- 4; 4 -- 5; 5 -- 6; 6 -- 7; }"
      )
      val (code, out, err) = run(
        Seq(
          "--non-interactive",
          "--arrangement",
          "reuse",
          "--optimization",
          "sat",
          "-o",
          output.toString,
          graph.toString
        )
      )
      withClue(err)(code shouldBe 0)
      out should include("Max-inner: optimal within bucket limit")
    finally os.remove.all(dir)
    end try

  it should "refuse hints exceeding the non-dense model bound and offer a heuristic" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(
        graph,
        "graph { bucketCap=3; 0 [bucket=0]; 1 [bucket=0]; 2 [bucket=1]; 3 [bucket=1]; 4 [bucket=2]; 5 [bucket=2]; 6 [bucket=3]; 7 [bucket=4]; 0 -- 1; 1 -- 2; 2 -- 3; 3 -- 4; 4 -- 5; 5 -- 6; 6 -- 7; }"
      )
      val args = Seq(
        "--arrangement",
        "reuse",
        "--optimization",
        "sat",
        "--no-confluent",
        "--crossings",
        "greedy",
        "-o",
        output.toString,
        graph.toString
      )
      val (code, _, err) = run("--non-interactive" +: args)
      code shouldBe 1
      err should include("exceeds the model's bucket bound")
      os.exists(output) shouldBe false
      val (interactiveCode, out, interactiveErr) =
        run(args, "heuristic\n\n\n\n", interactive = true)
      withClue(interactiveErr)(interactiveCode shouldBe 0)
      out should include("Heuristic bucket optimization")
      os.read(output) should include("<svg")
    finally os.remove.all(dir)
    end try

  it should "reject obsolete dense options and bad limits" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      os.write(graph, "graph { 0 -- 1; }")
      run(Seq("--max-inner-dense", graph.toString))._1 shouldBe 2
      run(Seq("--max-inner-time-limit", "0", graph.toString))._1 shouldBe 2
    finally os.remove.all(dir)
    end try

  it should "default interactively to confluent edges and balanced SAT crossings" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { bucketCap=1; 0 [bucket=0]; 1 [bucket=1]; 0 -- 1; }")
      val (code, out, err) = run(
        Seq(
          "--arrangement",
          "reuse",
          "--optimization",
          "none",
          "-o",
          output.toString,
          graph.toString
        ),
        "\n\n\n\n\n\n",
        interactive = true
      )
      withClue(err)(code shouldBe 0)
      out should include("Use confluent edges?")
      out should include("Crossing minimization")
      out should include("portfolio")
      out should include("track-greedy")
      out should include("Balance vertices between bucket sides?")
      out should include("Confluent tracks:")
      out should include("SAT crossing minimization")
      os.read(output) should include("<svg")
    finally os.remove.all(dir)
    end try

  it should "warn when confluent edges may hide input edge colors" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { 0 -- 1 [edge_color=\"#ff0000\"]; }")
      val (code, out, err) = run(Seq("--non-interactive", "-o", output.toString, graph.toString))
      withClue(err)(code shouldBe 0)
      out should include("may not preserve individual edge colors")
    finally os.remove.all(dir)

  it should "offer individual edges and greedy or unbalanced SAT crossings" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      os.write(graph, "graph { 0 -- 1; 1 -- 2; 2 -- 3; }")
      for method <- Seq("greedy", "sat") do
        val output = dir / s"$method.html"
        val (code, out, err) = run(
          Seq(
            "--non-interactive",
            "--bucketwidth",
            "skip",
            "--arrangement",
            "adaptive",
            "--capacity",
            "1",
            "--optimization",
            "none",
            "--no-confluent",
            "--crossings",
            method,
            "--no-balance",
            "--crossing-time-limit",
            "5",
            "-o",
            output.toString,
            graph.toString
          )
        )
        withClue(err)(code shouldBe 0)
        if method == "sat" then out should include("SAT crossing minimization")
        else out should not include "SAT crossing minimization"
        os.read(output) should include("<svg")
      end for
    finally os.remove.all(dir)
    end try

  it should "offer and run the track-aware crossing heuristics with confluent edges" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      os.write(graph, "graph { 0 -- 1; 1 -- 2; 2 -- 3; }")
      for method <- Seq("portfolio", "ordering", "track-greedy") do
        val output = dir / s"$method.html"
        val (code, out, err) = run(
          Seq(
            "--non-interactive",
            "--bucketwidth",
            "skip",
            "--arrangement",
            "adaptive",
            "--capacity",
            "1",
            "--optimization",
            "none",
            "--confluent",
            "--crossings",
            method,
            "-o",
            output.toString,
            graph.toString
          )
        )
        withClue(s"$method: $err")(code shouldBe 0)
        out should include(s"($method")
        os.read(output) should include("<svg")
      end for
    finally os.remove.all(dir)
    end try

  it should "reject balance for the track-aware heuristics" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { 0 -- 1; }")
      val (code, _, err) = run(
        Seq(
          "--non-interactive",
          "--confluent",
          "--crossings",
          "portfolio",
          "--balance",
          "-o",
          output.toString,
          graph.toString
        )
      )
      code shouldBe 1
      err should include("requires SAT")
      os.exists(output) shouldBe false
    finally os.remove.all(dir)
    end try

  it should "reject track-aware crossing heuristics with individual edges before writing output" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { 0 -- 1; }")
      for method <- Seq("portfolio", "ordering", "track-greedy") do
        val (code, _, err) = run(
          Seq(
            "--non-interactive",
            "--no-confluent",
            "--crossings",
            method,
            "-o",
            output.toString,
            graph.toString
          )
        )
        withClue(method)(code shouldBe 1)
        err should include("requires confluent edges")
        os.exists(output) shouldBe false
      end for
    finally os.remove.all(dir)
    end try

  it should "reject greedy crossings with confluent edges before writing output" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { 0 -- 1; }")
      val (code, _, err) = run(
        Seq(
          "--non-interactive",
          "--confluent",
          "--crossings",
          "greedy",
          "-o",
          output.toString,
          graph.toString
        )
      )
      code shouldBe 1
      err should include("does not support confluent")
      os.exists(output) shouldBe false
    finally os.remove.all(dir)
    end try

  it should "reject explicit balancing for greedy crossings" in:
    val dir = os.temp.dir(prefix = "chunky-cli-")
    try
      val graph = dir / "graph.gv"
      val output = dir / "graph.html"
      os.write(graph, "graph { 0 -- 1; }")
      val (code, _, err) = run(
        Seq(
          "--non-interactive",
          "--no-confluent",
          "--crossings",
          "greedy",
          "--balance",
          "-o",
          output.toString,
          graph.toString
        )
      )
      code shouldBe 1
      err should include("--balance requires SAT")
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
    run(Seq("--crossings", "unknown", "graph.gv"))._1 shouldBe 2
    run(Seq("--track-time-limit", "0", "graph.gv"))._1 shouldBe 2
    run(Seq("--crossing-time-limit", "0", "graph.gv"))._1 shouldBe 2
    val (code, out, _) = run(Seq("--help"))
    code shouldBe 0
    out should include("Usage: chunky")
end ChunkyInputSpec
