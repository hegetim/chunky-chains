// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import chunkychains.core.{ClusterGraph, SimpleGraph}
import chunkychains.io.{DrawingPipeline, GraphIO}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DrawingPipelineSpec extends AnyFlatSpec with Matchers:
  "Default capacity" should "use the degree-based recommendation within the supported range" in:
    val buf = SimpleGraph.GraphBuffer.reserve(6)
    for v <- 1 until 6 do buf.addEdge(0, v)
    DrawingPipeline.defaultCapacity(buf.mkGraph) shouldBe 3
    DrawingPipeline.defaultCapacity(SimpleGraph.GraphBuffer.reserve(4).mkGraph) shouldBe 1
    val path = SimpleGraph.GraphBuffer.reserve(8)
    for v <- 0 until 7 do path.addEdge(v, v + 1)
    DrawingPipeline.defaultCapacity(path.mkGraph) shouldBe 3

  "Attribute-based drawing" should "use input colors while retaining defaults for missing colors" in:
    val dir = os.temp.dir(prefix = "chunky-style-")
    try
      val path = dir / "graph.gv"
      os.write(
        path,
        "graph { 0 [node_color=\"#ff0000\"]; 1; 2; 0 -- 1 [edge_color=\"#00ff00\"]; 1 -- 2; }"
      )
      val in = GraphIO.readGv(path)
      val cg = ClusterGraph(in.simpleGraph, IndexedSeq(0, 1, 2))
      val html = DrawingPipeline.html(in, cg, "graph")
      html should include("#ff0000")
      html should include("#00ff00")
      html should include("#1f78b4")
      html should include("#000000")
    finally os.remove.all(dir)
    end try
end DrawingPipelineSpec
