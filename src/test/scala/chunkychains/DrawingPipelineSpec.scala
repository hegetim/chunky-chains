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

  "Heuristic bucket optimization" should "improve inner edges without losing vertices or short edges" in:
    val buf = SimpleGraph.GraphBuffer.reserve(5)
    buf.addEdge(0, 1)
    buf.addEdge(1, 2)
    buf.addEdge(2, 3)
    val g = buf.mkGraph
    val initial = ClusterGraph(g, IndexedSeq(1, 0, 1, 0, 2))
    val result = DrawingPipeline.optimizeHeuristic(initial, 2)
    result.numberOfVertices shouldBe 5
    result.edges.toSet shouldBe initial.edges.toSet
    result.hasLongEdges shouldBe false
    result.edgeRating.intra should be >= initial.edgeRating.intra
    all((0 until result.numberOfClusters).map(result.verticesInCluster(_).size)) should be <= 2

  it should "keep the minimum bucket count when dense mode is active" in:
    val buf = SimpleGraph.GraphBuffer.reserve(8)
    val edges = Seq(
      0 -> 2,
      0 -> 5,
      1 -> 2,
      1 -> 4,
      2 -> 3,
      2 -> 4,
      3 -> 5,
      3 -> 6,
      3 -> 7,
      4 -> 5,
      4 -> 7,
      5 -> 7,
      6 -> 7
    )
    edges.foreach((u, v) => buf.addEdge(u, v))
    val initial = ClusterGraph(buf.mkGraph, IndexedSeq(0, 0, 0, 1, 1, 1, 2, 2))
    val unconstrained = DrawingPipeline.optimizeHeuristic(initial, 3)
    unconstrained.numberOfClusters should be > 3
    val result = DrawingPipeline.optimizeHeuristic(initial, 3, dense = true)
    result.numberOfClusters shouldBe 3
    result.edgeRating.intra should be >= initial.edgeRating.intra
    result.hasLongEdges shouldBe false
    result.edges.toSet shouldBe initial.edges.toSet

  "Max-inner hint validation" should "distinguish capacity validity from the dense model bound" in:
    val buf = SimpleGraph.GraphBuffer.reserve(8)
    for v <- 0 until 7 do buf.addEdge(v, v + 1)
    val g = ClusterGraph(buf.mkGraph, IndexedSeq(0, 0, 1, 1, 2, 2, 3, 3))
    g.hasLongEdges shouldBe false
    DrawingPipeline.fitsMaxInnerModel(g, 3, dense = false) shouldBe true
    DrawingPipeline.fitsMaxInnerModel(g, 3, dense = true) shouldBe false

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
