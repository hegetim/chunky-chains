// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import chunkychains.core.{ClusterGraph, SimpleGraph}
import chunkychains.optimize.{Bucketwidth, GurobiSolution, OptimizationResult, ORTools}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scala.concurrent.duration.*

class BucketwidthDisconnectedSpec extends AnyFlatSpec with Matchers:
  private val settings =
    ORTools.defaults.copy(numThreads = 1, timeLimit = 10.seconds, verbose = false)

  private def graph(n: Int, edges: (Int, Int)*): SimpleGraph =
    val buf = SimpleGraph.GraphBuffer.reserve(n)
    edges.foreach((u, v) => buf.addEdge(u, v))
    buf.mkGraph

  // Exhaustive oracle for the small graphs below; empty buckets are allowed.
  private def optimalWidth(g: SimpleGraph): Int =
    val n = g.numberOfVertices
    def feasible(c: Int): Boolean =
      val buckets = Array.fill(n)(0)
      val sizes = Array.fill(n)(0)
      def assign(v: Int): Boolean =
        if v == n then true
        else
          (0 until n).exists: b =>
            if sizes(b) == c || g(v).neighbors.exists(u => u < v && (buckets(u) - b).abs > 1) then
              false
            else
              buckets(v) = b
              sizes(b) += 1
              val ok = assign(v + 1)
              sizes(b) -= 1
              ok
      assign(0)
    end feasible
    (1 to n).find(feasible).get
  end optimalWidth

  private def verify(g: SimpleGraph, result: (ClusterGraph, Int), optimum: Int): Unit =
    val (cg, capacity) = result
    capacity shouldBe optimum
    cg.numberOfVertices shouldBe g.numberOfVertices
    cg.edges.toSet shouldBe g.edges.toSet
    cg.hasLongEdges shouldBe false
    all((0 until cg.numberOfClusters).map(cg.verticesInCluster(_).size)) should be <= capacity

  private def requireOptimal(result: OptimizationResult[(cg: ClusterGraph, c: Int)]) = result match
    case OptimizationResult.Optimal(solution) => solution
    case other                                => fail(s"Expected an optimal solution, got $other")

  private val instances = Seq(
    "a connected graph" -> graph(3, 0 -> 1, 1 -> 2),
    "two components" -> graph(4, 0 -> 2, 1 -> 3),
    "a component and isolates" -> graph(5, 0 -> 2, 2 -> 4),
    "components of different widths and an isolate" -> graph(6, 0 -> 2, 2 -> 4, 0 -> 4, 1 -> 3),
    "all isolated" -> graph(4),
    "single vertex" -> graph(1)
  )

  for (name, g) <- instances do
    "Bucket-width algorithms" should s"solve $name with all three bucket-width algorithms" in:
      val expected = optimalWidth(g)
      verify(
        g,
        Bucketwidth.binSearchSat(g, settings).getOrElse(fail("SAT search failed")),
        expected
      )
      verify(g, requireOptimal(Bucketwidth.milp(g, settings, writeModels = false)), expected)
      verify(g, requireOptimal(Bucketwidth.maxSat(g, settings)), expected)
  end for

  "Solution extraction" should "accept bucket indices larger than the number of vertices" in:
    val g = graph(3, 0 -> 1)
    val result = GurobiSolution.xVars2cg(g, Seq("x7_0" -> 1.0, "x8_1" -> 1.0, "x8_2" -> 1.0))
    verify(g, result, 2)

  "Bucket-width algorithms" should "reject empty graphs" in:
    val empty = graph(0)
    intercept[RuntimeException](
      Bucketwidth.binSearchSat(empty, settings)
    ).getMessage shouldBe "graph is empty"
    intercept[RuntimeException](
      Bucketwidth.milp(empty, settings, writeModels = false)
    ).getMessage shouldBe "graph is empty"
    intercept[RuntimeException](
      Bucketwidth.maxSat(empty, settings)
    ).getMessage shouldBe "graph is empty"
end BucketwidthDisconnectedSpec
