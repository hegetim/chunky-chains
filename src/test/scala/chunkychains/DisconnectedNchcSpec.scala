// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import chunkychains.core.SimpleGraph
import chunkychains.layout.NodeCentroidHillClimbing
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DisconnectedNchcSpec extends AnyFlatSpec with Matchers:
  private def graph(n: Int, edges: (Int, Int)*): SimpleGraph =
    val buf = SimpleGraph.GraphBuffer.reserve(n)
    edges.foreach((u, v) => buf.addEdge(u, v))
    buf.mkGraph

  private def check(g: SimpleGraph): (Int, IndexedSeq[Int]) =
    val result = NodeCentroidHillClimbing.runDisconnected(g)
    result.order.sorted shouldBe (0 until g.numberOfVertices)
    result.bw shouldBe SimpleGraph.bandwidth(g, result.order)
    val isolated = g.vertices.filter(_.neighbors.isEmpty).map(_.id)
    if isolated.nonEmpty then result.order.takeRight(isolated.size) shouldBe isolated
    result.bw -> result.order

  "Component-wise NCHC" should "preserve connected-graph behavior" in:
    val g = graph(4, 0 -> 1, 1 -> 2, 1 -> 3)
    val expected = NodeCentroidHillClimbing(g).run()
    val (bw, order) = check(g)
    bw shouldBe expected.bw
    order shouldBe expected.order

  it should "order interleaved components before isolated vertices" in:
    val g = graph(8, 1 -> 4, 4 -> 6, 2 -> 5)
    val (bw, order) = check(g)
    order.takeRight(3) shouldBe IndexedSeq(0, 3, 7)
    bw shouldBe 1

  it should "report the maximum component bandwidth" in:
    val g = graph(8, 0 -> 2, 2 -> 4, 4 -> 0, 1 -> 3, 3 -> 5, 5 -> 7)
    val (bw, _) = check(g)
    bw shouldBe 2

  it should "return zero bandwidth for an edgeless or empty graph" in:
    check(graph(4)) shouldBe (0, IndexedSeq(0, 1, 2, 3))
    check(graph(1)) shouldBe (0, IndexedSeq(0))
    check(graph(0)) shouldBe (0, IndexedSeq.empty)

  it should "return a consistent ordering for a previously problematic disconnected graph" in:
    val g = graph(
      10,
      0 -> 2,
      0 -> 5,
      1 -> 6,
      1 -> 7,
      2 -> 4,
      2 -> 8,
      3 -> 6,
      3 -> 9,
      4 -> 8,
      5 -> 8,
      6 -> 9,
      7 -> 9
    )
    check(g)
end DisconnectedNchcSpec
