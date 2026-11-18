// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import chunkychains.core.{SimpleGraph, Subgraph}
import chunkychains.layout.Adaptive
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SafeAdaptiveSpec extends AnyFlatSpec with Matchers:
  private def graph(n: Int, edges: (Int, Int)*): SimpleGraph =
    val buf = SimpleGraph.GraphBuffer.reserve(n)
    edges.foreach((u, v) => buf.addEdge(u, v))
    buf.mkGraph

  private def check(g: SimpleGraph, capacity: Int): Unit =
    val order = Adaptive.safeStartNCHC(g, capacity, 42).safeStart()
    order.sorted shouldBe (0 until g.numberOfVertices)
    val arranged = Algos.arrangeHeur(g, capacity, "safe")
    arranged.numberOfVertices shouldBe g.numberOfVertices
    arranged.edges.toSet shouldBe g.edges.toSet
    all(
      (0 until arranged.numberOfClusters).map(arranged.verticesInCluster(_).size)
    ) should be <= capacity

  "Safe adaptive ordering" should "handle a single isolated vertex" in:
    val singleton = graph(1)
    singleton.assertConnected
    SimpleGraph.bandwidth(singleton, IndexedSeq(0)) shouldBe 0
    check(singleton, 1)

  it should "handle an edgeless graph" in:
    check(graph(4), 2)

  it should "handle an edge and isolated vertices" in:
    check(graph(4, 0 -> 1), 2)

  it should "handle multiple components and an isolated vertex" in:
    check(graph(5, 0 -> 1, 2 -> 3), 2)

  it should "handle components produced by adaptive edge removal" in:
    // Capacity one forces long edges in a star.
    check(graph(5, 0 -> 1, 0 -> 2, 0 -> 3, 0 -> 4), 1)

  "Component splitting" should "preserve the original IDs of singleton and larger components" in:
    val split = Subgraph.splitIntoComponents(graph(3, 0 -> 1))
    split.map(_.asGraph.numberOfVertices).sorted shouldBe Seq(1, 2)
    split.flatMap(s => (0 until s.asGraph.numberOfVertices).map(s.formerly)).sorted shouldBe Seq(
      0,
      1,
      2
    )

  "Empty graph checks" should "reject empty inputs at the relevant boundaries" in:
    val empty = graph(0)
    intercept[RuntimeException](empty.assertNonEmpty).getMessage shouldBe "graph is empty"
    intercept[RuntimeException](
      Subgraph.splitIntoComponents(empty)
    ).getMessage shouldBe "graph is empty"
    intercept[RuntimeException](
      Adaptive.safeStartNCHC(empty, 1, 42)
    ).getMessage shouldBe "graph is empty"
    intercept[RuntimeException](
      Algos.arrangeHeur(empty, 1, "safe")
    ).getMessage shouldBe "graph is empty"
end SafeAdaptiveSpec
