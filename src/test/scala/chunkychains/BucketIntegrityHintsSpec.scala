// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import chunkychains.core.{ClusterGraph, SimpleGraph}
import chunkychains.optimize.{BucketIntegrity, OptimizationResult, ORTools}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scala.concurrent.duration.*

class BucketIntegrityHintsSpec extends AnyFlatSpec with Matchers:
  "SAT bucket integrity" should "accept feasible hints and ignore hints outside the dense bound" in:
    val buf = SimpleGraph.GraphBuffer.reserve(6)
    for v <- 0 until 5 do buf.addEdge(v, v + 1)
    val g = buf.mkGraph
    val settings = ORTools.defaults.copy(numThreads = 1, timeLimit = 10.seconds, verbose = false)
    val denseHint = ClusterGraph(g, IndexedSeq(0, 0, 1, 1, 2, 2))
    val sparseHint = ClusterGraph(g, IndexedSeq(0, 1, 2, 3, 4, 5))
    BucketIntegrity.validSatHint(g, 2, dense = true, denseHint) shouldBe true
    BucketIntegrity.validSatHint(g, 2, dense = true, sparseHint) shouldBe false
    for hint <- Seq(denseHint, sparseHint) do
      BucketIntegrity.sat(g, 2, dense = true, settings, Some(hint)) match
        case OptimizationResult.Optimal(cg) =>
          cg.edgeRating.long shouldBe 0
          all((0 until cg.numberOfClusters).map(cg.verticesInCluster(_).size)) should be <= 2
        case result => fail(s"Expected an optimum, got $result")

  it should "recognize trivial optima for two buckets or edgeless graphs" in:
    val buf = SimpleGraph.GraphBuffer.reserve(5)
    for v <- 0 until 4 do buf.addEdge(v, v + 1)
    val g = buf.mkGraph
    BucketIntegrity.trivialArrangement(g, 2) shouldBe None
    val twoBuckets = BucketIntegrity.trivialArrangement(g, 3).get
    twoBuckets.mapping shouldBe IndexedSeq(0, 0, 0, 1, 1)
    twoBuckets.edgeRating.long shouldBe 0
    BucketIntegrity.bucketBound(5, 2, dense = false) shouldBe 3
    BucketIntegrity.bucketBound(5, 3, dense = false) shouldBe 2
    val edgeless = SimpleGraph.GraphBuffer.reserve(5).mkGraph
    BucketIntegrity.trivialArrangement(edgeless, 2).get.mapping shouldBe IndexedSeq(0, 0, 1, 1, 2)

  it should "handle high capacities and edgeless graphs" in:
    val buf = SimpleGraph.GraphBuffer.reserve(6)
    for v <- 0 until 5 do buf.addEdge(v, v + 1)
    val g = buf.mkGraph
    val settings = ORTools.defaults.copy(numThreads = 1, timeLimit = 10.seconds, verbose = false)
    for dense <- Seq(false, true) do
      val result = BucketIntegrity.sat(g, 5, dense, settings).getOrElseError
      result.edgeRating.long shouldBe 0
      all((0 until result.numberOfClusters).map(result.verticesInCluster(_).size)) should be <= 5
      val edgeless = SimpleGraph.GraphBuffer.reserve(4).mkGraph
      val emptyResult = BucketIntegrity.sat(edgeless, 1, dense, settings).getOrElseError
      emptyResult.numberOfVertices shouldBe 4
      emptyResult.numberOfClusters shouldBe 4
end BucketIntegrityHintsSpec
