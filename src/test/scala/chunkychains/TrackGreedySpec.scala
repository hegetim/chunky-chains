// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import chunkychains.core.{ClusterGraph, SimpleGraph}
import chunkychains.draw.{ChainEmbedding, CrossingCount}
import chunkychains.draw.ChainEmbedding.{ConcentrationPoint, Track}
import chunkychains.layout.{ConfluentLayout, TrackGreedy}
import chunkychains.optimize.{Crossings, OptimizationResult, ORTools}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scala.concurrent.duration.*

class TrackGreedySpec extends AnyFlatSpec with Matchers:
  private val settings =
    ORTools.defaults.copy(numThreads = 1, timeLimit = 10.seconds, verbose = false)

  private def graph(mapping: IndexedSeq[Int], edges: Seq[(Int, Int)]): ClusterGraph =
    val buf = SimpleGraph.GraphBuffer.reserve(mapping.size)
    edges.distinct.foreach((u, v) => buf.addEdge(u, v))
    ClusterGraph(buf.mkGraph, mapping)

  private def check(g: ClusterGraph, tracks: IndexedSeq[Seq[Track]]): (Long, ChainEmbedding) =
    val (count, embedding) = TrackGreedy.run(g, tracks)
    CrossingCount(embedding) shouldBe count
    val vertices =
      embedding.top ++ embedding.bottom ++ embedding.intermediate.flatMap(p => p.left ++ p.right)
    vertices.sorted shouldBe (0 until g.numberOfVertices)
    for cid <- tracks.indices do
      embedding.tracks(cid).groupMapReduce(identity)(_ => 1)(_ + _) shouldBe
        tracks(cid).groupMapReduce(identity)(_ => 1)(_ + _)
    Crossings(g, tracks).solveSat(settings) match
      case OptimizationResult.Optimal((optimum, _)) => count.toDouble should be >= optimum
      case other                                    => fail(s"Expected SAT optimum, got $other")
    (count, embedding)
  end check

  "TrackGreedy" should "handle isolates, singleton buckets, and completely empty gates" in:
    val g = graph(IndexedSeq(0, 1, 2, 3), Seq.empty)
    val (count, emb) = check(g, ConfluentLayout.pseudoTracks(g))
    count shouldBe 0L
    emb.tracks.foreach(_ shouldBe empty)

  it should "handle empty gates before and after a nonempty transition" in:
    val g = graph(IndexedSeq(0, 0, 1, 1, 2, 2, 3, 3), Seq(2 -> 4, 3 -> 5))
    val tracks = ConfluentLayout.pseudoTracks(g)
    tracks.map(_.size) shouldBe IndexedSeq(0, 2, 0)
    val (_, emb) = check(g, tracks)
    emb.tracks.map(_.size) shouldBe IndexedSeq(0, 2, 0)

  it should "preserve shared endpoints and duplicate track occurrences" in:
    val g = graph(IndexedSeq(0, 0, 1, 1), Seq(0 -> 2, 0 -> 3, 1 -> 2, 1 -> 3))
    val t = ConcentrationPoint(Set(0, 1), 0, Set(2, 3))
    val tracks: IndexedSeq[Seq[Track]] = IndexedSeq(Seq(t, t))
    val (_, emb) = check(g, tracks)
    emb.tracks.head.size shouldBe 2

  it should "count unavoidable intra-bucket crossings" in:
    val edges = for u <- 0 until 5; v <- u + 1 until 5 yield u -> v
    val g = graph(IndexedSeq(0, 0, 0, 0, 0, 1), edges)
    val (count, _) = check(g, ConfluentLayout.pseudoTracks(g))
    count shouldBe 5L

  it should "retain gate and vertex orders across odd and even interior buckets" in:
    val edges = Seq(
      0 -> 2,
      0 -> 3,
      1 -> 2,
      1 -> 3,
      2 -> 4,
      2 -> 5,
      3 -> 4,
      3 -> 5,
      4 -> 6,
      4 -> 7,
      5 -> 6,
      5 -> 7,
      2 -> 3,
      4 -> 5
    )
    val g = graph(IndexedSeq(0, 0, 1, 1, 2, 2, 3, 3), edges)
    val tracks: IndexedSeq[Seq[Track]] = IndexedSeq(
      Seq(ConcentrationPoint(Set(0, 1), 0, Set(2, 3))),
      Seq(ConcentrationPoint(Set(2, 3), 1, Set(4, 5))),
      Seq(ConcentrationPoint(Set(4, 5), 2, Set(6, 7)))
    )
    check(g, tracks)

  it should "expose the cost of committing to a tied fan order before seeing its targets" in:
    import chunkychains.draw.ChainEmbedding.PseudoTrack
    val g = graph(IndexedSeq(0, 1, 1, 1), Seq(0 -> 1, 0 -> 2, 0 -> 3, 1 -> 2))
    val fan = IndexedSeq(1, 2, 3).map(v => PseudoTrack(0, 0, v))
    // All six gate orders cost zero at the source. Exhaust the six bottom orders
    // to separate the cost of the gate decision from any later greedy decisions.
    for gate <- fan.permutations do
      val best = IndexedSeq(1, 2, 3).permutations.map: bottom =>
        CrossingCount(ChainEmbedding(g, IndexedSeq(0), bottom, IndexedSeq.empty, IndexedSeq(gate)))
      best.min shouldBe (if gate(1).to == 3 then 1L else 0L)
      val (count, emb) = TrackGreedy.run(g, IndexedSeq(gate))
      CrossingCount(emb) shouldBe count
      count shouldBe (if emb.tracks.head(1).toVertices == Set(3) then 1L else 0L)
    CrossingCount(layout.ConGreedy(g).mkEmbedding.withPseudoTracks) shouldBe 0L

  it should "reject long edges and an incorrect number of transitions" in:
    val long = graph(IndexedSeq(0, 1, 2), Seq(0 -> 2))
    intercept[IllegalArgumentException](TrackGreedy.run(long, IndexedSeq(Seq.empty, Seq.empty)))
    val short = graph(IndexedSeq(0, 1), Seq(0 -> 1))
    intercept[IllegalArgumentException](TrackGreedy.run(short, IndexedSeq.empty))
end TrackGreedySpec
