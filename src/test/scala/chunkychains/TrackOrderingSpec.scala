// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import chunkychains.core.{ClusterGraph, SimpleGraph}
import chunkychains.draw.{ChainEmbedding, CrossingCount}
import chunkychains.draw.ChainEmbedding.{ConcentrationPoint, Track}
import chunkychains.layout.{ConfluentLayout, TrackOrdering}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TrackOrderingSpec extends AnyFlatSpec with Matchers:
  private val tracks = (0 until 3).map: i =>
    val a = 4 * i
    IndexedSeq(
      ConcentrationPoint(Set(a, a + 1), i, Set(a + 4, a + 6)),
      ConcentrationPoint(Set(a + 1, a + 2), i, Set(a + 5, a + 6)),
      ConcentrationPoint(Set(a + 3), i, Set(a + 4, a + 7))
    )
  private val emb =
    val buf = SimpleGraph.GraphBuffer.reserve(16)
    val edges = for gate <- tracks; t <- gate; u <- t.fromVertices; v <- t.toVertices yield u -> v
    edges.distinct.foreach((u, v) => buf.addEdge(u, v))
    buf.addEdge(0, 2)
    buf.addEdge(1, 3)
    val g = ClusterGraph(buf.mkGraph, (0 until 16).map(_ / 4))
    ChainEmbedding(
      g,
      IndexedSeq(0, 1, 2, 3),
      IndexedSeq(14, 12, 13, 15),
      IndexedSeq((IndexedSeq(5, 6), IndexedSeq(4, 7)), (IndexedSeq(8), IndexedSeq(11, 9, 10))),
      tracks
    )
  end emb

  "TrackOrdering" should "predict the change in total crossings for every gate permutation" in:
    for cid <- tracks.indices do
      val gate = tracks(cid)
      val costs = TrackOrdering.pairCosts(emb, cid, gate)
      val residuals = gate.indices.toVector.permutations.map: p =>
        val cost = (for i <- p.indices; j <- i + 1 until p.size yield costs(p(i))(p(j))).sum
        CrossingCount(emb.copy(tracks = tracks.updated(cid, p.map(gate)))) - cost
      residuals.toSet.size shouldBe 1
    val (count, result) = TrackOrdering.run(emb, tracks)
    count shouldBe CrossingCount(result)
    result.copy(tracks = tracks) shouldBe emb
    for cid <- tracks.indices do result.tracks(cid) should contain theSameElementsAs tracks(cid)

  it should "match deferred pseudo-track ordering even with shuffled input" in:
    val pseudo = ConfluentLayout.pseudoTracks(emb.base)
    val expected = CrossingCount(emb.withPseudoTracks)
    val random = new scala.util.Random(42)
    for _ <- 0 until 20 do
      TrackOrdering.run(emb, pseudo.map(gate => random.shuffle(gate)))._1 shouldBe expected

  it should "break a weighted cycle and preserve acyclic preferences" in:
    val costs = Array(Array(0L, 0L, 1L), Array(9L, 0L, 0L), Array(0L, 7L, 0L))
    TrackOrdering.greedyOrder(TrackOrdering.preferences(costs)) shouldBe IndexedSeq(0, 1, 2)
    costs(0)(2) = 0L
    TrackOrdering.greedyOrder(TrackOrdering.preferences(costs)) shouldBe IndexedSeq(0, 1, 2)

  it should "keep empty transitions and equal track occurrences" in:
    val buf = SimpleGraph.GraphBuffer.reserve(3)
    buf.addEdge(1, 2)
    val g = ClusterGraph(buf.mkGraph, IndexedSeq(0, 1, 2))
    val t: Track = ConcentrationPoint(Set(1), 1, Set(2))
    val gates = IndexedSeq(Seq.empty[Track], Seq(t, t))
    val input =
      ChainEmbedding(g, IndexedSeq(0), IndexedSeq(2), IndexedSeq((IndexedSeq(1), IndexedSeq.empty)))
    TrackOrdering.run(input, gates) shouldBe (0L, input.copy(tracks = gates))
  "Crossing portfolio" should "provide a complete feasible assignment for either cover type" in:
    import chunkychains.layout.{CrossingPortfolio, ConGreedy, TrackGreedy}
    import chunkychains.optimize.{Crossings, ORTools}
    import scala.concurrent.duration.*
    val settings = ORTools.defaults.copy(numThreads = 1, timeLimit = 10.seconds, verbose = false)
    for gates <- Seq(tracks, ConfluentLayout.pseudoTracks(emb.base)) do
      val ordered = TrackOrdering.run(ConGreedy(emb.base).mkEmbedding, gates)
      val greedy = TrackGreedy.run(emb.base, gates)
      val (count, best) = CrossingPortfolio.run(emb.base, gates)
      count shouldBe (ordered._1 min greedy._1)
      val model = Crossings(emb.base, gates)
      val hints = model.satHints(best)
      val (fixed, decoded) = model.solveWithHints(settings, hints, fixHints = true).getOrElseError
      fixed shouldBe count.toDouble
      decoded shouldBe best
      if gates == tracks then
        model.solveSat(settings, Some(best)).getOrElseError._1 should be <= fixed
    end for

  it should "reject a missing track and an infeasible balance hint" in:
    import chunkychains.optimize.Crossings
    intercept[IllegalArgumentException](
      Crossings(emb.base, tracks).satHints(emb.copy(tracks = tracks.updated(0, tracks.head.tail)))
    )
    intercept[IllegalArgumentException](Crossings(emb.base, tracks, balance = true).satHints(emb))
end TrackOrderingSpec
