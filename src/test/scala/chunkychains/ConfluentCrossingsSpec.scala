// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import chunkychains.core.{ClusterGraph, SimpleGraph}
import chunkychains.layout.ConfluentLayout
import chunkychains.optimize.{BicliqueCover, Crossings, OptimizationResult, ORTools}
import scala.collection.immutable.BitSet
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scala.concurrent.duration.*

class ConfluentCrossingsSpec extends AnyFlatSpec with Matchers:
  private val settings =
    ORTools.defaults.copy(numThreads = 1, timeLimit = 10.seconds, verbose = false)

  "Confluent track selection" should "handle high vertex IDs in a sparse graph" in:
    val buf = SimpleGraph.GraphBuffer.reserve(8)
    buf.addEdge(2, 7)
    val graph = ClusterGraph(buf.mkGraph, IndexedSeq(0, 0, 0, 1, 1, 1, 1, 1))
    ConfluentLayout.solveTracks(graph, settings) match
      case OptimizationResult.Optimal(tracks) =>
        tracks.size shouldBe 1
        tracks.head.size shouldBe 1
        tracks.head.head.fromVertices shouldBe Set(2)
        tracks.head.head.toVertices shouldBe Set(7)
      case other => fail(s"Expected optimal tracks, got $other")

  it should "cover a nontrivial biclique using one track" in:
    val buf = SimpleGraph.GraphBuffer.reserve(4)
    for u <- 0 to 1; v <- 2 to 3 do buf.addEdge(u, v)
    val graph = ClusterGraph(buf.mkGraph, IndexedSeq(0, 0, 1, 1))
    ConfluentLayout.solveTracks(graph, settings) match
      case OptimizationResult.Optimal(tracks) =>
        tracks.head.size shouldBe 1
        tracks.head.head.fromVertices shouldBe Set(0, 1)
        tracks.head.head.toVertices shouldBe Set(2, 3)
      case other => fail(s"Expected optimal tracks, got $other")

  it should "discard empty bicliques from a feasible MILP solution" in:
    val buf = SimpleGraph.GraphBuffer.reserve(2)
    buf.addEdge(0, 1)
    val values = (for i <- 0 until 2; v <- 0 until 2; side <- Seq(1, 2)
    yield s"y${side}_${i}_$v" -> (if i == 0 && ((side == 1 && v == 0) || (side == 2 && v == 1)) then
                                    1.0
                                  else 0.0)).toMap ++
      Map("z_0" -> 1.0, "z_1" -> 1.0)
    val cover = BicliqueCover.mkCover(buf.mkGraph, 2, ORTools.MilpSolution(values, 2.0))
    cover.size shouldBe 1
    cover.head.a shouldBe BitSet(0)
    cover.head.b shouldBe BitSet(1)

  it should "propagate unknown results and retain feasible track covers" in:
    val buf = SimpleGraph.GraphBuffer.reserve(4)
    buf.addEdge(0, 2)
    buf.addEdge(1, 3)
    val graph = ClusterGraph(buf.mkGraph, IndexedSeq(0, 0, 1, 1))
    ConfluentLayout.solveTracksWith(graph)(_ =>
      OptimizationResult.Unknown
    ) shouldBe OptimizationResult.Unknown
    ConfluentLayout.solveTracksWith(graph)(_ =>
      OptimizationResult.Infeasible
    ) shouldBe OptimizationResult.Infeasible
    val biclique = BicliqueCover.Biclique(BitSet(0), BitSet(1))
    ConfluentLayout.solveTracksWith(graph)(_ =>
      OptimizationResult.Feasible(Seq(biclique), 0.5)
    ) match
      case OptimizationResult.Feasible(tracks, bound) =>
        tracks.head.size shouldBe 2
        bound shouldBe 1.0
      case other => fail(s"Expected feasible tracks, got $other")

  "SAT crossing minimization" should "split an interior bucket with empty gates regardless of balance" in:
    val g = SimpleGraph.GraphBuffer.reserve(7).mkGraph
    val graph = ClusterGraph(g, IndexedSeq(0, 0, 1, 1, 1, 2, 2))
    val tracks = ConfluentLayout.pseudoTracks(graph)
    tracks.forall(_.isEmpty) shouldBe true
    for balance <- Seq(false, true) do
      Crossings(graph, tracks, balance).solveSat(settings) match
        case OptimizationResult.Optimal((count, embedding)) =>
          count shouldBe 0.0
          Seq(
            embedding.group(1, LR.Left).size,
            embedding.group(1, LR.Right).size
          ).sorted shouldBe Seq(1, 2)
          (embedding.top ++ embedding.bottom ++ embedding.intermediate.flatMap(p =>
            p.left ++ p.right
          )).sorted shouldBe (0 until 7)
        case other => fail(s"Expected an optimal embedding, got $other")
    end for

  it should "minimize a nonempty crossing objective" in:
    val buf = SimpleGraph.GraphBuffer.reserve(7)
    for u <- 0 until 5; v <- u + 1 until 5 do buf.addEdge(u, v)
    val graph = ClusterGraph(buf.mkGraph, IndexedSeq(0, 0, 0, 0, 0, 1, 1))
    val tracks = ConfluentLayout.pseudoTracks(graph)
    val (count, _) = Crossings(graph, tracks).solveSat(settings).getOrElseError
    count shouldBe 5.0

  it should "report UNKNOWN when no SAT solution is obtained" in:
    val buf = SimpleGraph.GraphBuffer.reserve(2)
    buf.addEdge(0, 1)
    val graph = ClusterGraph(buf.mkGraph, IndexedSeq(0, 1))
    val tracks = ConfluentLayout.pseudoTracks(graph)
    Crossings(graph, tracks, balance = true).solveSat(
      settings.copy(timeLimit = Duration.Zero)
    ) shouldBe OptimizationResult.Unknown

  it should "handle a nonempty outgoing gate after an empty one" in:
    val buf = SimpleGraph.GraphBuffer.reserve(6)
    buf.addEdge(3, 4)
    val graph = ClusterGraph(buf.mkGraph, IndexedSeq(0, 0, 1, 1, 2, 2))
    val tracks = ConfluentLayout.solveTracks(graph, settings).getOrElseError
    tracks.head shouldBe empty
    tracks.last should not be empty
    val (_, embedding) = Crossings(graph, tracks, balance = true).solveSat(settings).getOrElseError
    embedding.group(1, LR.Left).size shouldBe 1
    embedding.group(1, LR.Right).size shouldBe 1

  it should "split an empty outgoing gate after a nonempty one without changing the crossing objective" in:
    val buf = SimpleGraph.GraphBuffer.reserve(7)
    Seq(0 -> 2, 1 -> 3, 2 -> 4, 3 -> 4).foreach((u, v) => buf.addEdge(u, v))
    val graph = ClusterGraph(buf.mkGraph, IndexedSeq(0, 0, 1, 1, 1, 2, 2))
    val tracks = ConfluentLayout.solveTracks(graph, settings).getOrElseError
    tracks.head should not be empty
    tracks.last shouldBe empty
    val counts = for balance <- Seq(false, true) yield
      val (count, embedding) = Crossings(graph, tracks, balance).solveSat(settings).getOrElseError
      Seq(embedding.group(1, LR.Left).size, embedding.group(1, LR.Right).size).sorted shouldBe Seq(
        1,
        2
      )
      count
    counts.distinct.size shouldBe 1
end ConfluentCrossingsSpec
