// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package layout

import core.{ClusterGraph, SimpleGraph, Subgraph}, SimpleGraph.Edge
import draw.ChainEmbedding.{ConcentrationPoint, PseudoTrack, Track}
import optimize.{BicliqueCover, OptimizationResult, ORTools}

object ConfluentLayout:
  /** Select tracks per transition, preserving solver status and per-call settings. */
  def solveTracks(
      cg: ClusterGraph,
      settings: ORTools.Settings
  ): OptimizationResult[IndexedSeq[Seq[Track]]] =
    solveTracksWith(cg)(graph => BicliqueCover.solve(graph, settings = settings))

  private[chunkychains] def solveTracksWith(cg: ClusterGraph)(
      solve: SimpleGraph => OptimizationResult[Seq[BicliqueCover.Biclique]]
  ): OptimizationResult[IndexedSeq[Seq[Track]]] =
    val result = collection.mutable.ArrayBuffer.empty[Seq[Track]]
    var feasible = false
    var lowerBound = 0.0
    var cid = 0
    while cid < cg.numberOfClusters - 1 do
      val edges = cg.edgesToNextCluster(cid)
      val tracks = collection.mutable.ArrayBuffer.empty[Track]
      if edges.nonEmpty then
        val trans = Subgraph.fromEdges(cg.asSimple, edges, allowDisconnected = true)
        val parts = Subgraph.splitIntoComponents(trans.asGraph).iterator
        while parts.hasNext do
          val part = parts.next()
          val cover = solve(part.asGraph) match
            case OptimizationResult.Optimal(value) =>
              lowerBound += value.size
              value
            case OptimizationResult.Feasible(value, bound) =>
              feasible = true
              lowerBound += bound
              value
            case OptimizationResult.Infeasible     => return OptimizationResult.Infeasible
            case OptimizationResult.Unknown        => return OptimizationResult.Unknown
            case OptimizationResult.Error(message) => return OptimizationResult.Error(message)
          val original = (i: Int) => trans.formerly(part.formerly(i))
          for bc <- cover do
            if cg.cluster(original(bc.a.head)) == cid then
              tracks += ConcentrationPoint(bc.a.map(original), cid, bc.b.map(original))
            else tracks += ConcentrationPoint(bc.b.map(original), cid, bc.a.map(original))
        end while
      end if
      result += tracks.toSeq
      cid += 1
    end while
    val selected = result.toIndexedSeq
    if feasible then OptimizationResult.Feasible(selected, lowerBound)
    else OptimizationResult.Optimal(selected)
  end solveTracksWith

  def mkTracks(cg: ClusterGraph) = for cid <- 0 until cg.numberOfClusters - 1 yield
    val edges = for
      u <- cg.verticesInCluster(cid)
      v <- cg(u).neighbors if cg.cluster(v) == cid + 1
    yield Edge(u, v)
    if edges.nonEmpty then
      val trans = Subgraph.fromEdges(cg.asSimple, edges, allowDisconnected = true)
      Subgraph
        .splitIntoComponents(trans.asGraph)
        .flatMap: part =>
          BicliqueCover(part.asGraph).get.map: bc =>
            val f = (i: Int) => trans.formerly(part.formerly(i))
            if cg.cluster(f(bc.a.head)) == cid then
              ConcentrationPoint(bc.a.map(f), cid, bc.b.map(f))
            else ConcentrationPoint(bc.b.map(f), cid, bc.a.map(f))
    else Seq.empty[ConcentrationPoint]
    end if

  def pseudoTracks(cg: ClusterGraph) = for cid <- 0 until cg.numberOfClusters - 1
  yield for
    e <- cg.edgesToNextCluster(cid)
    Edge(from, to) = if cg.cluster(e.from) == cid then e else e.flipped
  yield PseudoTrack(from, cid, to)
end ConfluentLayout
