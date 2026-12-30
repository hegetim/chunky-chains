// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.layout

import chunkychains.core.ClusterGraph
import chunkychains.draw.ChainEmbedding
import chunkychains.draw.ChainEmbedding.Track
import ConGreedy.{Unplaced, markCrossings}
import scala.collection.mutable

/** ConGreedy on the incidence graph of each bucket, with a contiguous outgoing gate. */
object TrackGreedy:
  def run(g: ClusterGraph, tracks: IndexedSeq[Seq[Track]]): (Long, ChainEmbedding) =
    require(g.numberOfClusters >= 2, "at least two buckets are required")
    require(!g.hasLongEdges, "long edges must be stripped before ordering")
    require(tracks.size == g.numberOfClusters - 1, "expected one track sequence per transition")
    for (gate, cid) <- tracks.zipWithIndex; t <- gate do
      require(
        t.fromCluster == cid && t.fromVertices.nonEmpty && t.toVertices.nonEmpty &&
          t.fromVertices.forall(v => v >= 0 && v < g.numberOfVertices && g.cluster(v) == cid) &&
          t.toVertices.forall(v => v >= 0 && v < g.numberOfVertices && g.cluster(v) == cid + 1),
        s"invalid track in transition $cid"
      )
    var prev = IndexedSeq.empty[Track]
    val gates = mutable.ArrayBuffer.empty[Seq[Track]]
    val groups = mutable.ArrayBuffer.empty[(IndexedSeq[Int], IndexedSeq[Int])]
    var total = 0L
    for cid <- 0 until g.numberOfClusters do
      val next = tracks.lift(cid).getOrElse(Nil).toIndexedSeq
      val state = State(g, cid, prev, next)
      total += orderCluster(state)
      val (before, rest) = state.res.toIndexedSeq.span(!state.isTrack(_))
      val (gate, after) = rest.span(state.isTrack)
      val parts =
        if gate.isEmpty && cid > 0 && cid < tracks.size then before.splitAt(before.size / 2)
        else (before, after)
      // Like Crossings, sweep in a shared order and reflect odd buckets for drawing.
      groups += (if cid % 2 == 0 then parts else (parts._2.reverse, parts._1.reverse))
      if cid < tracks.size then
        prev = gate.map(i => next(i - g.numberOfVertices))
        gates += (if cid % 2 == 0 then prev else prev.reverse)
    end for
    val (topL, topR) = groups.head
    val (bottomL, bottomR) = groups.last
    (
      total,
      ChainEmbedding(
        g,
        topR ++ topL,
        bottomL ++ bottomR,
        groups.slice(1, groups.size - 1).toIndexedSeq,
        gates.toIndexedSeq
      )
    )
  end run

  private def orderCluster(state: State): Long =
    var crossings = 0L
    while state.unplaced.nonEmpty do
      val v = state.popUnplaced()
      val marks = state.initMarks(v.id)
      for
        u <- state.neighbors(v.id) if state.placed(u)
        (x, y) <- state.closed if x != u && y != u
      do markCrossings(marks, state.offset, state.pos(x), state.pos(u), state.pos(y))
      val (cx, i) = marks.zipWithIndex.min
      state.place(v.id, i)
      crossings += cx.toLong
    end while
    crossings
  end orderCluster

  private class State(g: ClusterGraph, cid: Int, prev: IndexedSeq[Track], next: IndexedSeq[Track]):
    // Distinct IDs per occurrence, even for equal tracks. Incoming IDs follow outgoing IDs.
    private val n = g.numberOfVertices
    private val top = n + next.size
    val offset = prev.size
    def isTrack(id: Int) = id >= n
    val neighbors = mutable.Map.empty[Int, mutable.ArrayBuffer[Int]]
    val placed = mutable.BitSet.empty
    val pos = mutable.Map.empty[Int, Int]
    val closed = mutable.ArrayBuffer.empty[(Int, Int)]
    val res = mutable.ArrayDeque.empty[Int]
    private val candidates = g.verticesInCluster(cid) ++ (n until top)
    for v <- candidates do neighbors(v) = mutable.ArrayBuffer.empty[Int]
    for (t, i) <- prev.zipWithIndex do
      placed += top + i
      pos(top + i) = i
      for v <- t.toVertices do neighbors(v) += top + i
    private def link(u: Int, v: Int): Unit =
      neighbors(u) += v
      neighbors(v) += u
    for e <- g.edgesInCluster(cid) do link(e.from, e.to)
    for (t, i) <- next.zipWithIndex; v <- t.fromVertices do link(v, n + i)

    val unplaced = mutable.ArrayDeque.from(candidates.map: v =>
      val pn = neighbors(v).count(placed(_))
      Unplaced(v, pn, neighbors(v).size - pn))
    private val entries = unplaced.iterator.map(v => v.id -> v).toMap
    def popUnplaced() =
      unplaced.sortInPlaceBy(_.connectivity)
      unplaced.removeHead()

    def initMarks(v: Int) =
      val marks = Array.fill(res.size + 1)(0.0)
      val first = res.indexWhere(isTrack)
      if first >= 0 then
        val end = res.lastIndexWhere(isTrack) + 1
        val left = res.take(first).map(g(_).degree).sum
        val right = res.drop(end).map(g(_).degree).sum
        for i <- marks.indices do
          if isTrack(v) && (i < first || i > end) || !isTrack(v) && first < i && i < end then
            marks(i) = Double.PositiveInfinity
          else if left > right && i <= first || left <= right && i >= end then marks(i) = 0.5
      else if isTrack(v) then
        val degree = res.map(g(_).degree).sum
        var d = 0
        for i <- marks.indices do
          marks(i) = (d - degree / 2.0).abs / (degree + 1)
          if i < res.size then d += g(res(i)).degree
      end if
      marks
    end initMarks

    def place(v: Int, i: Int): Unit =
      res.insert(i, v)
      pos(v) = i + offset
      for u <- res.drop(i + 1) do pos(u) += 1
      placed += v
      for u <- neighbors(v) do
        if placed(u) then closed += u -> v
        else
          entries(u).placed += 1
          entries(u).unplaced -= 1
    end place
  end State
end TrackGreedy
