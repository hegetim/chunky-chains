// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package layout

import core.ClusterGraph, core.SimpleGraph.Edge
import ConGreedy.*

import collection.mutable, collection.BitSet

class ConGreedy(g: ClusterGraph, verbose: Boolean = true):
  var CROSSINGS_GLOBAL_DEBUG = 0

  def mkEmbedding =
    CROSSINGS_GLOBAL_DEBUG = 0
    val (left = topLeft, right = topRight) =
      orderCluster(cid = 0, prev = IndexedSeq.empty)
    val interBuf =
      mutable.ArrayBuffer.empty[(IndexedSeq[Int], IndexedSeq[Int])]
    var prev = topRight ++ topLeft
    for cid <- 1 until g.numberOfClusters - 1 do
      val (left = left, right = right) = orderCluster(cid, prev)
      interBuf += (left -> right)
      prev = right ++ left
    val (left = bottomLeft, right = bottomRight) =
      orderCluster(cid = g.numberOfClusters - 1, prev)
    val (top, bottom) = (topRight ++ topLeft, bottomLeft ++ bottomRight)
    if verbose then println(s"Crossings: $CROSSINGS_GLOBAL_DEBUG")
    draw.ChainEmbedding(g, top, bottom, interBuf.toIndexedSeq)
  end mkEmbedding

  def orderCluster(cid: Int, prev: IndexedSeq[Int]) =
    val state = State(g, cid, prev)
    var crossings = 0

    while state.notAllPlaced do
      val v = state.popUnplaced()
      val marks = state.initMarks(v.id)
      for
        u <- state.placedNeighbors(v.id)
        (x, y) <- state.closedEdges if x != u && y != u
        (px, pu, py) = (state.pos(x), state.pos(u), state.pos(y))
        if px != pu && py != pu
      do markCrossings(marks, prev.size, px, pu, py)
      end for
      val (cx, i) = marks.zipWithIndex.min
      state.place(v.id, i)
      crossings += cx.toInt
    end while

    val (l, r) = state.res.splitAt(state.res.indexOf(g.numberOfVertices))
    CROSSINGS_GLOBAL_DEBUG += crossings
    if verbose && l.isEmpty then println(s"[WARN] empty left partition in cluster $cid")
    if verbose && r.isEmpty then println(s"[WARN] empty right partition in cluster $cid")
    if l.isEmpty then
      (left = IndexedSeq(r.tail.head), crossings = crossings, right = r.tail.tail.toIndexedSeq)
    else (left = l.toIndexedSeq, crossings = crossings, right = r.tail.toIndexedSeq)
  end orderCluster
end ConGreedy

object ConGreedy:
  /** Mark slots where the chord to u alternates with the closed chord xy. */
  private[layout] def markCrossings(
      marks: Array[Double],
      po: Int,
      px: Int,
      pu: Int,
      py: Int
  ): Unit =
    val (pmin, pmax) = (px min py, px max py)
    if pmin < pu && pu < pmax then
      for i <- pmax - po + 1 until marks.length do marks(i) += 1.0
      for i <- 0 to pmin - po do marks(i) += 1.0
    else for i <- (pmin - po + 1 max 0) to pmax - po do marks(i) += 1.0
  end markCrossings

  private[layout] class Unplaced(
      val id: Int,
      var placed: Int,
      var unplaced: Int
  ):
    def connectivity = (-placed, unplaced)
    override def toString() = s"$id [$placed/${placed + unplaced}]"

  private[ConGreedy] class State(
      g: ClusterGraph,
      cid: Int,
      prev: IndexedSeq[Int]
  ):
    val n = g.numberOfVertices
    val (nextCluster, edgesToNextCluster) =
      if cid == g.numberOfClusters - 1 then BitSet.empty -> IndexedSeq.empty
      else BitSet(g.verticesInCluster(cid + 1)*) -> g.edgesToNextCluster(cid)
    val placed = mutable.BitSet(prev*)
    val unplaced = initUnplaced
    val closed = mutable.BitSet.empty
    val pos_ = initPos
    val res = mutable.ArrayDeque.empty[Int]

    def initUnplaced =
      mutable.ArrayDeque
        .from:
          g.verticesInCluster(cid)
            .map: v =>
              val pn = g(v).neighbors.count(placed(_))
              Unplaced(id = v, placed = pn, unplaced = g(v).degree - pn)
      += Unplaced(id = n, placed = 0, unplaced = edgesToNextCluster.size)

    def initPos =
      val res = Array.fill(n + 1)(-1)
      prev.zipWithIndex.foreach((v, i) => res(v) = i)
      res

    def initMarks(v: Int) =
      val i = res.indexOf(n)
      val marks = Array.fill(res.size + 1)(0.0)
      if i >= 0 then
        val degSumL = res.take(i).map(g(_).degree).sum
        val degSumR = res.drop(i + 1).map(g(_).degree).sum
        for j <- if degSumL > degSumR then 0 to i else i + 1 to res.size do marks(j) = 0.5
      else if v == n then
        val degSum = res.map(g(_).degree).sum
        var d = 0
        for j <- 0 to res.size do
          marks(j) = (d - degSum / 2.0).abs / (degSum + 1)
          if j < res.size then d += g(res(j)).degree
      end if
      marks
    end initMarks

    def initMarks0 = Array.fill(res.size + 1)(0.0)

    def notAllPlaced = unplaced.nonEmpty

    def popUnplaced() =
      unplaced.sortInPlaceBy(_.connectivity)
      unplaced.removeHead()

    def safeNeighbors(v: Int) = if v == n then
      edgesToNextCluster.map(e => if nextCluster(e.to) then e.from else e.to)
    else g(v).neighbors

    def placedNeighbors(v: Int) =
      val res =
        if v == n then
          edgesToNextCluster
            .map(e => if nextCluster(e.to) then e.from else e.to)
            .filter(placed(_))
        else g(v).neighbors.filter(u => placed(u) || nextCluster(u) && placed(n))
      res
    end placedNeighbors

    def closedEdges = closed.map(fromId)

    def place(v: Int, i: Int) =
      res.insert(i, v)
      pos_(v) = i + prev.size
      for u <- res.drop(i + 1) do pos_(u) += 1
      placed += v
      if v == n then
        for Edge(u, v) <- edgesToNextCluster do
          val here = if nextCluster(u) then v else u
          if placed(here) then closed += edgeId(u, v)
          else tickUnplaced(here)
      else
        for u <- g(v).neighbors do
          if placed(u) || nextCluster(u) && placed(n) then closed += edgeId(u, v)
          else tickUnplaced(u)
      end if
    end place

    def tickUnplaced(v: Int) =
      val entry =
        val target = if nextCluster(v) then n else v
        unplaced.find(_.id == target).get
      entry.placed += 1
      entry.unplaced -= 1

    def pos(v: Int) = if nextCluster(v) then pos_(n) else pos_(v)

    def edgeId(u: Int, v: Int) = (u min v) * n + (u max v)
    def fromId(eid: Int) = (eid / n, eid % n)
  end State

end ConGreedy
