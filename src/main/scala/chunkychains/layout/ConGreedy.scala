package chunkychains
package layout

import core.ClusterGraph, core.SimpleGraph.Edge
import ConGreedy.*

import collection.mutable, collection.BitSet

class ConGreedy(g: ClusterGraph):

  def mkPCEmbedding =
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
    val (top, bottom) = (topRight ++ topLeft, bottomRight ++ bottomLeft)
    draw.PearlChainEmbedding(g, top, bottom, interBuf.toIndexedSeq, Seq.empty)
  end mkPCEmbedding

  def orderCluster(cid: Int, prev: IndexedSeq[Int]) =
    val state = State(g, cid, prev)
    var crossings = 0

    while state.notAllPlaced do
      val marks = Array.fill(state.res.size + 1)(0)
      val v = state.popUnplaced()
      println:
        s"[DEBUG] handling unplaced vertex ${v.id} (+:${v.placed} -:${v.unplaced})"
      for
        u <- state.unplacedNeighbors(v.id)
        (x, y) <- state.closedEdges if x != u && y != u
      do
        val (px, pu, py) = (state.pos(x), state.pos(u), state.pos(y))
        val (pmin, pmax) = (px min py, px max py)
        val po = prev.size
        println:
          s"[DEBUG] closed edge $x -> $y (@$px, @$py) placed vertex $u @$pu po=$po"
        if pmin < pu && pu < pmax then
          for i <- pmax - po + 1 until marks.length do marks(i) += 1
          for i <- 0 until pmin - po do marks(i) += 1
        else for i <- (pmin - po + 1 max 0) to pmax - po do marks(i) += 1
      end for
      // todo secondary objective (place towards center)
      val (cx, i) = marks.zipWithIndex.min
      println(s"[DEBUG] placing ${v.id} at $i")
      state.place(v.id, i)
      crossings += cx
    end while

    val (l, r) = state.res.splitAt(state.res.indexOf(g.numberOfVertices))
    (left = l.toIndexedSeq, crossings = crossings, right = r.tail.toIndexedSeq)
  end orderCluster
end ConGreedy

object ConGreedy:
  private[ConGreedy] class Unplaced(
      val id: Int,
      var placed: Int,
      var unplaced: Int
  ):
    def connectivity = (-placed, unplaced)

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

    def notAllPlaced = unplaced.nonEmpty

    def popUnplaced() =
      unplaced.sortInPlaceBy(_.connectivity)
      unplaced.removeHead()

    def safeNeighbors(v: Int) = if v == n then
      edgesToNextCluster.map(e => if nextCluster(e.to) then e.from else e.to)
    else g(v).neighbors

    def unplacedNeighbors(v: Int) = safeNeighbors(v).filter(placed(_))

    def closedEdges = closed.map(fromId)

    def place(v: Int, i: Int) =
      res.insert(i, v)
      pos_(v) = i + prev.size
      for u <- res.drop(i + 1) do pos_(u) += 1
      placed += v
      if v == n then
        for Edge(u, v) <- edgesToNextCluster do
          val (here, next) = if nextCluster(u) then v -> u else u -> v
          if placed(here) then closed += edgeId(u, v)
          else tickUnplaced(here)
      else
        for u <- g(v).neighbors do
          if placed(u) || nextCluster(u) && placed(n) then
            closed += edgeId(u, v)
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
