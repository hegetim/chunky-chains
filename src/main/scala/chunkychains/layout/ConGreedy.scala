package chunkychains
package layout

import core.ClusterGraph
import ConGreedy.*

import collection.mutable, collection.BitSet

class ConGreedy(g: ClusterGraph):
  // todo order all clusters + assemble the PCEmbedding

  def orderCluster(cid: Int, prev: IndexedSeq[Int]) =
    val state = State(g, cid, prev)

    while state.notAllPlaced do
      val marks = Array.fill(state.res.size + 1)(0)
      val v = state.popUnplaced()
      for
        u <- state.unplacedNeighbors(v.id)
        (x, y) <- state.closedEdges if x != u && y != u
      do
        val (px, pu, py) = (state.pos(x), state.pos(u), state.pos(y))
        val (pmin, pmax) = (px min py, px max py)
        val po = prev.size
        if pmin < pu && pu < pmax then
          for i <- pmax - po + 1 until marks.length do marks(i) += 1
          for i <- 0 until pmin - po do marks(i) += 1
        else for i <- pmin - po + 1 to pmax - po do marks(i) += 1
      end for
      // todo secondary objective (place towards center)
      val (cx, i) = marks.zipWithIndex.min
      state.place(v.id, i)
    end while

    // todo split result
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
    val nextCluster =
      if cid == g.numberOfClusters - 1 then BitSet.empty
      else BitSet(g.verticesInCluster(cid + 1)*)
    val placed = mutable.BitSet(prev*)
    val unplaced =
      mutable.ArrayDeque
        .from:
          g.verticesInCluster(cid)
            .map: v =>
              val pn = g(v).neighbors.count(placed(_))
              Unplaced(id = v, placed = pn, unplaced = g(v).degree - pn)
      += Unplaced(id = n, placed = 0, unplaced = g.edgesToNextCluster(cid).size)
    val closed = mutable.BitSet.empty
    val pos = Array.fill(n + 1)(-1)
    prev.zipWithIndex.foreach((v, i) => pos(v) = i)
    val res = mutable.ArrayDeque.empty[Int]

    def notAllPlaced = unplaced.nonEmpty

    def popUnplaced() =
      unplaced.sortInPlaceBy(_.connectivity)
      unplaced.removeHead()

    def nextClusterToSentinel(v: Int) = if nextCluster(v) then n else v
    def unplacedNeighbors(v: Int) =
      g(v).neighbors.map(nextClusterToSentinel).filter(placed(_))

    def closedEdges = closed.map(fromId)

    def place(v: Int, i: Int) =
      res.insert(i, v)
      pos(v) = i + prev.size
      for u <- res.drop(i + 1) do pos(u) += 1
      placed += v
      for u <- g(v).neighbors do
        if placed(u) then closed += edgeId(u, v)
        else
          val uu = unplaced.find(_.id == u).get
          uu.placed += 1
          uu.unplaced -= 1
    end place

    def edgeId(u: Int, v: Int) = (u min v) * n + (u max v)
    def fromId(eid: Int) = (eid / n, eid % n)
  end State

end ConGreedy
