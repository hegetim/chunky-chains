package chunkychains
package layout

import core.ClusterGraph
import ConGreedy.*

import collection.mutable, collection.BitSet

class ConGreedy(g: ClusterGraph):
  def orderCluster(
      cid: Int,
      prev: IndexedSeq[Int],
      startLeft: Boolean
  ) =
    val state = State(g, cid, prev, startLeft)

    while state.notAllPlaced do
      val v = state.popUnplaced()
      for
        u <- state.unplacedNeighbors(v.id)
        (x, y) <- state.closedEdges
        if x != u && y != u
      do ???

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
      prev: IndexedSeq[Int],
      startLeft: Boolean
  ):
    val cluster = BitSet(g.verticesInCluster(cid)*)
    val nextCluster =
      if cid == g.numberOfClusters - 1 then BitSet.empty
      else BitSet(g.verticesInCluster(cid + 1)*)
    val placed = mutable.BitSet(prev*)
    val unplaced =
      mutable.ArrayDeque.from:
        g.verticesInCluster(cid)
          .map: v =>
            val pn = g(v).neighbors.count(placed(_))
            Unplaced(id = v, placed = pn, unplaced = g(v).degree - pn)
    val closed = mutable.BitSet.empty
    val left = mutable.ArrayDeque.empty[Int]
    val right = mutable.ArrayDeque.empty[Int]

    def notAllPlaced = unplaced.nonEmpty

    def popUnplaced() =
      unplaced.sortInPlaceBy(_.connectivity)
      unplaced.removeHead()

    def nextClusterToSentinel(v: Int) = if nextCluster(v) then -1 else v
    def unplacedNeighbors(v: Int) =
      g(v).neighbors.map(nextClusterToSentinel).filter(placed(_))

    def closedEdges = closed.map(fromId)

    val n = g.numberOfVertices
    def edgeId(u: Int, v: Int) = (u min v) * n + (u max v)
    def fromId(eid: Int) = (eid / n, eid % n)
  end State

end ConGreedy
