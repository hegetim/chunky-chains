package chunkychains
package layout

import core.{ClusterGraph, Subgraph}
import optimize.BicliqueCover
import scala.collection.BitSet

object ConfluentLayout:
  case class Track(fromVertices: BitSet, fromCluster: Int, toVertices: BitSet)

  def mkTracks(cg: ClusterGraph) = for cid <- 0 until cg.numberOfClusters - 1 yield
    val (partA, partB) = collection.mutable.BitSet.empty -> collection.mutable.BitSet.empty
    for u <- cg.verticesInCluster(cid) do
      partA += u
      for v <- cg(u).neighbors if cg.cluster(u) == cid + 1 do partB += v
    val trans = Subgraph.fromVertices(cg.asSimple, partA ++ partB)
    BicliqueCover(trans.asGraph).get.map: bc =>
      if cg.cluster(trans.formerly(bc.a.head)) == cid then
        Track(bc.a.map(trans.formerly), cid, bc.b.map(trans.formerly))
      else Track(bc.b.map(trans.formerly), cid, bc.a.map(trans.formerly))

  def pseudoTracks(cg: ClusterGraph) = for cid <- 0 until cg.numberOfClusters - 1
  yield for e <- cg.edgesToNextCluster(cid)
  yield Track(
    BitSet(if cg.cluster(e.from) == cid then e.from else e.to),
    cid,
    BitSet(if cg.cluster(e.to) == cid + 1 then e.to else e.from)
  )

end ConfluentLayout
