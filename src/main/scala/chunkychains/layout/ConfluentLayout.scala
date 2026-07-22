package chunkychains
package layout

import core.{ClusterGraph, SimpleGraph, Subgraph}, SimpleGraph.Edge
import draw.ChainEmbedding.{ConcentrationPoint, PseudoTrack}
import optimize.BicliqueCover

object ConfluentLayout:
  def mkTracks(cg: ClusterGraph) = for cid <- 0 until cg.numberOfClusters - 1 yield
    val (partA, partB) = collection.mutable.BitSet.empty -> collection.mutable.BitSet.empty
    for u <- cg.verticesInCluster(cid) do
      partA += u
      for v <- cg(u).neighbors if cg.cluster(u) == cid + 1 do partB += v
    val trans = Subgraph.fromVertices(cg.asSimple, partA ++ partB)
    BicliqueCover(trans.asGraph).get.map: bc =>
      if cg.cluster(trans.formerly(bc.a.head)) == cid then
        ConcentrationPoint(bc.a.map(trans.formerly), cid, bc.b.map(trans.formerly))
      else ConcentrationPoint(bc.b.map(trans.formerly), cid, bc.a.map(trans.formerly))

  def pseudoTracks(cg: ClusterGraph) = for cid <- 0 until cg.numberOfClusters - 1
  yield for
    e <- cg.edgesToNextCluster(cid)
    Edge(from, to) = if cg.cluster(e.from) == cid then e else e.flipped
  yield PseudoTrack(from, cid, to)
end ConfluentLayout
