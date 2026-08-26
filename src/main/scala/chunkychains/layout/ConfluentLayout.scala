package chunkychains
package layout

import core.{ClusterGraph, SimpleGraph, Subgraph}, SimpleGraph.Edge
import draw.ChainEmbedding.{ConcentrationPoint, PseudoTrack}
import optimize.BicliqueCover

object ConfluentLayout:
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
