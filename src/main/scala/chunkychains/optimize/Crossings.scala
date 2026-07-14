package chunkychains
package optimize

import core.SimpleGraph, core.ClusterGraph, SimpleGraph.Vertex
import layout.ConfluentLayout.Track

class Crossings(g: ClusterGraph, tracks: IndexedSeq[Seq[Track]], capacity: Int):
  private enum TorV:
    case Track(cid: Int, idx: Int)
    case Vertex(id: Int)

    def show = this match
      case Track(cid, idx) => s"t${cid * capacity + idx}"
      case Vertex(id)      => s"v$id"

  private def x(u: TorV, v: TorV) = variable.int(s"x${u.show}_${v.show}") between 0 and 1
  private def y(u: TorV, v: TorV, s: TorV, t: TorV) =
    variable.int(s"y${u.show}_${v.show}_${s.show}_${t.show}") between 0 and 1

  def solveMilp(solver: ORTools.MilpSolver = ORTools.MilpSolver.`CP-SAT`) =
    val constraints = collection.mutable.ArrayBuffer.empty[Constraint]
    for (cid, ts) <- (0 until g.numberOfClusters) zip (tracks :+ Nil) do ???
end Crossings
