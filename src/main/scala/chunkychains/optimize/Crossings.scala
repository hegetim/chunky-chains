package chunkychains
package optimize

import core.ClusterGraph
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
    val crossingVars = collection.mutable.ArrayBuffer.empty[LinearExpr]

    var topGate: Seq[Track] = Nil
    for (cid, btmGate) <- (0 until g.numberOfClusters) zip (tracks :+ Nil) do
      val tvs = topGate.zipWithIndex.map((t, i) => TorV.Track(t.fromCluster, i))
      val mvs = g.verticesInCluster(cid).map(TorV.Vertex(_))
      val bvs = btmGate.zipWithIndex.map((t, i) => TorV.Track(t.fromCluster, i))

      for
        u <- tvs ++ mvs ++ bvs
        v <- tvs ++ mvs ++ bvs if v != u
        w <- tvs ++ mvs ++ bvs if w != u && w != v
      do constraints += x(u, v) + x(v, w) - x(u, w) >= 1

      for
        u <- tvs
        v <- mvs ++ bvs
      do constraints += x(u, v) === 1

      for
        u <- mvs
        v <- bvs
        w <- bvs if v != w
      do constraints += x(v, u) === x(w, u)

      val es = (for (t, i) <- topGate.zipWithIndex; v <- t.toVertices.iterator
      yield TorV.Track(t.fromCluster, i) -> TorV.Vertex(v))
        ++ (for e <- g.edgesInCluster(cid) yield TorV.Vertex(e.from) -> TorV.Vertex(e.to))
        ++ (for (b, i) <- btmGate.zipWithIndex; v <- b.fromVertices.iterator
        yield TorV.Vertex(v) -> TorV.Track(b.fromCluster, i))

      for
        (u, v) <- es
        (s, t) <- es if u != s && u != t && v != s && v != t
      do
        crossingVars += y(u, v, s, t)
        constraints += y(u, v, s, t) >= x(u, s) + x(s, v) + x(v, t) - 2
        constraints += y(u, v, s, t) >= x(s, u) + x(u, t) + x(t, v) - 2
        constraints += y(u, v, s, t) >= x(u, t) + x(t, v) + x(v, s) - 2
        constraints += y(u, v, s, t) >= x(t, u) + x(u, s) + x(s, v) - 2
        constraints += y(u, v, s, t) >= x(v, s) + x(s, u) + x(u, t) - 2
        constraints += y(u, v, s, t) >= x(s, v) + x(v, t) + x(t, u) - 2
        constraints += y(u, v, s, t) >= x(v, t) + x(t, u) + x(u, s) - 2
        constraints += y(u, v, s, t) >= x(t, v) + x(v, s) + x(s, u) - 2
      end for

      topGate = btmGate
    end for

    ORTools.solveMilp(crossingVars.toSeq.sumAll, constraints.toSeq, use = solver)
  end solveMilp

  private def mkEmbedding(sol: ORTools.MilpSolution) =
    val buckets = collection.mutable.ArrayBuffer.empty[(IndexedSeq[Int], IndexedSeq[Int])]
    for cid <- 0 until g.numberOfClusters do
      val sorted = g.verticesInCluster(cid).sortWith((u, v) => sol(s"xv${u}_v${v}") == 1)
      /* todo
       * reverse every other cid
       * if bottom gate populated then get first id and split sorted
       * else split balanced
       * more ???
       */

end Crossings
