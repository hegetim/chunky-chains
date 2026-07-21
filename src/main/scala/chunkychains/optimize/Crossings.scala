package chunkychains
package optimize

import core.ClusterGraph
import layout.ConfluentLayout.Track
import chunkychains.draw.PearlChainEmbedding

class Crossings(g: ClusterGraph, tracks: IndexedSeq[Seq[Track]], balance: Boolean = false):
  private val gateWidth = tracks.map(_.size).max
  private enum TorV:
    case Track(cid: Int, idx: Int)
    case Vertex(id: Int)

    def show = this match
      case Track(cid, idx) => s"t${cid * gateWidth + idx}"
      case Vertex(id)      => s"v$id"

    override def toString() = this match
      case Track(cid, idx) => s"${show}[$cid,$idx]"
      case Vertex(id)      => show
  end TorV

  private def x(u: TorV, v: TorV) =
    assert(u != v)
    variable.int(s"x${u.show}_${v.show}") between 0 and 1
  private def y(u: TorV, v: TorV, s: TorV, t: TorV) =
    assert(u != s && u != t && v != s && v != t && u != v && s != t)
    variable.int(s"y${u.show}_${v.show}_${s.show}_${t.show}") between 0 and 1

  def solveMilp(solver: ORTools.MilpSolver = ORTools.MilpSolver.`CP-SAT`) =
    val constraints = collection.mutable.ArrayBuffer.empty[Constraint]
    val crossingVars = collection.mutable.ArrayBuffer.empty[LinearExpr]
    // val DEBUG_PSEUDO_EDGES = collection.mutable.ArrayBuffer.empty[(TorV, TorV)]

    var topGate: Seq[Track] = Nil
    for (cid, btmGate) <- (0 until g.numberOfClusters) zip (tracks :+ Nil) do
      val tvs = topGate.zipWithIndex.map((t, i) => TorV.Track(t.fromCluster, i))
      val mvs = g.verticesInCluster(cid).map(TorV.Vertex(_))
      val bvs = btmGate.zipWithIndex.map((t, i) => TorV.Track(t.fromCluster, i))

      for
        u <- tvs ++ mvs ++ bvs
        v <- tvs ++ mvs ++ bvs if v != u
      do constraints += x(u, v) + x(v, u) === 1

      for
        u <- tvs ++ mvs ++ bvs
        v <- tvs ++ mvs ++ bvs if v != u
        w <- tvs ++ mvs ++ bvs if w != u && w != v
      do constraints += x(u, v) + x(v, w) - x(u, w) <= 1

      for
        u <- tvs
        v <- mvs ++ bvs
      do constraints += x(u, v) === 1

      for
        u <- mvs
        v <- bvs
        w <- bvs if v != w
      do constraints += x(v, u) === x(w, u)

      if balance && cid != 0 && cid != tracks.length then
        val (lb, ub) = mvs.length / 2 -> (mvs.length + 1) / 2
        constraints += mvs.map(x(TorV.Track(cid, 0), _)).fold(LinearExpr(0))(_ + _) <= ub
        constraints += mvs.map(x(TorV.Track(cid, 0), _)).fold(LinearExpr(0))(_ + _) >= lb

      val es = (for (t, i) <- topGate.zipWithIndex; v <- t.toVertices.iterator
      yield TorV.Track(t.fromCluster, i) -> TorV.Vertex(v))
        ++ (for e <- g.edgesInCluster(cid) yield TorV.Vertex(e.from) -> TorV.Vertex(e.to))
        ++ (for (b, i) <- btmGate.zipWithIndex; v <- b.fromVertices.iterator
        yield TorV.Vertex(v) -> TorV.Track(b.fromCluster, i))
      // DEBUG_PSEUDO_EDGES ++= es

      for
        ((u, v), i) <- es.zipWithIndex
        (s, t) <- es.drop(i + 1) if u != s && u != t && v != s && v != t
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

    val res = ORTools.solveMilp(crossingVars.toSeq.sumAll, constraints.toSeq, use = solver) match
      case Some(solution) =>
        // println(DEBUG_PSEUDO_EDGES.mkString("\n"))
        mkEmbedding(solution)
      case None =>
        println("infeasible")
        ???

    os.write.over(os.pwd / "debug.lp", LPFormat(crossingVars.toSeq.sumAll, constraints.toSeq))

    res
  end solveMilp

  private def mkEmbedding(sol: ORTools.MilpSolution) =
    val buckets = collection.mutable.ArrayBuffer.empty[(IndexedSeq[Int], IndexedSeq[Int])]
    val tracksSorted = collection.mutable.ArrayBuffer.empty[IndexedSeq[Track]]

    for cid <- 0 until g.numberOfClusters do
      val sorted = g.verticesInCluster(cid).sortWith((u, v) => sol(s"xv${u}_v${v}") == 1)

      val btmIdx =
        if cid < tracks.size && tracks(cid).nonEmpty then
          val tmp = sorted.indexWhere(v => sol(s"xt${cid * gateWidth}_v$v") == 1)
          if tmp >= 0 then tmp else sorted.length
        else sorted.length
      if cid % 2 == 0 then buckets += sorted.splitAt(btmIdx)
      else buckets += sorted.reverse.splitAt(sorted.length - btmIdx)
      println(s"[DEBG] ${buckets.lastOption}")

      if cid < tracks.length then
        tracksSorted += tracks(cid).toIndexedSeq.zipWithIndex
          .sortWith:
            case ((s, i), (t, j)) =>
              sol(s"xt${s.fromCluster * gateWidth + i}_t${t.fromCluster * gateWidth + j}") == 1
          .map(_._1)
    end for

    buckets.toIndexedSeq match
      case (topL, topR) +: inter :+ (botL, botR) =>
        (
          emb = PearlChainEmbedding(g, topL ++ topR, botL ++ botR, inter, Seq.empty),
          tracks = tracksSorted.toIndexedSeq
        )
  end mkEmbedding

end Crossings
