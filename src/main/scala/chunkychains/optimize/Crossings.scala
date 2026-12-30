// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package optimize

import core.ClusterGraph
import draw.ChainEmbedding, ChainEmbedding.Track

class Crossings(g: ClusterGraph, tracks: IndexedSeq[Seq[Track]], balance: Boolean = false):
  private val gateWidth = tracks.map(_.size).maxOption.getOrElse(0)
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

  private def balancedInternal(cid: Int) =
    balance && cid > 0 && cid < g.numberOfClusters - 1 && g.verticesInCluster(cid).nonEmpty

  private def x(u: TorV, v: TorV) =
    assert(u != v)
    variable.int(s"x${u.show}_${v.show}") between 0 and 1
  private def y(u: TorV, v: TorV, s: TorV, t: TorV) =
    assert(u != s && u != t && v != s && v != t && u != v && s != t)
    variable.int(s"y${u.show}_${v.show}_${s.show}_${t.show}") between 0 and 1

  def solveMilp(
      solver: ORTools.MilpSolver = ORTools.MilpSolver.`CP-SAT`,
      settings: ORTools.Settings = ORTools.defaults
  ) =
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

      if balancedInternal(cid) && btmGate.nonEmpty then
        val (lb, ub) = mvs.length / 2 -> (mvs.length + 1) / 2
        constraints += mvs.map(x(TorV.Track(cid, 0), _)).sumAll <= ub
        constraints += mvs.map(x(TorV.Track(cid, 0), _)).sumAll >= lb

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

    val obj = crossingVars.toSeq.sumAll

    ORTools
      .solveMilp(obj, constraints.toSeq, use = solver, settings = settings)
      .map(s => s.objective -> mkEmbedding(s.solution))
  end solveMilp

  private def orderId(u: TorV, v: TorV) = s"x${u.show}_${v.show}"
  private def crossingId(u: TorV, v: TorV, s: TorV, t: TorV) =
    s"y${u.show}_${v.show}_${s.show}_${t.show}"

  private def crossingPairs(cid: Int) =
    val top = tracks.lift(cid - 1).getOrElse(Nil)
    val bottom = tracks.lift(cid).getOrElse(Nil)
    val es = (for (t, i) <- top.zipWithIndex; v <- t.toVertices.iterator
    yield TorV.Track(cid - 1, i) -> TorV.Vertex(v)) ++
      g.edgesInCluster(cid).map(e => TorV.Vertex(e.from) -> TorV.Vertex(e.to)) ++
      (for (t, i) <- bottom.zipWithIndex; v <- t.fromVertices.iterator
      yield TorV.Vertex(v) -> TorV.Track(cid, i))
    for
      ((u, v), i) <- es.iterator.zipWithIndex
      (s, t) <- es.iterator.drop(i + 1) if u != s && u != t && v != s && v != t
    yield (u, v, s, t)
  end crossingPairs

  /** A complete feasible CP-SAT assignment for this model, not an objective cutoff. */
  def satHints(emb: ChainEmbedding): Map[String, Int] =
    require(emb.base eq g, "hint must use the model graph")
    require(
      emb.intermediate.size == g.numberOfClusters - 2 && emb.tracks.size == tracks.size &&
        tracks.size == g.numberOfClusters - 1,
      "wrong number of buckets or gates"
    )
    val hints = collection.mutable.Map.empty[String, Int]
    val gates = tracks.indices.map: cid =>
      // Match occurrences, not only distinct tracks. Undo the drawing reflection once per gate.
      val remaining = collection.mutable.ArrayBuffer.from(tracks(cid).zipWithIndex)
      val gate = emb
        .tracks(cid)
        .map: track =>
          val index = remaining.indexWhere(_._1 == track)
          require(index >= 0, s"unexpected track at transition $cid")
          TorV.Track(cid, remaining.remove(index)._2)
      require(remaining.isEmpty, s"missing tracks at transition $cid")
      if cid % 2 == 0 then gate else gate.reverse
    for cid <- 0 until g.numberOfClusters do
      val left = emb.group(cid, LR.Left)
      val right = emb.group(cid, LR.Right)
      require(
        (left ++ right).sorted == g.verticesInCluster(cid).sorted,
        s"invalid vertices in bucket $cid"
      )
      val top = gates.lift(cid - 1).getOrElse(Nil)
      val bottom = gates.lift(cid).getOrElse(Nil)
      if balancedInternal(cid) && bottom.nonEmpty then
        require((left.size - right.size).abs <= 1, s"unbalanced hint in bucket $cid")
      val (before, after) = if cid % 2 == 0 then (left, right) else (right.reverse, left.reverse)
      val order = top ++ before.map(TorV.Vertex(_)) ++ bottom ++ after.map(TorV.Vertex(_))
      val pos = order.zipWithIndex.toMap
      for u <- order; v <- order if u != v do
        hints(orderId(u, v)) = if pos(u) < pos(v) then 1 else 0
      for (u, v, s, t) <- crossingPairs(cid) do
        val lo = pos(u) min pos(v)
        val hi = pos(u) max pos(v)
        def inside(a: TorV) = lo < pos(a) && pos(a) < hi
        hints(crossingId(u, v, s, t)) = if inside(s) != inside(t) then 1 else 0
    end for
    hints.toMap
  end satHints

  def solveSat(
      settings: ORTools.Settings = ORTools.defaults,
      initial: Option[ChainEmbedding] = None
  ) = solveWithHints(settings, initial.map(satHints).getOrElse(Map.empty), fixHints = false)

  private[chunkychains] def solveWithHints(
      settings: ORTools.Settings,
      hints: Map[String, Int],
      fixHints: Boolean
  ) =
    def x(u: TorV, v: TorV) = variable.bin(orderId(u, v))
    def y(u: TorV, v: TorV, s: TorV, t: TorV) = variable.bin(crossingId(u, v, s, t))

    val frags = collection.mutable.ArrayBuffer.empty[SatExpr.InSatModel]
    val ys = collection.mutable.ArrayBuffer.empty[SatExpr.Literal]

    var topGate: Seq[Track] = Nil
    for (cid, btmGate) <- (0 until g.numberOfClusters) zip (tracks :+ Nil) do
      val tvs = topGate.zipWithIndex.map((t, i) => TorV.Track(t.fromCluster, i))
      val mvs = g.verticesInCluster(cid).map(TorV.Vertex(_))
      val bvs = btmGate.zipWithIndex.map((t, i) => TorV.Track(t.fromCluster, i))

      for
        u <- tvs ++ mvs ++ bvs
        v <- tvs ++ mvs ++ bvs if v != u
      do frags += x(u, v) ^ x(v, u)

      for
        u <- tvs ++ mvs ++ bvs
        v <- tvs ++ mvs ++ bvs if v != u
        w <- tvs ++ mvs ++ bvs if w != u && w != v
      do frags += !x(u, v) | !x(v, w) | x(u, w)

      for
        u <- tvs
        v <- mvs ++ bvs
      do frags += x(u, v)

      for
        u <- mvs
        v <- bvs
        w <- bvs if v != w
      do frags += !x(v, u) ^ x(w, u)

      if balancedInternal(cid) && btmGate.nonEmpty then
        val (lb, ub) = mvs.length / 2 -> (mvs.length + 1) / 2
        frags += mvs.map(x(TorV.Track(cid, 0), _)).sumAll <= ub
        frags += mvs.map(x(TorV.Track(cid, 0), _)).sumAll >= lb

      for (u, v, s, t) <- crossingPairs(cid) do
        ys += y(u, v, s, t)
        frags += y(u, v, s, t) | !x(u, s) | !x(s, v) | !x(v, t)
        frags += y(u, v, s, t) | !x(s, u) | !x(u, t) | !x(t, v)
        frags += y(u, v, s, t) | !x(u, t) | !x(t, v) | !x(v, s)
        frags += y(u, v, s, t) | !x(t, u) | !x(u, s) | !x(s, v)
        frags += y(u, v, s, t) | !x(v, s) | !x(s, u) | !x(u, t)
        frags += y(u, v, s, t) | !x(s, v) | !x(v, t) | !x(t, u)
        frags += y(u, v, s, t) | !x(v, t) | !x(t, u) | !x(u, s)
        frags += y(u, v, s, t) | !x(t, v) | !x(v, s) | !x(s, u)
      end for

      topGate = btmGate
    end for

    val objective: SatExpr.InSatObj =
      if ys.isEmpty then SatExpr.IntExpr.Const(0) else ys.toSeq.sumAll
    ORTools
      .solveSat(
        frags.toSeq,
        Some(objective),
        maximize = false,
        settings,
        hints = hints,
        extraParams = p => if fixHints then p.setFixVariablesToTheirHintedValue(true)
      )
      .map: sol =>
        if fixHints then require(sol.toHints == hints, "assignment must cover all model variables")
        sol.objective -> mkEmbedding(sol.allVars.toMap)
  end solveWithHints

  private def mkEmbedding(sol: Map[String, Double]) =
    val buckets = collection.mutable.ArrayBuffer.empty[(IndexedSeq[Int], IndexedSeq[Int])]
    val tracksSorted = collection.mutable.ArrayBuffer.empty[IndexedSeq[Track]]

    for cid <- 0 until g.numberOfClusters do
      val sorted = g.verticesInCluster(cid).sortWith((u, v) => sol(s"xv${u}_v${v}") == 1)

      val btmIdx =
        if cid < tracks.size && tracks(cid).nonEmpty then
          val tmp = sorted.indexWhere(v => sol(s"xt${cid * gateWidth}_v$v") == 1)
          if tmp >= 0 then tmp else sorted.length
        else if cid > 0 && cid < g.numberOfClusters - 1 then sorted.length / 2
        else sorted.length
      if cid % 2 == 0 then buckets += sorted.splitAt(btmIdx)
      else buckets += sorted.reverse.splitAt(sorted.length - btmIdx)

      if cid < tracks.length then
        val tmp = tracks(cid).toIndexedSeq.zipWithIndex
          .sortWith:
            case ((s, i), (t, j)) =>
              sol(s"xt${s.fromCluster * gateWidth + i}_t${t.fromCluster * gateWidth + j}") == 1
        tracksSorted += (if cid % 2 == 0 then tmp else tmp.reverse).map(_._1)
    end for

    buckets.toIndexedSeq match
      case (topL, topR) +: inter :+ (botL, botR) =>
        ChainEmbedding(g, topR ++ topL, botL ++ botR, inter, tracksSorted.toIndexedSeq)
  end mkEmbedding
end Crossings
