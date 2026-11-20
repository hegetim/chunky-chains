// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package optimize

import io.GraphIO

import collection.{BitSet, mutable}
import core.{ClusterGraph, SimpleGraph}, SimpleGraph.*, ILP.*

@main def gv2lp(inPath: os.Path, outPath: os.Path, mipStartMode: String = "none") =
  if !os.isDir(outPath) then sys.error(s"$outPath is not a directory")
  if !os.isDir(inPath) then sys.error(s"$inPath is not a directory")

  for
    dot <- os.list(inPath).filter(_.ext == "gv");
    graph <- GraphIO.safeReadGv(dot).toOption
    binCapacity <- layout.PerfectChain.cMin(graph) to layout.PerfectChain.cMax(graph)
  // binCapacity <- Seq(4, 8, 12) if graph.numberOfVertices > 2 * binCapacity
  do
    // val binSize = Math.sqrt(graph.numberOfVertices / 2.0).toInt max 3
    println:
      s"[SUCCESS] ${dot.baseName}.gv: n=${graph.numberOfVertices} m=${graph.numberOfEdges} c=$binCapacity"
    val taskname = s"${dot.baseName}_c${binCapacity}"
    val ilp = mkChunkyChainIlpMax2(
      graph,
      binCapacity,
      useSecondaryObjective = false,
      useSymmetryConstraints = false
    )
    os.write(outPath / s"$taskname.lp", ilp)
    os.write(outPath / s"$taskname.ord", branchPrio(taskname, graph, binCapacity))
    if mipStartMode != "none" then
      val cg = Algos.arrangeHeur(graph, binCapacity, mipStartMode)
      os.write(outPath / s"$taskname.mst", mipStart(taskname, cg, binCapacity))
  end for
end gv2lp

object ILP:
  def x(i: Int, v: Vertex) = s"x${i}_${v.id}"
  def y(e: Edge) = s"y${e.from}_${e.to}"
  def z(e: Edge) = s"z${e.from}_${e.to}"
  def yj(j: Int, e: Edge) = s"y${j}_${e.from}_${e.to}"

  def lpHeader(g: SimpleGraph, c: Int): String =
    s"\\ n=${g.numberOfVertices}, m=${g.numberOfEdges}, c=$c"

  def lpHeader(g: SimpleGraph, c: Int, vc: BitSet): String =
    s"${lpHeader(g, c)}, vc=${vc.size}"

  def binBound(g: SimpleGraph, c: Int) = (3 * g.numberOfVertices) / (2 * c)

  def binExclusivity(g: SimpleGraph, lambda: Int) = g.vertices.map: v =>
    (0 until lambda).map(x(_, v)).mkString(" ", " + ", " = 1")

  def binCapacity(g: SimpleGraph, c: Int, lambda: Int) = (0 until lambda).map: i =>
    g.vertices.map(x(i, _)).mkString(" ", " + ", s" <= $c")

  def breakSymmetries(g: SimpleGraph, c: Int) =
    val tau = (g.numberOfVertices + c - 1) / c
    for i <- 0 until tau
    yield g.vertices.map(x(i, _)).mkString(" ", " + ", s" >= 1")

  // ********************
  // *     classic      *
  // ********************

  def mkChunkyChainIlp(g: SimpleGraph, c: Int) =
    val lambda = binBound(g, c)
    val b1 = binExclusivity(g, lambda)
    val b2 = binCapacity(g, c, lambda)
    val le = for
      e @ Edge(from, to) <- g.edges
      i <- 0 until lambda
      j <- i + 2 until lambda
      le <- Seq(
        s" ${x(i, g(from))} + ${x(j, g(to))} - ${y(e)} <= 1",
        s" ${x(i, g(to))} + ${x(j, g(from))} - ${y(e)} <= 1"
      )
    yield le
    val sym = breakSymmetries(g, c)
    val xs = (0 until lambda).flatMap(i => g.vertices.map(x(i, _)))
    s"""${lpHeader(g, c)}
      |Minimize
      | ${g.edges.map(y).mkString(" + ")}
      |Subject To
      |${(b1 ++ b2 ++ le ++ sym).mkString("\n")}
      |Binary\n ${xs.mkString(" ")}
      |End""".stripMargin
  end mkChunkyChainIlp

  // ********************
  // *      index       *
  // ********************

  def mkChunkyChainIlpIndex(g: SimpleGraph, c: Int) =
    val lambda = binBound(g, c)
    val b1 = binExclusivity(g, lambda)
    val b2 = binCapacity(g, c, lambda)
    val duv = g.edges.flatMap: e =>
      Seq(
        (0 until lambda)
          .map(j => s"${j + 1} ${x(j, g(e.from))} - ${j + 1} ${x(j, g(e.to))}")
          .mkString(" ", " + ", s" - ${z(e)} <= 0"),
        (0 until lambda)
          .map(j => s"${j + 1} ${x(j, g(e.to))} - ${j + 1} ${x(j, g(e.from))}")
          .mkString(" ", " + ", s" - ${z(e)} <= 0")
      )
    val le = g.edges.map(e => s"${z(e)} - $lambda ${y(e)} <= 1")
    val sym = breakSymmetries(g, c)
    val xs = (0 until lambda).flatMap(i => g.vertices.map(x(i, _)))
    val ys = g.edges.map(y)
    s"""${lpHeader(g, c)}
      |Minimize
      | ${g.edges.map(y).mkString(" + ")}
      |Subject To
      |${(b1 ++ b2 ++ duv ++ le ++ sym).mkString("\n")}
      |Binary\n ${(xs ++ ys).mkString(" ")}
      |End""".stripMargin
  end mkChunkyChainIlpIndex

  // ********************
  // * maximizing (old) *
  // ********************

  def mkChunkyChainIlpMax(g: SimpleGraph, c: Int) =
    val lambda = binBound(g, c)
    val b1 = binExclusivity(g, lambda)
    val b2 = binCapacity(g, c, lambda)
    val e0 = for
      e @ Edge(from, to) <- g.edges
      se <- Seq(
        s" ${x(0, g(from))} - ${x(0, g(to))} + ${yj(0, e)} <= 1",
        s" ${x(0, g(to))} - ${x(0, g(from))} + ${yj(0, e)} <= 1"
      )
    yield se
    val ey = for
      e @ Edge(from, to) <- g.edges
      i <- 1 until lambda
      se <- Seq(
        s" ${x(i, g(from))} - ${x(i, g(to))} + ${yj(0, e)} <= 1",
        s" ${x(i, g(to))} - ${x(i, g(from))} + ${yj(0, e)} <= 1",
        s" ${x(i - 1, g(from))} - ${x(i, g(to))} + ${yj(1, e)} <= 1",
        s" ${x(i, g(to))} - ${x(i - 1, g(from))} + ${yj(1, e)} <= 1",
        s" ${x(i, g(from))} - ${x(i - 1, g(to))} + ${yj(2, e)} <= 1",
        s" ${x(i - 1, g(to))} - ${x(i, g(from))} + ${yj(2, e)} <= 1"
      )
    yield se
    val sym = breakSymmetries(g, c)
    val xs = (0 until lambda).flatMap(i => g.vertices.map(x(i, _)))
    s"""${lpHeader(g, c)}
      |Maximize
      |${g.edges.flatMap(e => (0 to 2).map(yj(_, e))).mkString(" ", " + ", "")}
      |Subject To
      |${(b1 ++ b2 ++ e0 ++ ey ++ sym).mkString("\n")}
      |Binary\n ${xs.mkString(" ")}
      |End""".stripMargin
  end mkChunkyChainIlpMax

  // ********************
  // * maximizing (new) *
  // ********************

  def mkChunkyChainIlpMax2(
      g: SimpleGraph,
      c: Int,
      useSymmetryConstraints: Boolean,
      useSecondaryObjective: Boolean
  ) =
    val lambda = binBound(g, c)
    val b1 = binExclusivity(g, lambda)
    val b2 = binCapacity(g, c, lambda)
    val (yu = yu, yv = yv) =
      shortEdgeConstraints(g, lambda, useSecondaryObjective)
    val sym =
      if useSymmetryConstraints then breakSymmetries(g, c) else List.empty
    val xs = for v <- g.vertices; i <- 0 until lambda yield x(i, v)
    val obj = for e <- g.edges; i <- 0 until lambda yield yj(i, e)
    s"""${lpHeader(g, c)}
      |Maximize
      |${obj.mkString(" ", " + ", "")}
      |Subject To
      |${(b1 ++ b2 ++ yu ++ yv ++ sym).mkString("\n")}
      |Binary\n ${xs.mkString(" ")}
      |End""".stripMargin
  end mkChunkyChainIlpMax2

  def shortEdgeConstraints(g: SimpleGraph, lambda: Int, sndObj: Boolean) =
    val s =
      if sndObj then (g.numberOfEdges + 2.0) / (g.numberOfEdges + 1.0)
      else 1
    val yu = for e <- g.edges; i <- 0 until lambda
    yield s" ${yj(i, e)} - $s ${x(i, g(e.from))} <= 0"
    val yv = for
      e <- g.edges
      y0 = s" ${yj(0, e)} - $s ${x(0, g(e.to))} - ${x(1, g(e.to))} <= 0"
      yi = (1 until lambda - 1).map: j =>
        s" ${yj(j, e)} - ${x(j - 1, g(e.to))} - $s ${x(j, g(e.to))} - ${x(j + 1, g(e.to))} <= 0"
      yl =
        s" ${yj(lambda - 1, e)} - ${x(lambda - 2, g(e.to))} - $s ${x(lambda - 1, g(e.to))} <= 0"
      res <- y0 +: yi :+ yl
    yield res
    (yu = yu, yv = yv)
  end shortEdgeConstraints

  def branchPrio(filename: String, g: SimpleGraph, c: Int) =
    val lambda = binBound(g, c)
    val lines = for v <- g.vertices; i <- 0 until lambda
    yield s"${x(i, v)} ${v.degree}"
    lines.mkString(s"# Branch Priority File $filename\n", "\n", "")

  def mipStart(filename: String, g: ClusterGraph, c: Int) =
    val lambda = binBound(g.asSimple, c)
    val (intra, inter, _) = g.edgeRating
    val xLines = for v <- g.vertices; i <- 0 until lambda
    yield s"${x(i, v)} ${if g.cluster(v.id) == i then 1 else 0}"
    val yLines = for e <- g.edges; j <- 0 until lambda
    yield s"${yj(j, e)} ${if g.cluster(e.from) == j && g.isShortEdge(e) then 1 else 0}"
    (xLines ++ yLines).mkString(s"# MIP start $filename obj=${intra + inter}\n", "\n", "")

  // ********************
  // * vertex cover ilp *
  // ********************

  def mkChunkyChainIlpVC(
      g: SimpleGraph,
      c: Int,
      // useSymmetryConstraints: Boolean,
      useSecondaryObjective: Boolean
  ) =
    val lambda = binBound(g, c)
    val (mdg, gic) = maximumDegreeGreedy(g) -> greedyIndependentCover(g)
    val vc = if gic.size < mdg.size then gic else mdg
    val b1c = for v <- g.vertices if vc(v.id)
    yield (0 until lambda).map(x(_, v)).mkString(" ", " + ", " = 1")
    val b1i = for v <- g.vertices if !vc(v.id)
    yield ((0 until lambda).map(x(_, v)) :+ s"x_r_${v.id}")
      .mkString(" ", " + ", " = 1")
    val b2 = binCapacity(g, c, lambda)
    val (yu = yu, yv = yv) =
      shortEdgeConstraints(g, lambda, useSecondaryObjective)
    val vi = for
      v <- g.vertices if !vc(v.id)
      v0 = v.neighbors
        .map(w => s"${x(0, g(w))} + ${x(1, g(w))}")
        .mkString(" ", " + ", s" - ${x(0, v)} >= 0")
      vi = (1 until lambda - 1).map: j =>
        v.neighbors
          .map(w => s"${x(j - 1, g(w))} + ${x(j, g(w))} + ${x(j + 1, g(w))}")
          .mkString(" ", " + ", s" - ${x(j, v)} >= 0")
      vl = v.neighbors
        .map(w => s"${x(lambda - 1, g(w))} + ${x(lambda, g(w))}")
        .mkString(" ", " + ", s" - ${x(lambda, v)} >= 0")
      res <- v0 +: vi :+ vl
    yield res
    val xs = for v <- g.vertices; i <- 0 until lambda yield x(i, v)
    val obj = for e <- g.edges; i <- 0 until lambda yield yj(i, e)
    s"""${lpHeader(g, c, vc)}
      |Maximize
      |${obj.mkString(" ", " + ", "")}
      |Subject To
      |${(b1c ++ b1i ++ b2 ++ yu ++ yv ++ vi).mkString("\n")}
      |Binary\n ${xs.mkString(" ")}
      |End""".stripMargin
  end mkChunkyChainIlpVC

  def greedyIndependentCover(g: SimpleGraph) =
    val cover = mutable.BitSet.empty
    val covered = mutable.BitSet.empty
    val deleted = mutable.BitSet.empty
    val degrees = g.vertices.map(_.neighbors.size).toArray

    while covered.size < g.numberOfVertices do
      var i = -1
      var min = Integer.MAX_VALUE
      for j <- 0 until g.numberOfVertices if !deleted(j) && degrees(j) <= min do
        min = degrees(j)
        i = j

      for v <- g(i).neighbors if !deleted(v) do cover += v
      for u <- g(i).neighbors :+ i if !deleted(u) do
        for v <- g(u).neighbors if !deleted(v) do
          degrees(v) -= 1
          covered += v
      for u <- g(i).neighbors :+ i do deleted += u
    end while
    cover.toImmutable
  end greedyIndependentCover

  def maximumDegreeGreedy(g: SimpleGraph) =
    val cover = mutable.BitSet.empty
    val covered = mutable.BitSet.empty
    val deleted = mutable.BitSet.empty
    val degrees = g.vertices.map(_.neighbors.size).toArray

    while covered.size < g.numberOfVertices do
      var i = -1
      var max = -1
      for j <- 0 until g.numberOfVertices if !deleted(j) && degrees(j) > max do
        max = degrees(j)
        i = j

      deleted += i
      cover += i
      covered += i
      for u <- g(i).neighbors if !deleted(u) do
        degrees(u) -= 1
        covered += u
    end while
    cover.toImmutable
  end maximumDegreeGreedy
end ILP
