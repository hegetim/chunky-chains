// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import io.GraphIO
import core.{ClusterGraph, SimpleGraph}
import layout.*
import draw.{Drawing, PearlChainStyles, SvgUtils}
import chunkychains.optimize.{BucketIntegrity, Bucketwidth, Crossings, OptimizationResult, ORTools}
import scala.concurrent.duration.Duration

private val seed = 0x99c0ffee

object Algos:
  def arrangeHeur(simpleGraph: SimpleGraph, c: Int, mode: String) =
    simpleGraph.assertNonEmpty
    val order = mode match
      case "bfs"   => OrderedCC.bfsOrder(simpleGraph)
      case "pca"   => OrderedCC.pcaOrder(simpleGraph)
      case "cmk"   => CuthillMcKee.bruteForceStart(simpleGraph).order
      case "nchc"  => NodeCentroidHillClimbing(simpleGraph).run().order
      case "bfs*"  => Adaptive.useBFS(simpleGraph, c, seed).ccOrder()
      case "pca*"  => Adaptive.usePCA(simpleGraph, c, seed).ccOrder()
      case "cmk*"  => Adaptive.useCMK(simpleGraph, c, seed).ccOrder()
      case "nchc*" => Adaptive.useNCHC(simpleGraph, c, seed).ccOrder()
      case "safe"  => Adaptive.safeStartNCHC(simpleGraph, c, seed).safeStart()
    val (binSizes = binSizes) = OrderedCC(simpleGraph, c, order)
    val buckets = OrderedCC.mkBuckets(order, binSizes)
    ClusterGraph.fromBuckets(simpleGraph, buckets.wrap)
  end arrangeHeur

  def embed(in: GraphIO.ProtoGraph, confluent: Boolean, useCccm: Boolean, useMaxInner: Boolean) =
    in.simpleGraph.assertUndirected
    val c = in.graphAttributes.bucketCapacity
    val (buckets = buckets) = OrderedCC.refineClustering(in.clusterGraph, c, seed)
    val (graph = cg, longEdges = long) = ClusterGraph.stripLongEdges:
      ClusterGraph.fromBuckets(in.simpleGraph, buckets.wrap)
    val cgi =
      val heur = ImproveClusters(cg).run()
      (if useMaxInner then
         Bucketwidth.maxInner(cg, c, dense = true, withTimeLimit).asOption.map(_.cg)
       else None)
        .fold(heur)(mi => if mi.edgeRating.intra > heur.edgeRating.intra then mi else heur)
      // Bucketwidth.maxInner(cg, c, true, withTimeLimit).getOrElseError.cg
    val tracks =
      if confluent then ConfluentLayout.mkTracks(cgi) else ConfluentLayout.pseudoTracks(cgi)
    (if useCccm then
       Crossings(cgi, tracks, balance = true).solveSat(withTimeLimit).getOrElseError._2
     else ConGreedy(cgi).mkEmbedding)
      .copy(longEdges = long)
  end embed
end Algos

private def timed[R](f: => R): (R, Double) =
  val start = System.nanoTime()
  val res = f
  res -> (System.nanoTime() - start) / 1e9

private val cpsatSettings = """log_search_progress: true
  |log_subsolver_statistics: false
  |symmetry_level: 4
  |optimize_with_core: true""".stripMargin

private val withTimeLimit = ORTools.defaults.copy(
  numThreads = 8,
  timeLimit = Duration("15m")
)

@main def pipeline(path: os.Path, out: os.Path) =
  println(s"Next instance: ${path.baseName}")
  val (in, iotime) = timed(GraphIO.readGv(path))
  val ((cg0, c), bwtime) = timed(Bucketwidth.binSearchSat(in.simpleGraph, withTimeLimit).get)
  val m0 = cg0.edgeRating.inter
  val (cg1, occtime) = timed:
    val (buckets = buckets) = OrderedCC.refineClustering(cg0, c, seed)
    ClusterGraph.fromBuckets(in.simpleGraph, buckets.wrap)
  val m1 = cg1.edgeRating.inter
  val (cg2, ictime) = timed(ImproveClusters(cg1).run())
  val m2 = cg2.edgeRating.inter
  val (cg3, inntime) = timed:
    Bucketwidth.maxInner(cg2, c, dense = false, withTimeLimit).asOption.map(_.cg)
  val m3 = cg3.fold(-1)(_.edgeRating.inter)
  val cg = cg3.filter(_.edgeRating.inter <= m2).getOrElse(cg2)
  // val (tracks, trtime) = timed(ConfluentLayout.mkTracks(cg))
  val (((crx, emb), crxBound), cxtime) = timed:
    Crossings(cg, ConfluentLayout.pseudoTracks(cg), balance = false)
      .solveSat(withTimeLimit.copy(timeLimit = Duration("30m"))) match
      case OptimizationResult.Optimal(t)     => t -> t._1
      case OptimizationResult.Feasible(t, b) => t -> b
      case OptimizationResult.Infeasible     => sys.error("INFEASIBLE")
      case OptimizationResult.Unknown        => sys.error("UNKNOWN")
      case OptimizationResult.Error(msg)     => sys.error(msg)
  val (svg, drawtime) = timed:
    val draw = Drawing.withDefaults(
      _.copy(useConfluentEdges = true, useSafeGeo = false),
      PearlChainStyles.attrsLight(_, in.vertexAttributes, in.edgeAttributes)
      //   PearlChainStyles.defaultLight
    )
    draw(emb, in.vertexLabels).mkSvg
  val (_, oitime) = timed:
    os.write.over(out, s"<!doctype html>\n${SvgUtils.wrapHtml(svg, out.baseName)}")
  val (n, m) = in.simpleGraph.numberOfVertices -> in.simpleGraph.numberOfEdges
  // println:
  //   "####;filename;n;m;bw;m0;m1;m2;m3;#tracks;#crx;crx_bnd;t_read;t_bw;t_occ;t_ic;t_inn;t_tr;t_cx;t_svg;t_write"
  // println:
  //   s">>>>;${path.baseName};$n;$m;$c;$m0;$m1;$m2;$m3;${tracks.map(_.size).sum};${crx.toInt};${crxBound};$iotime;$bwtime;$occtime;$ictime;$inntime;$trtime;$cxtime;$drawtime;$oitime"

  println:
    "####;filename;n;m;bw;m0;m1;m2;m3;#crx;crx_bnd;t_read;t_bw;t_occ;t_ic;t_inn;t_cx;t_svg;t_write"
  println:
    s">>>>;${path.baseName};$n;$m;$c;$m0;$m1;$m2;$m3;${crx.toInt};${crxBound};$iotime;$bwtime;$occtime;$ictime;$inntime;$cxtime;$drawtime;$oitime"
end pipeline

@main def orderedBucketIntegrity(mode: String, path: os.Path, c: Int, out: os.Path) =
  val in = GraphIO.readGv(path)
  val cg = Algos.arrangeHeur(in.simpleGraph, c, mode)
  in.graphAttributes += "bucketCap" -> c.toString
  val dot = GraphIO.writeGv(cg, in.vertexAttributes, in.edgeAttributes, in.graphAttributes)
  os.write.over(out, dot)

@main def milpBucketIntegrity(path: os.Path, c: Int, out: os.Path, solver: Int) =
  val in = GraphIO.readGv(path)
  val cg =
    BucketIntegrity.milp(in.simpleGraph, c, ORTools.MilpSolver.fromOrdinal(solver)).getOrElseError
  in.graphAttributes += "bucketCap" -> c.toString
  val dot = GraphIO.writeGv(cg, in.vertexAttributes, in.edgeAttributes, in.graphAttributes)
  os.write.over(out, dot)

@main def satBucketIntegrity(path: os.Path, c: Int, dense: Boolean, out: os.Path) =
  val in = GraphIO.readGv(path)
  val settings = ORTools.defaults.copy(numThreads = 8, timeLimit = Duration("1h"))
  val cg = BucketIntegrity.sat(in.simpleGraph, c, dense, settings).getOrElseError
  in.graphAttributes += "bucketCap" -> c.toString
  val dot = GraphIO.writeGv(cg, in.vertexAttributes, in.edgeAttributes, in.graphAttributes)
  os.write.over(out, dot)

@main def bucketIntegrityExperiment(path: os.Path) =
  val in = GraphIO.readGv(path)
  val settings = ORTools.defaults.copy(numThreads = 8, timeLimit = Duration("1h"))
  for c <- Seq(4, 8, 12) do
    val start = System.nanoTime()
    val res = BucketIntegrity.sat(in.simpleGraph, c, dense = false, settings) match
      case $ @ OptimizationResult.Optimal(t)             => s"${$.status};${t.edgeRating.long};0.0"
      case $ @ OptimizationResult.Feasible(t, bestBound) =>
        val (m, l) = (t.numberOfEdges, t.edgeRating.long)
        s"${$.status};$l;${(bestBound - m + l).toDouble / m}"
      case $ @ OptimizationResult.Infeasible => s"${$.status};-1;NaN"
      case $ @ OptimizationResult.Unknown    => s"${$.status};-1;NaN"
      case $ @ OptimizationResult.Error(_)   => s"${$.status};-1;NaN"
    val time = (System.nanoTime() - start) / 1e9
    println(s"${path.baseName};$c;$res;$time")
  end for
end bucketIntegrityExperiment

@main def branchingBucketWidth(path: os.Path, out: os.Path) =
  val in = GraphIO.readGv(path)
  val (c = c, clustering = clustering) = PerfectChain.binSearchMinC(in.simpleGraph)
  val cg = ClusterGraph.fromBuckets(in.simpleGraph, clustering.wrap)
  in.graphAttributes += "bucketCap" -> c.toString
  val dot = GraphIO.writeGv(cg, in.vertexAttributes, in.edgeAttributes, in.graphAttributes)
  os.write.over(out, dot)

@main def milpBucketWidth(path: os.Path, out: os.Path) =
  val in = GraphIO.readGv(path)
  val settings = ORTools.defaults.copy(timeLimit = Duration("2h")) // .copy(numThreads = 6)
  val res = Bucketwidth.milp(in.simpleGraph, settings, ORTools.MilpSolver.`CP-SAT`) match
    case OptimizationResult.Optimal(res @ (_, c)) =>
      println(s">>>> '${path.baseName}' OPTIMAL c=$c")
      Some(res)
    case OptimizationResult.Feasible(res @ (_, c), bnd) =>
      println(s">>>> '${path.baseName}' TIME_LIMIT c=$c bnd=$bnd")
      Some(res)
    case OptimizationResult.Infeasible =>
      println(s">>>> '${path.baseName}' INFEASIBLE")
      None
    case OptimizationResult.Unknown =>
      println(s">>>> '${path.baseName}' UNKNOWN")
      None
    case OptimizationResult.Error(msg) =>
      println(s">>>> '${path.baseName}' ERROR $msg")
      None
  for (cg, c) <- res do
    in.graphAttributes += "bucketCap" -> c.toString
    val dot = GraphIO.writeGv(cg, in.vertexAttributes, in.edgeAttributes, in.graphAttributes)
    os.write.over(out, dot)
end milpBucketWidth

@main def satBucketWidth(path: os.Path, out: os.Path) =
  val in = GraphIO.readGv(path)
  for (cg, c) <- Bucketwidth.binSearchSat(in.simpleGraph) do
    in.graphAttributes += "bucketCap" -> c.toString
    val dot = GraphIO.writeGv(cg, in.vertexAttributes, in.edgeAttributes, in.graphAttributes)
    os.write.over(out, dot)

@main def satMaxInner(path: os.Path, dense: Boolean, out: os.Path) =
  val in = GraphIO.readGv(path)
  val c = in.graphAttributes.bucketCapacity
  val (res1, bstime) = timed(Bucketwidth.binSearchMaxInner(in.clusterGraph, c))
  val (res2, mstime) = timed(Bucketwidth.maxInner(in.clusterGraph, c, dense, withTimeLimit))
  println(s"Max-Sat ${res2.status}")
  println(s"bin-search: ${bstime}s\nmax-sat: ${mstime}s")
  for (cg, _) <- res1 orElse res2.asOption do
    val dot = GraphIO.writeGv(cg, in.vertexAttributes, in.edgeAttributes, in.graphAttributes)
    os.write.over(out, dot)
  end for
end satMaxInner

@main def drawPearlChainFromFile(file: os.Path, out: os.Path, safeGeo: Boolean) =
  val in = GraphIO.readGv(file)
  val emb = Algos.embed(in, confluent = false, useCccm = false, useMaxInner = false)
  val styles = PearlChainStyles.attrsLight(_, in.vertexAttributes, in.edgeAttributes)
  val svg =
    Drawing.withDefaults(_.copy(useSafeGeo = safeGeo), styles)(emb, in.vertexLabels).mkSvg
  os.write.over(out, s"<!doctype html>\n${SvgUtils.wrapHtml(svg, file.baseName)}")

@main def drawWithDefaultStyle(file: os.Path, out: os.Path, exactCccm: Boolean, safeGeo: Boolean) =
  val in = GraphIO.readGv(file)
  val emb = Algos.embed(in, confluent = false, useCccm = exactCccm, useMaxInner = false)
  val svg = Drawing
    .withDefaults(_.copy(useSafeGeo = safeGeo), PearlChainStyles.defaultLight)(emb, in.vertexLabels)
    .mkSvg
  os.write.over(out, s"<!doctype html>\n${SvgUtils.wrapHtml(svg, file.baseName)}")
end drawWithDefaultStyle

@main def drawConfluent(
    file: os.Path,
    out: os.Path,
    exactCccm: Boolean,
    safeGeo: Boolean,
    maxInner: Boolean,
    useDefaultStyle: Boolean
) =
  val in = GraphIO.readGv(file)
  val emb = Algos.embed(in, confluent = true, useCccm = exactCccm, useMaxInner = maxInner)
  val style =
    if useDefaultStyle then PearlChainStyles.defaultLight
    else PearlChainStyles.attrsLight(_, in.vertexAttributes, in.edgeAttributes)
  val svg = Drawing
    .withDefaults(_.copy(useSafeGeo = safeGeo, useConfluentEdges = true), style)(
      emb,
      in.vertexLabels
    )
    .mkSvg
  os.write.over(out, s"<!doctype html>\n${SvgUtils.wrapHtml(svg, file.baseName)}")
end drawConfluent
