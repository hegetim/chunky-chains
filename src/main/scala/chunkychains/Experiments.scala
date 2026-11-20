// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import io.GraphIO
import core.SimpleGraph
import layout.*
import MatrixTools.largestEntry

import collection.mutable

private def mkResultLine(
    filename: String,
    graph: SimpleGraph,
    mode: String,
    runtime: Double,
    binSize: Int,
    obj: Double,
    order: IndexedSeq[Int],
    binSizes: IndexedSeq[Int]
) =
  var i = 0
  val bins = (for size <- binSizes yield
    i += size
    order.slice(i - size, i).mkString(",")
  ).mkString("|")
  s"$filename;${graph.numberOfVertices};${graph.numberOfEdges};$mode;$binSize;$runtime;$obj;$bins"
end mkResultLine

@main def heuristic(inPath: os.Path) =
  if !os.isDir(inPath) then sys.error(s"$inPath is not a directory")

  val seed = 0x99c0ffee
  val results = mutable.ArrayBuffer("file;n;m;mode;c;runtime;obj;bins")

  for
    dot <- os.list(inPath).filter(_.ext == "gv")
    graph <- GraphIO.safeReadGv(dot).toOption
    name = dot.baseName
    _ = println(s"[SUCCESS] ${name}.gv: n=${graph.numberOfVertices} m=${graph.numberOfEdges}")
    // binCap = Math.sqrt(graph.numberOfVertices / 2.0).toInt max 3
    // binCap <- PerfectChain.cMin(graph) to PerfectChain.cMax(graph)
    // depthLimit = graph.numberOfEdges / 10
    binCap <- Seq(4, 8, 12)
    // binCap <- 15 to 20
    (mode, mkOrder) <- Seq(
      // "bfs" -> (() => OrderedCC.bfsOrder(graph)),
      "pca" -> (() => OrderedCC.pcaOrder(graph)),
      "cmk" -> (() => CuthillMcKee.bruteForceStart(graph).order),
      "nchc" -> (() => NodeCentroidHillClimbing(graph).run().order),
      // "bfs*" -> (() => Adaptive.useBFS(graph, binCap, seed).ccOrder(depthLimit)),
      "pca*" -> (() => Adaptive.usePCA(graph, binCap, seed).ccOrder()),
      "cmk*" -> (() => Adaptive.useCMK(graph, binCap, seed).ccOrder()),
      "nchc*" -> (() => Adaptive.useNCHC(graph, binCap, seed).ccOrder())
    )
  do
    println(s"--> c=$binCap $mode")
    val ((objVal = obj), time) = timeIt(OrderedCC(graph, binCap, mkOrder()))
    results += mkResultLine(name, graph, mode, time, binCap, obj, IndexedSeq(), IndexedSeq())
  end for

  os.write.over(os.pwd / s"${inPath.baseName}_heuristic.csv", results.mkString("\n"))
end heuristic

@main def debugNchc(inDir: os.Path) =
  if !os.isDir(inDir) then sys.error(s"$inDir is not a directory")
  val results = mutable.ArrayBuffer("file;n;m;runtime;bw")
  for
    dot <- os.list(inDir).filter(_.ext == "gv")
    graph <- GraphIO.safeReadGv(dot).toOption
    name = dot.baseName
    _ = println(s"[SUCCESS] ${name}.gv: n=${graph.numberOfVertices} m=${graph.numberOfEdges}")
  do
    val (order, runtime) = timeIt(NodeCentroidHillClimbing(graph).run().order)
    val bw = SimpleGraph.bandwidth(graph, order)
    results += s"$name;${graph.numberOfVertices};${graph.numberOfEdges};$runtime;$bw"
  os.write.over(os.pwd / s"${inDir.baseName}_debug_nchc.csv", results.mkString("\n"))
end debugNchc

@main def graphBasics(inPath: os.Path) =
  if !os.isDir(inPath) then sys.error(s"$inPath is not a directory")

  val results = mutable.ArrayBuffer("file;n;m;c;max-deg;diam;intra;inter;long")

  for dot <- os.list(inPath).filter(_.ext == "gv") do
    val in = GraphIO.readGv(dot)
    val (name, n, m) = (dot.baseName, in.simpleGraph.numberOfVertices, in.simpleGraph.numberOfEdges)
    val maxDeg = in.simpleGraph.vertices.map(_.degree).max
    val diam =
      val pseudoWeighted = MatrixTools.withUnitWeights(in.simpleGraph, 1.0)
      MatrixTools.floydWarshallApsp(n, pseudoWeighted).largestEntry.value.toInt
    val c = in.graphAttributes.bucketCapacity
    val (intra, inter, long) = if c > 0 then in.clusterGraph.edgeRating else (-1, -1, -1)
    results += s"$name;$n;$m;$c;$maxDeg;$diam;$intra;$inter;$long"
  end for

  os.write.over(os.pwd / s"${inPath.baseName}_basics.csv", results.mkString("\n"))
end graphBasics
