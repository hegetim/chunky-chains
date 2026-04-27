package chunkychains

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
    depthLimit = -1
    binCap <- Seq(4, 8, 12)
    (mode, mkOrder) <- Seq(
      // "bfs" -> (() => OrderedCC.bfsOrder(graph)),
      "pca" -> (() => OrderedCC.pcaOrder(graph)),
      "cmk" -> (() => CuthillMcKee.bruteForceStart(graph).order),
      "nchc" -> (() => NodeCentroidHillClimbing(graph).run().order),
      // "bfs*" -> (() => Adaptive.useBFS(graph, binCap, seed).ccOrder(depthLimit)),
      "pca*" -> (() => Adaptive.usePCA(graph, binCap, seed).ccOrder(depthLimit)),
      "cmk*" -> (() => Adaptive.useCMK(graph, binCap, seed).ccOrder(depthLimit)),
      "nchc*" -> (() => Adaptive.useNCHC(graph, binCap, seed).ccOrder(depthLimit))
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

@main def adaptiveNchc(in: os.Path) =
  val g = GraphIO.safeReadGv(in).get
  val res = Adaptive.useNCHC(g, 4, 0x99c0ffee).ccOrder()
  println(res)

@main def graphBasics(inPath: os.Path) =
  if !os.isDir(inPath) then sys.error(s"$inPath is not a directory")

  val results = mutable.ArrayBuffer("file;n;m;max-deg;diam")

  for
    dot <- os.list(inPath).filter(_.ext == "gv")
    graph <- GraphIO.safeReadGv(dot).toOption
  do
    val (name, n, m) = (dot.baseName, graph.numberOfVertices, graph.numberOfEdges)
    val maxDeg = graph.vertices.map(_.degree).max
    val diam =
      val pseudoWeighted = MatrixTools.withUnitWeights(graph, 1.0)
      MatrixTools.floydWarshallApsp(graph.numberOfVertices, pseudoWeighted).largestEntry.value.toInt
    results += s"$name;$n;$m;$maxDeg;$diam"
  end for

  os.write.over(os.pwd / s"${inPath.baseName}_basics.csv", results.mkString("\n"))
end graphBasics
