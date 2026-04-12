package chunkychains
package layout

import org.apache.commons.math3.stat.correlation.Covariance
import org.apache.commons.math3.linear.*

import collection.immutable.ArraySeq
import collection.mutable

import core.{SimpleGraph, ClusterGraph}, SimpleGraph.*, OrderedCC.*, MatrixTools.*

@main def orderedCCTest(gmlPath: os.Path) =
  val graph = GraphIO.safeReadGv(gmlPath).get
  val bfso = bfsOrder(graph)
  println(s"bfs bw=${bandwidth(graph, bfso)}")

  val pcao = pcaOrder(graph)
  println(s"pca bw=${bandwidth(graph, pcao)}")

  val (order = cmo, bandwidth = cmb) = CuthillMcKee.bruteForceStart(graph)
  println(s"cm bw=$cmb")

  val (order = nchco, bw = nchcbw) = NodeCentroidHillClimbing(graph).run()
  println(s"nchc bw=$nchcbw")

  println(s"\nn=${graph.numberOfVertices} m=${graph.numberOfEdges}")
  for c <- PerfectChain.cMin(graph) to PerfectChain.cMax(graph) do
    println(s"c=$c bfs:  ${OrderedCC(graph, c, bfso).objVal}")
    println(s"c=$c pca:  ${OrderedCC(graph, c, pcao).objVal}")
    println(s"c=$c cmk:  ${OrderedCC(graph, c, cmo).objVal}")
    println(s"c=$c nchc: ${OrderedCC(graph, c, nchco).objVal}")

end orderedCCTest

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

  val results = mutable.ArrayBuffer("file;n;m;mode;c;runtime;obj;bins")

  for
    gml <- os.list(inPath).filter(_.ext == "gml");
    graph <- GraphIO.safeReadGv(gml).toOption
    name = gml.baseName
    _ =
      println:
        s"[SUCCESS] ${gml.baseName}.gml: n=${graph.numberOfVertices} m=${graph.numberOfEdges}"
    (mode, (ord, t1)) <- Seq(
      "bfs" -> timeIt(bfsOrder(graph)),
      "pca" -> timeIt(pcaOrder(graph)),
      "cm" -> timeIt(CuthillMcKee.bruteForceStart(graph).order),
      "nchc" -> timeIt(
        NodeCentroidHillClimbing(graph).run().order.toIndexedSeq
      ),
      "adapt" -> (IndexedSeq.empty[Int] -> 0.0)
    )
    // binSize = Math.sqrt(graph.numberOfVertices / 2.0).toInt max 3
    binSize <- PerfectChain.cMin(graph) to PerfectChain.cMax(graph)
  do
    val (order, t2) =
      if ord.isEmpty then timeIt(Adaptive.useNCHC(graph, binSize, 0x99c0ffee).ccOrder())
      else ord -> 0.0
    val ((objVal = obj, binSizes = bins), t3) =
      timeIt(OrderedCC(graph, binSize, order))
    val time = t1 + t2 + t3
    results += mkResultLine(name, graph, mode, time, binSize, obj, order, bins)
  end for

  os.write.over(
    os.pwd / s"${inPath.baseName}_heuristic.csv",
    results.mkString("\n")
  )
end heuristic

object OrderedCC:
  def apply(g: SimpleGraph, c: Int, vs: IndexedSeq[Int]) =
    val M = AdjacencyMatrix(g)
    val S = Array.fill(g.numberOfVertices, c)(0.0) // weighted #short-edges
    val B = Array.fill(g.numberOfVertices, c)(-1) // back links
    val l = (g.numberOfEdges + 2.0) / (g.numberOfEdges + 1.0)
    for i <- 0 until g.numberOfVertices do
      var mu0 = 0.0 // weighted number of intra-cluster edges
      for t <- 0 until c if i - t >= 0 do
        mu0 = mu0 + l * (
          for j <- i - t + 1 to i if M(vs(i - t), vs(j)) yield 1
        ).sum
        var (best, link) = (mu0, -1)
        var mu1 = 0.0 // number of length-1-edges
        for s <- 0 until c if i - t - s > 0 do
          mu1 = mu1 + (
            for j <- i - t to i if M(vs(i - t - s - 1), vs(j)) yield 1
          ).sum
          val next = S(i - t - 1)(s) + mu0 + mu1
          if next >= best then
            best = next
            link = s
        S(i)(t) = best
        B(i)(t) = link
      end for
    end for

    // println(S.map(_.mkString(", ")).mkString("\n"))
    val (res, k0) = S(g.numberOfVertices - 1).zipWithIndex.max
    val bins = mutable.ArrayBuffer(k0 + 1)
    var (i, j, k) = (g.numberOfVertices - 1, B(g.numberOfVertices - 1)(k0), k0)
    while j != -1 do
      i -= k + 1
      k = j
      j = B(i)(k)
      bins += k + 1
    (objVal = res, binSizes = bins.reverse.toIndexedSeq)
  end apply

  def bfsOrder(graph: SimpleGraph) =
    val start = graph.vertices.minBy(_.neighbors.size).id
    breadthFirstSearch(graph, start)

  def pcaOrder(graph: SimpleGraph) =
    val m =
      floydWarshallApsp(graph.numberOfVertices, withUnitWeights(graph, 1.0))
    val c0 = firstPrincipalComponent(m)
    ArraySeq.unsafeWrapArray(c0.toArray).zipWithIndex.sortBy(_._1).map(_._2)

  def firstPrincipalComponent(m: RealMatrix) =
    Matrix.meanCenterInPlace(m)
    val cov = Covariance(m).getCovarianceMatrix
    val ed = EigenDecomposition(cov)
    val firstIndex = ed.getRealEigenvalues.zipWithIndex.maxBy(_._1)._2
    val firstVector = ed.getV.getColumnVector(firstIndex)
    m.operate(firstVector)

  def mkBuckets(order: IndexedSeq[Int], binSizes: IndexedSeq[Int]) =
    val res = Array.fill(order.size)(-1)
    var i = 0
    for (size, cid) <- binSizes.zipWithIndex do
      i += size
      for v <- order.slice(i - size, i) do res(v) = cid
    res

  def orderFromBuckets(buckets: IndexedSeq[Int], seed: Long = 0x99c0ffee) =
    val rnd = util.Random(seed)
    buckets.zipWithIndex
      .map((c, i) => (i, (c, rnd.nextDouble())))
      .sortBy(_._2)
      .map(_._1)

  def refineClustering(
      graph: SimpleGraph,
      buckets: IndexedSeq[Int],
      capacity: Int,
      seed: Long
  ) =
    val order = orderFromBuckets(buckets, seed)
    val (objVal = objVal, binSizes = binSizes) = apply(graph, capacity, order)
    val res = mkBuckets(order, binSizes)
    (objVal = objVal, buckets = res)
  end refineClustering

  def refineClustering(cg: ClusterGraph, capacity: Int, seed: Long) =
    val order = orderFromBuckets(cg.mapping, seed)
    val (objVal = objVal, binSizes = binSizes) = apply(cg.asSimple, capacity, order)
    val res = mkBuckets(order, binSizes)
    (objVal = objVal, buckets = res)

end OrderedCC
