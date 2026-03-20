package chunkychains
package layout

import org.apache.commons.math3.stat.correlation.Covariance
import org.apache.commons.math3.linear.*

import collection.immutable.ArraySeq
import collection.mutable

import core.SimpleGraph, SimpleGraph.*, OrderedCC.*, MatrixTools.*
import chunkychains.layout.MatrixTools

@main def heuristic(inPath: os.Path) =
  if !os.isDir(inPath) then sys.error(s"$inPath is not a directory")

  val results = mutable.ArrayBuffer("file;mode;n;m;c;obj;bins")

  for
    gml <- os.list(inPath).filter(_.ext == "gml");
    graph <- GraphIO.safeReadGml(gml).toOption
  do
    val binSize = Math.sqrt(graph.numberOfVertices / 2.0).toInt max 3
    println:
      s"[SUCCESS] ${gml.baseName}.gml: n=${graph.numberOfVertices} m=${graph.numberOfEdges} c=$binSize"

    def mkResultLine(
        mode: String,
        obj: Double,
        order: IndexedSeq[Int],
        binSizes: IndexedSeq[Int]
    ) =
      var i = 0
      val bins = (for size <- binSizes yield
        i += size
        order.slice(i - size, i).mkString(",")
      ).mkString("|")
      s"${gml.baseName};$mode;${graph.numberOfVertices};${graph.numberOfEdges};$binSize;$obj;$bins"
    end mkResultLine

    val bfso = bfsOrder(graph)
    val (objVal = objValBfs, bins = binsBfs) = OrderedCC(graph, binSize, bfso)
    results += mkResultLine("bfs", objValBfs, bfso, binsBfs)

    val pcao = pcaOrder(graph)
    val (objVal = objValPca, bins = binsPca) = OrderedCC(graph, binSize, pcao)
    results += mkResultLine("pca", objValPca, pcao, binsPca)
  end for

  os.write(os.pwd / "result.csv", results.mkString("\n"))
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
    (objVal = res, bins = bins.reverse.toIndexedSeq)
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

end OrderedCC
