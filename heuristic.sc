import org.apache.commons.math3.stat.correlation.Covariance
import org.apache.commons.math3.stat.StatUtils
import org.apache.commons.math3.linear.*
import scala.collection.immutable.ArraySeq
import scala.collection.mutable
import core.*

val inPath = parsePath(args(0))
if !os.isDir(inPath) then sys.error(s"$inPath is not a directory")

val results = mutable.ArrayBuffer("file;mode;n;m;c;obj;bins")

for
  gml <- os.list(inPath).filter(_.ext == "gml");
  graph <- safeReadGml(gml).toOption
do
  val binSize = Math.sqrt(graph.numberOfVertices / 2.0).toInt max 3
  println:
    s"[SUCCESS] ${gml.baseName}.gml: n=${graph.numberOfVertices} m=${graph.numberOfEdges} c=$binSize"

  val bfso = bfsOrder(graph)
  val (objVal = objValBfs, bins = binsBfs) = orderedCCMax(graph, binSize, bfso)
  results += mkResultLine(gml, "bfs", graph, binSize, objValBfs, bfso, binsBfs)

  val pcao = pcaOrder(graph)
  val (objVal = objValPca, bins = binsPca) = orderedCCMax(graph, binSize, pcao)
  results += mkResultLine(gml, "pca", graph, binSize, objValPca, pcao, binsPca)
end for

os.write(os.pwd / "result.csv", results.mkString("\n"))

def mkResultLine(
    path: os.Path,
    mode: String,
    g: SimpleGraph,
    c: Int,
    obj: Double,
    order: IndexedSeq[Int],
    binSizes: IndexedSeq[Int]
) =
  var i = 0
  val bins = (for size <- binSizes yield
    i += size
    order.slice(i - size, i).mkString(",")
  ).mkString("|")
  s"${path.baseName};$mode;${g.numberOfVertices};${g.numberOfEdges};$c;$obj;$bins"
end mkResultLine

def orderedCCMax(g: SimpleGraph, c: Int, vs: IndexedSeq[Int]) =
  val M = AdjacencyMatrix(g)
  val S = Array.fill(g.numberOfVertices, c)(0.0) // weighted #short-edges
  val B = Array.fill(g.numberOfVertices, c)(-1) // back links
  val l = (g.numberOfEdges + 2.0) / (g.numberOfEdges + 1.0)
  for i <- 0 until g.numberOfVertices do
    var mu0 = 0.0 // weighted number of intra-cluster edges
    for t <- 0 until c if i - t >= 0 do
      mu0 += l * (for j <- i - t + 1 to i if M(vs(i - t), vs(j)) yield 1).sum
      var (best, link) = (mu0, -1)
      var mu1 = 0.0 // number of length-1-edges
      for s <- 0 until c if i - t - s > 0 do
        mu1 += (for j <- i - t to i if M(vs(i - t - s - 1), vs(j)) yield 1).sum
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
end orderedCCMax

def bfsOrder(graph: SimpleGraph) =
  val start = graph.vertices.minBy(_.neighbors.size).id
  breadthFirstSearch(graph, start)

def pcaOrder(graph: SimpleGraph) =
  val m = floydWarshallApsp(graph.numberOfVertices, withUnitWeights(graph, 1.0))
  val c0 = firstPrincipalComponent(m)
  ArraySeq.unsafeWrapArray(c0.toArray).zipWithIndex.sortBy(_._1).map(_._2)

def firstPrincipalComponent(m: RealMatrix) =
  Matrix.meanCenterInPlace(m)
  val cov = Covariance(m).getCovarianceMatrix
  val ed = EigenDecomposition(cov)
  val firstIndex = ed.getRealEigenvalues.zipWithIndex.maxBy(_._1)._2
  val firstVector = ed.getV.getColumnVector(firstIndex)
  m.operate(firstVector)

def withUnitWeights(g: SimpleGraph, unit: Double) = g.edges.map:
  case Edge(from, to) => WeightedEdge(from, to, unit)

def floydWarshallApsp(numberOfVertices: Int, edges: Seq[WeightedEdge]) =
  val dist =
    Matrix.fill(numberOfVertices, numberOfVertices)(Double.PositiveInfinity)

  for WeightedEdge(u, v, w) <- edges do
    dist(u, v) = w
    dist(v, u) = w
  for v <- 0 until numberOfVertices do dist(v, v) = 0
  for
    k <- 0 until numberOfVertices
    i <- 0 until numberOfVertices
    j <- 0 until numberOfVertices
  do
    if dist(i, j) > dist(i, k) + dist(k, j) then
      dist(i, j) = dist(i, k) + dist(k, j)

  dist
end floydWarshallApsp

extension (data: RealMatrix)
  def apply(col: Int, row: Int) = data.getEntry(row, col)
  def update(col: Int, row: Int, newVal: Double) =
    data.setEntry(row, col, newVal)

  def show: String = (0 until data.getRowDimension)
    .map(data.getRow(_).mkString(", "))
    .mkString("\n")

object Matrix:
  def fill(numberOfColumns: Int, numberOfRows: Int)(value: => Double) =
    val m = MatrixUtils.createRealMatrix(numberOfRows, numberOfColumns)
    for col <- 0 until numberOfColumns; row <- 0 until numberOfRows
    do m(col, row) = value
    m

  def meanCenterInPlace(m: RealMatrix) =
    val colMeans = ArrayRealVector(m.getColumnDimension)
    for i <- 0 until m.getColumnDimension do
      colMeans.setEntry(i, StatUtils.mean(m.getColumn(i)))
    for i <- 0 until m.getRowDimension do
      m.setRowVector(i, m.getRowVector(i).subtract(colMeans))
end Matrix

class AdjacencyMatrix(g: SimpleGraph):
  private val n = g.numberOfVertices
  private val m = mutable.BitSet.empty

  g.edges.foreach(addEdge)

  private def addEdge(u: Int, v: Int): Unit =
    if u > v then addEdge(v, u) else m += u * n + v
  private def addEdge(e: Edge): Unit = addEdge(e.from, e.to)

  def apply(u: Int, v: Int): Boolean =
    if u > v then apply(v, u) else m(u * n + v)
  def apply(u: Vertex, v: Vertex): Boolean = apply(u.id, v.id)
  def apply(e: Edge): Boolean = apply(e.from, e.to)
end AdjacencyMatrix
