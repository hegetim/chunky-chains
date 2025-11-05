import org.apache.commons.math3.stat.correlation.Covariance
import org.apache.commons.math3.stat.StatUtils
import org.apache.commons.math3.linear.*
import scala.collection.mutable
import core.*

val (graph, attrs) = readGml(parsePath(args(0)).toIO)
println(pcaOrder(graph).mkString(", "))

def pcaOrder(graph: SimpleGraph): Seq[Int] =
  val m = floydWarshallApsp(graph.numberOfVertices, withUnitWeights(graph, 1.0))
  val c0 = firstPrincipalComponent(m).getColumn(0)
  c0.toArray.zipWithIndex.sortBy(_._1).map(_._2)

def firstPrincipalComponent(m: RealMatrix) =
  Matrix.meanCenterInPlace(m)
  val cov = Covariance(m).getCovarianceMatrix
  val ed = EigenDecomposition(cov)
  val firstIndex = ed.getRealEigenvalues.zipWithIndex.maxBy(_._1)._2
  val firstVector = ed.getV.getColumnVector(firstIndex)
  m.multiply(MatrixUtils.createColumnRealMatrix(firstVector.toArray()))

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
