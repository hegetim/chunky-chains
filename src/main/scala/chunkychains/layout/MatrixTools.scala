// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package layout

import org.apache.commons.math3.linear.*
import org.apache.commons.math3.stat.StatUtils
import core.SimpleGraph, SimpleGraph.*

object MatrixTools:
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

  def diameter(g: SimpleGraph) = floydWarshallApsp(
    g.numberOfVertices,
    withUnitWeights(g, 1)
  ).largestEntry.value

  extension (data: RealMatrix)
    def apply(col: Int, row: Int) = data.getEntry(row, col)
    def update(col: Int, row: Int, newVal: Double) =
      data.setEntry(row, col, newVal)
    def largestEntry =
      var largest = Double.NegativeInfinity
      var (targetCol, targetRow) = -1 -> -1
      data.walkInOptimizedOrder:
        new DefaultRealMatrixPreservingVisitor:
          override def visit(row: Int, column: Int, value: Double) =
            if value > largest then
              largest = value
              targetRow = row
              targetCol = column
      (row = targetRow, column = targetCol, value = largest)
    end largestEntry

    def show: String = (0 until data.getRowDimension)
      .map(data.getRow(_).mkString(", "))
      .mkString("\n")
  end extension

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
end MatrixTools
