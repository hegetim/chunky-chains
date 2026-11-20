// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package draw

import io.GraphIO
import core.SimpleGraph
import layout.NodeCentroidHillClimbing

object AdjTable:
  def printBiGraph(g: SimpleGraph, labels: IndexedSeq[String]) =
    val order = NodeCentroidHillClimbing(g).run().order
    val columns = SimpleGraph.bipartition(g).get
    val adj = SimpleGraph.AdjacencyMatrix(g)
    val columnsOrdered = order.filter(columns(_))
    val rowsOrdered = order.filter(!columns(_))

    val tableHeader = s"\\begin{tabular}{l ${Array.fill(columns.size)("c").mkString("|")}}"
    val columnHeader = columnsOrdered
      .map(v => s"\\rot{${labels(v)}}")
      .mkString("     & ", " & ", " \\\\")
    println:
      s"""\\bgroup\\arrayrulecolor{PKlightgray}
         |$tableHeader
         |$columnHeader
         |${rowsOrdered
          .map: row =>
            columnsOrdered
              .map(col => if adj(row, col) then "\\cbullet{##}" else "  ")
              .mkString(s"${labels(row)} & ", " & ", "")
          .mkString(" \\\\\n")}
         |\\end{tabular}
         |\\egroup""".stripMargin
  end printBiGraph
end AdjTable

@main def testAdjTable(path: os.Path) =
  val in = GraphIO.readGv(path)
  AdjTable.printBiGraph(in.simpleGraph, in.vertexLabels)
