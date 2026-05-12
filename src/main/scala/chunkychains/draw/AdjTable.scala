package chunkychains
package draw

import core.SimpleGraph

object AdjTable:
  def printGraph(g: SimpleGraph) = println(SimpleGraph.bipartition(g))

@main def testAdjTable(path: os.Path) =
  val in = GraphIO.readGv(path)
  AdjTable.printGraph(in.simpleGraph)
