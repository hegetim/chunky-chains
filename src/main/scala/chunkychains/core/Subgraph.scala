package chunkychains.core

import SimpleGraph.{breadthFirstSearch, Edge, GraphBuffer}

import collection.mutable
import scala.collection.BitSet

class Subgraph private[Subgraph] (
    graph: SimpleGraph,
    lut: Array[Int]
):
  graph.assertNoMultiEdges
  graph.assertConnected

  val asGraph = graph

  def restore = graph.edges.map(e => Edge(lut(e.from), lut(e.to)))

  def formerly(v: Int) = lut(v)
end Subgraph

object Subgraph:
  def fromVertices(g: SimpleGraph, vertices: BitSet) =
    val buf = GraphBuffer.empty
    val rev = Array.fill(g.numberOfVertices)(-1)
    var serial = 0
    for from <- vertices do
      if rev(from) == -1 then
        rev(from) = serial
        serial += 1
      buf.addVertex(rev(from))
      for to <- g(from).neighbors if from < to do
        if rev(to) == -1 then
          rev(to) = serial
          serial += 1
        buf += Edge(rev(from), rev(to))
    end for
    assert(serial == vertices.size)
    val lut = Array.fill(vertices.size)(-1)
    for (i, j) <- rev.zipWithIndex if i >= 0 do lut(i) = j
    Subgraph(buf.mkGraph, lut)
  end fromVertices

  def splitIntoComponents(g: SimpleGraph) =
    val first = breadthFirstSearch(g, 0)
    if first.size == g.numberOfVertices then Seq(Subgraph(g, (0 until g.numberOfVertices).toArray))
    else
      val res = mutable.ArrayBuffer.empty[Subgraph]
      var vtx = 0
      val visited = mutable.BitSet.empty
      while
        val (cc, next, _) = stripComponent(g, vtx, visited)
        vtx = next
        res += cc
        next >= 0
      do ()
      res.toSeq
    end if
  end splitIntoComponents

  private def stripComponent(g: SimpleGraph, start: Int, vis: mutable.BitSet) =
    val vertices = breadthFirstSearch(g, start)
    val buf = GraphBuffer.empty
    val rev = Array.fill(g.numberOfVertices)(-1)
    var serial = 0
    for from <- vertices do
      if rev(from) == -1 then
        rev(from) = serial
        serial += 1
      buf.addVertex(rev(from))
      for to <- g(from).neighbors if from < to do
        if rev(to) == -1 then
          rev(to) = serial
          serial += 1
        buf += Edge(rev(from), rev(to))
    end for
    assert(serial == vertices.length)
    val lut = Array.fill(vertices.length)(-1)
    for (i, j) <- rev.zipWithIndex if i >= 0 do lut(i) = j
    val next = rev.zipWithIndex.indexWhere((i, v) => i == -1 && !vis(v))
    (
      comp = Subgraph(buf.mkGraph, lut),
      next = next,
      visited = vis ++= vertices
    )
  end stripComponent
end Subgraph
