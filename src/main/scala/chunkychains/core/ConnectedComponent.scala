package chunkychains.core

import SimpleGraph.{breadthFirstSearch, Edge, GraphBuffer}

import collection.mutable

class ConnectedComponent private[ConnectedComponent] (
    graph: SimpleGraph,
    lut: Array[Int]
):
  val asGraph = graph

  def restore = graph.edges.map(e => Edge(lut(e.from), lut(e.to)))

  def formerly(v: Int) = lut(v)

object ConnectedComponent:
  def splitIntoComponents(g: SimpleGraph) =
    val first = breadthFirstSearch(g, 0)
    if first.size == g.numberOfVertices then
      Seq(ConnectedComponent(g, (0 until g.numberOfVertices).toArray))
    else
      val res = mutable.ArrayBuffer.empty[ConnectedComponent]
      var vtx = 0
      while
        val (cc, next) = stripComponent(g, vtx)
        vtx = next
        res += cc
        next >= 0
      do ()
      res.toSeq
    end if
  end splitIntoComponents

  private def stripComponent(g: SimpleGraph, start: Int) =
    val vertices = breadthFirstSearch(g, start)
    val buf = GraphBuffer.empty
    val rev = Array.fill(g.numberOfVertices)(-1)
    var serial = 0
    for from <- vertices do
      if rev(from) == -1 then
        rev(from) = serial
        serial += 1
      for to <- g(from).neighbors if from < to do
        if rev(to) == -1 then
          rev(to) = serial
          serial += 1
        buf += Edge(rev(from), rev(to))
    assert(serial == vertices.length)
    val lut = Array.fill(vertices.length)(-1)
    for (i, j) <- rev.zipWithIndex do lut(j) = i
    val next = rev.indexOf(-1)
    (ConnectedComponent(buf.mkGraph, lut), next)
  end stripComponent
end ConnectedComponent
