// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.core

import SimpleGraph.{breadthFirstSearch, Edge, GraphBuffer}

import collection.mutable
import scala.collection.BitSet

class Subgraph private[Subgraph] (graph: SimpleGraph, lut: Array[Int], allowDisconnected: Boolean):
  graph.assertNoMultiEdges
  if !allowDisconnected then graph.assertConnected

  val asGraph = graph

  def restore = graph.edges.map(e => Edge(lut(e.from), lut(e.to)))

  def formerly(v: Int) = lut(v)
end Subgraph

object Subgraph:
  def induced(g: SimpleGraph, vertices: BitSet, allowDisconnected: Boolean = false) =
    val buf = GraphBuffer.empty
    val rev = Array.fill(g.numberOfVertices)(-1)
    var serial = 0
    for from <- vertices do
      if rev(from) == -1 then
        rev(from) = serial
        serial += 1
      buf.addVertex(rev(from))
      for to <- g(from).neighbors if from < to && vertices(to) do
        if rev(to) == -1 then
          rev(to) = serial
          serial += 1
        buf += Edge(rev(from), rev(to))
    end for
    assert(serial == vertices.size)
    val lut = Array.fill(vertices.size)(-1)
    for (i, j) <- rev.zipWithIndex if i >= 0 do lut(i) = j
    Subgraph(buf.mkGraph, lut, allowDisconnected)
  end induced

  def fromEdges(g: SimpleGraph, edges: Seq[Edge], allowDisconnected: Boolean = false) =
    val buf = GraphBuffer.empty
    val rev = Array.fill(g.numberOfVertices)(-1)
    var serial = 0
    for Edge(u, v) <- edges do
      if rev(u) == -1 then
        rev(u) = serial
        serial += 1
      if rev(v) == -1 then
        rev(v) = serial
        serial += 1
      buf.addEdge(rev(u), rev(v))
    val lut = Array.fill(serial)(-1)
    for (i, j) <- rev.zipWithIndex if i >= 0 do lut(i) = j
    Subgraph(buf.mkGraph, lut, allowDisconnected)
  end fromEdges

  def splitIntoComponents(g: SimpleGraph) =
    g.assertNonEmpty
    val first = breadthFirstSearch(g, 0)
    if first.size == g.numberOfVertices then
      Seq(Subgraph(g, (0 until g.numberOfVertices).toArray, allowDisconnected = false))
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
      comp = Subgraph(buf.mkGraph, lut, allowDisconnected = false),
      next = next,
      visited = vis ++= vertices
    )
  end stripComponent
end Subgraph
