// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.core

import scala.collection.mutable
import SimpleGraph.*

case class SimpleGraph private (vertices: IndexedSeq[Vertex]):

  val numberOfVertices = vertices.size
  def apply(i: Int) = vertices(i)

  lazy val hasIsolatedVertices = vertices.exists(_.neighbors.isEmpty)
  lazy val hasMultiEdges = vertices.exists(v => v.neighbors.size != v.neighbors.distinct.size)
  lazy val isDisconnected = breadthFirstSearch(this, 0).size != numberOfVertices
  lazy val isDirected = vertices.exists(v => v.neighbors.exists(!this(_).neighbors.contains(v.id)))

  def assertNonEmpty = if numberOfVertices == 0 then sys.error("graph is empty")
  def assertNoIsolatedVertices =
    if hasIsolatedVertices then sys.error(s"isolated vertex: ${vertices.find(_.neighbors.isEmpty)}")
  def assertNoMultiEdges = if hasMultiEdges then sys.error("multi edges")
  def assertConnected =
    if isDisconnected then sys.error("graph disconnected")
  def assertUndirected = if isDirected then
    val culprit = vertices.flatMap: v =>
      v.neighbors.find(!this(_).neighbors.contains(v.id)).map(u => s"$v -> ${this(u)}")
    sys.error(s"graph unintentionally directed: ${culprit.head}")

  lazy val numberOfEdges = vertices.map(_.neighbors.size).sum / 2
  lazy val edges = for
    u <- vertices
    v <- u.neighbors
    if v > u.id
  yield Edge(u.id, v)

  def show =
    s"graph {\n${vertices.zipWithIndex.map((v, i) => s"  $i: [${v.neighbors.mkString(", ")}]").mkString("\n")}\n}"
end SimpleGraph

object SimpleGraph:
  class Attrs():
    private val attrs = mutable.HashMap.empty[String, String]
    def set(attrLabel: String, attrValue: String) =
      attrs += attrLabel -> attrValue
    def +=(tup: (String, String)) = attrs += tup
    def foreach[U](f: (String, String) => U) = attrs.foreach(f.tupled)
    def get(key: String): Option[String] = attrs.get(key)

    def label = attrs.get("label").getOrElse("")
    def tpe = attrs.get("type").getOrElse("")
    def nodeColor = attrs.get("node_color").getOrElse("")
    def strokeWidth = attrs.get("stroke_width").flatMap(_.toDoubleOption).getOrElse(4.0)
    def labelColor = attrs.get("label_color").getOrElse("")
    def originalId = attrs.get("origId").flatMap(_.toIntOption).getOrElse(-1)
    def bucket = attrs.get("bucket").flatMap(_.toIntOption).getOrElse(-1)
    def edgeColor = attrs.get("edge_color").getOrElse("")
    def originalSource = attrs.get("origSrc").flatMap(_.toIntOption).getOrElse(-1)
    def originalTarget = attrs.get("origTrg").flatMap(_.toIntOption).getOrElse(-1)
    def direction = attrs.get("dir").flatMap(Direction.parse).getOrElse(Direction.Undirected)
    def bucketCapacity = attrs.get("bucketCap").flatMap(_.toIntOption).getOrElse(-1)
  end Attrs

  case class Vertex(id: Int, neighbors: Seq[Int]):
    def degree = neighbors.size
  case class Edge(from: Int, to: Int):
    override def toString() = s"$from->$to"
    def undirected = if from < to then this else flipped
    def flipped = Edge(to, from)
  case class WeightedEdge(from: Int, to: Int, weight: Double):
    def unweighted = Edge(from, to)
  enum Direction:
    case Incoming, Outgoing, Undirected
  object Direction:
    def parse(s: String) = PartialFunction.condOpt(s):
      case "incoming"   => Incoming
      case "outgoing"   => Outgoing
      case "undirected" => Undirected

  def apply(vertices: IndexedSeq[Vertex]) = new SimpleGraph(vertices)

  given Ordering[Edge] = Ordering.by(Tuple.fromProductTyped)

  def breadthFirstSearch(g: SimpleGraph, start: Int) =
    val result = mutable.ArrayBuffer(start)
    val queue = mutable.ArrayDeque(start)
    val explored = mutable.BitSet(start)
    while queue.nonEmpty do
      val u = queue.removeHead()
      for v <- g(u).neighbors if !explored(v) do
        explored += v
        result += v
        queue += v
    result.toIndexedSeq
  end breadthFirstSearch

  def shortestPath(g: SimpleGraph, from: Int, to: Int): Seq[Int] =
    val queue = mutable.ArrayDeque(from)
    val links = Array.fill(g.numberOfVertices)(-1)
    while queue.nonEmpty do
      val u = queue.removeHead()
      if u == to then
        val result = mutable.ArrayBuffer(to)
        var v = links(u)
        while v != -1 && v != from do
          result += v
          v = links(v)
        assert(v == from)
        result += v
        return result.toSeq.reverse
      end if
      for v <- g(u).neighbors if links(v) == -1 do
        queue += v
        links(v) = u
    end while
    assert(false, s"$to unreachable from $from")
  end shortestPath

  def bandwidth(g: SimpleGraph, order: IndexedSeq[Int]) =
    val f = (0 until g.numberOfVertices).toArray
    for (v, i) <- order.zipWithIndex do f(v) = i
    g.edges.map(e => (f(e.from) - f(e.to)).abs).maxOption.getOrElse(0)

  def bipartition(g: SimpleGraph) =
    val (partA, partB) = (mutable.BitSet.empty, mutable.BitSet.empty)
    var failed = false
    for start <- 0 until g.numberOfVertices if !partA(start) && !partB(start) do
      for u <- breadthFirstSearch(g, start) do
        if !partA(u) && !partB(u) then partA += u
        if partA(u) then for v <- g(u).neighbors do if partA(v) then failed = true else partB += v
        if partB(u) then for v <- g(u).neighbors do if partB(v) then failed = true else partA += v
    Option.unless(failed)((if partA.size < partB.size then partA else partB).toImmutable)

  class GraphBuffer(g: SimpleGraph):
    private var size = g.numberOfVertices
    private val halfEdges =
      mutable.ArrayBuffer(g.edges.flatMap(e => Seq(e, e.flipped))*)

    def addEdge(from: Int, to: Int) =
      size = size max from + 1 max to + 1
      halfEdges += Edge(from, to)
      halfEdges += Edge(to, from)

    def addVertex(v: Int) = size = size max v + 1

    def +=(e: Edge) =
      size = size max e.from + 1 max e.to + 1
      halfEdges += e
      halfEdges += e.flipped

    def +=(e: (from: Int, to: Int)) = addEdge(e.from, e.to)

    def ++=(es: Seq[Edge]) = es.foreach(this += _)

    def removeEdge(from: Int, to: Int) = this -= Edge(from, to)

    def -=(e: Edge) =
      val out = halfEdges.indexOf(e)
      if out >= 0 then halfEdges.remove(out)
      val in = halfEdges.indexOf(e.flipped)
      if in >= 0 then halfEdges.remove(in)

    def --=(es: Seq[Edge]) = es.foreach(this -= _)

    def numberOfVertices = size

    private def mkVertices =
      halfEdges.sortInPlace()
      var i = 0
      for u <- 0 until size yield
        var j = i
        while j < halfEdges.size && halfEdges(j).from == u do j += 1
        val nbrs = halfEdges.slice(i, j).map(_.to).toSeq
        i = j
        Vertex(u, nbrs)

    def mkGraph = SimpleGraph(mkVertices)

    def debug = s"size=$size half-edges=${halfEdges.mkString("[", ", ", "]")}"
  end GraphBuffer

  object GraphBuffer:
    def empty = GraphBuffer(SimpleGraph(IndexedSeq()))
    def reserve(size: Int) =
      val res = GraphBuffer.empty
      if size > 0 then res.addVertex(size - 1)
      res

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
end SimpleGraph
