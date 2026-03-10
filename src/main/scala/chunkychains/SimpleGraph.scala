package chunkychains

import scala.collection.mutable
import SimpleGraph.*

case class SimpleGraph(vertices: IndexedSeq[Vertex]):
  val numberOfVertices = vertices.size
  def apply(i: Int) = vertices(i)

  if vertices.exists(_.neighbors.isEmpty) then sys.error("isolated vertex")
  if vertices.exists(v => v.neighbors.size != v.neighbors.distinct.size) then
    sys.error("multi edges")
  if breadthFirstSearch(this, 0).size != numberOfVertices then
    sys.error("graph disconnected")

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
  case class VertexAttrs(label: String)

  case class Vertex(id: Int, neighbors: Seq[Int]):
    def degree = neighbors.size
  case class Edge(from: Int, to: Int):
    override def toString() = s"$from->$to"
    def undirected = if from < to then this else Edge(to, from)
  case class WeightedEdge(from: Int, to: Int, weight: Double):
    def unweighted = Edge(from, to)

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
