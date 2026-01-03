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
end SimpleGraph

object SimpleGraph:
  case class VertexAttrs(label: String)

  case class Vertex(id: Int, neighbors: Seq[Int]):
    def degree = neighbors.size
  case class Edge(from: Int, to: Int):
    override def toString() = s"$from->$to"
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
