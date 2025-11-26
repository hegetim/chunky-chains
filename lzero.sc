import scala.collection.mutable
import core.*

val (graph = graph) = readGml(parsePath(args(0)).toIO)
println(solvePerfectChain(graph, c = 5).mkString("[", ", ", "]"))

def solvePerfectChain(graph: SimpleGraph, c: Int) =
  val n = graph.numberOfVertices
  val bins = Array.fill(2 * n)(0)
  val pos = Array.fill(n)(-1)
  val remaining = mutable.ArrayDeque.from(bfsSpanningTree(graph, start = 0))
  val state = mutable.ArrayDeque.empty[EdgeState]

  // initialize
  bins(n) = 1
  pos(remaining.head.from) = n

  while remaining.nonEmpty do
    var edge = remaining.removeHead()
    // handle edge
    pos(edge.to) = pos(edge.from) - 1 // edge starts as a left
    bins(pos(edge.to)) += 1
    EdgeState(Action.Left, edge) +=: state

    // while infeasible do repair
    var knownInfeasible = false
    while knownInfeasible
      || bins(pos(edge.to)) > c
      || graph(edge.to).neighbors.exists: w =>
        pos(w) != -1 && (pos(edge.to) - pos(w)).abs >= 2
    do
      knownInfeasible = false
      bins(pos(edge.to)) -= 1
      state.head.action match
        case Action.Left => // edge becomes a right
          pos(edge.to) = pos(edge.from) + 1
          bins(pos(edge.to)) += 1
          state.head.action = Action.Right
        case Action.Right => // edge becomes a join
          pos(edge.to) = pos(edge.from)
          bins(pos(edge.to)) += 1
          state.head.action = Action.Join
        case Action.Join => // edge gets removed
          pos(edge.to) = -1
          state.removeHead() // this fails if the chain is not c-perfect
          edge +=: remaining
          edge = state.head.edge
          knownInfeasible = true
      end match
    end while
  end while
  pos
end solvePerfectChain

def bfsSpanningTree(graph: SimpleGraph, start: Int) =
  val result = mutable.ArrayBuffer.empty[Edge]
  val queue = mutable.ArrayDeque(start)
  val explored = mutable.BitSet(start)
  while queue.nonEmpty do
    val u = queue.removeHead()
    for v <- graph(u).neighbors if !explored(v) do
      explored += v
      result += Edge(u, v)
      queue += v
  result.toIndexedSeq
end bfsSpanningTree

enum Action:
  case Left, Right, Join

class EdgeState(var action: Action, val edge: Edge)
