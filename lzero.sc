import scala.concurrent.duration.Duration
import scala.collection.mutable
import core.*

val (graph = graph) = readGml(parsePath(args(0)).toIO)
val binCapacity = args(1).toInt

// println(bfsSpanningTree(graph, start = 0).mkString("bfs: [", ", ", "]"))
// println(greedyDegSpanningTree(graph).mkString("greedy: [", ", ", "]"))
// println(dfsSpanningTree(graph, start = 0).mkString("bfs: [", ", ", "]"))

val minDeg = graph.vertices.minBy(_.degree).id
val maxDeg = graph.vertices.maxBy(_.degree).id
val trees = List(
  "bfs-min" -> bfsSpanningTree(graph, start = minDeg),
  "bfs-max" -> bfsSpanningTree(graph, start = maxDeg),
  "bfs-0" -> bfsSpanningTree(graph, start = 0),
  "dfs-min" -> dfsSpanningTree(graph, start = minDeg),
  "dfs-max" -> dfsSpanningTree(graph, start = maxDeg),
  "dfs-0" -> dfsSpanningTree(graph, start = 0),
  "greedy" -> greedyDegSpanningTree(graph)
)

for (label, tree) <- trees do
  val start = System.nanoTime()
  println:
    val res = solvePerfectChain(graph, binCapacity, tree)
      .fold("infeasible")(_.mkString("[", ", ", "]"))
    s"$label: ${Duration.fromNanos(System.nanoTime() - start).toMillis / 1000.0}s -> $res"

def solvePerfectChain(
    graph: SimpleGraph,
    c: Int,
    spanningTree: Seq[Edge]
): Option[Array[Int]] =
  val n = graph.numberOfVertices
  val bins = Array.fill(2 * n)(0)
  val pos = Array.fill(n)(-1)
  val remaining = mutable.ArrayDeque.from(spanningTree)
  val state = mutable.ArrayDeque.empty[EdgeState]

  // initialize
  bins(n) = 1
  pos(remaining.head.from) = n

  while remaining.nonEmpty do
    var edge = remaining.removeHead()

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
          state.removeHead()
          if state.isEmpty then return None
          edge +=: remaining
          edge = state.head.edge
          knownInfeasible = true
      end match
    end while
  end while
  Some(pos)
end solvePerfectChain

enum Action:
  case Left, Right, Join

class EdgeState(var action: Action, val edge: Edge)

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

def greedyDegSpanningTree(graph: SimpleGraph) =
  val start = graph.vertices.maxBy(_.degree).id
  val result = mutable.ArrayBuffer.empty[Edge]
  val queue = mutable.PriorityQueue((graph(start).degree, start, start))
  val explored = mutable.BitSet(start)
  while queue.nonEmpty do
    val (_, u, v) = queue.dequeue()
    if u != v then result += Edge(u, v)
    for w <- graph(v).neighbors if !explored(w) do
      explored += w
      queue += ((graph(w).degree, v, w))
  result.toIndexedSeq
end greedyDegSpanningTree

def dfsSpanningTree(graph: SimpleGraph, start: Int) =
  val result = mutable.ArrayBuffer.empty[Edge]
  val stack = mutable.ArrayDeque(start -> graph(start).neighbors.iterator)
  val explored = mutable.BitSet(start)
  while stack.nonEmpty do
    val (u, iter) = stack.last
    if iter.hasNext then
      val v = iter.next()
      if !explored(v) then
        explored += v
        result += Edge(u, v)
        stack += v -> graph(v).neighbors.iterator
    else stack.removeLast()
  result.toIndexedSeq
end dfsSpanningTree
