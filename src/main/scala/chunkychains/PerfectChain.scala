package chunkychains

import scala.util.Random
import scala.concurrent.duration.Duration
import scala.collection.mutable

import SimpleGraph.*, PerfectChain.*
import scala.collection.mutable.BitSet

@main def lzero(path: os.Path) =
  val graph = GraphIO.safeReadGml(path).getOrElse(sys.exit(1))

  val vertexWithMaxDeg = graph.vertices.maxBy(_.degree).id
  val tree = bfsSpanningTree(graph, start = vertexWithMaxDeg)

  val cMin = graph.vertices.map(_.degree).max / 3 + 1
  val cMax = graph.numberOfVertices + 1 / 2

  val opt = binSearch(cMin, cMax): binCapacity =>
    val start = System.nanoTime()
    val res = PerfectChain(graph, binCapacity, tree)

    println:
      val time = Duration.fromNanos(System.nanoTime() - start).toMillis / 1000.0
      val solution = res.fold("infeasible")(_.mkString("[", ", ", "]"))
      s"${path.baseName};lzero-bfs-max-shuffle;$binCapacity;${time}s;$solution"

    res.isDefined

  println(s"${path.baseName};minimum-c;$opt;;")
end lzero

object PerfectChain:
  def apply(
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
  end apply

  enum Action:
    case Left, Right, Join

  class EdgeState(var action: Action, val edge: Edge)

  def bfsSpanningTree(graph: SimpleGraph, start: Int) =
    val random = Random(0xdeadbeef)
    val result = mutable.ArrayBuffer.empty[Edge]
    val queue = mutable.ArrayDeque(start)
    val explored = mutable.BitSet(start)
    while queue.nonEmpty do
      val u = queue.removeHead()
      for v <- random.shuffle(graph(u).neighbors) if !explored(v) do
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

  def maxLeafTree(graph: SimpleGraph) =
    val start = graph.vertices.maxBy(_.degree).id
    val w2 = mutable.ArrayDeque(start)
    val w1 = mutable.ArrayDeque.empty[Int]
    val w0 = mutable.ArrayDeque.empty[Int]
    val uw = Array.tabulate(graph.numberOfVertices): v =>
      mutable.BitSet(graph(v).neighbors*) -= start
    val res = mutable.ArrayBuffer.empty[Edge]

    def expandAt(u: Int) =
      println(s"expand at $u with uw=${uw(u).mkString("[", ",", "]")}")
      for v <- uw(u).toSeq do
        v +=: w2
        for w <- graph(v).neighbors do uw(w) -= v
        res += Edge(u, v)

    expandAt(start)

    while res.size < graph.numberOfVertices - 1 do
      if w2.nonEmpty then
        val u = w2.removeLast()
        println(s"w2: processing $u")
        if uw(u).size == 1 then u +=: w1 else expandAt(u)
      else if w1.nonEmpty then
        val u = w1.removeLast()
        println(s"w1: processing $u")
        // check this case again! // check this case again!!!
        if uw(u).size == 1 && uw(uw(u).head).size == 2 then u +=: w0
        else expandAt(u)
      else expandAt(w0.removeHead())
    end while

    res.toIndexedSeq
  end maxLeafTree

  @main def mlst(path: os.Path) =
    val graph = GraphIO.safeReadGml(path).getOrElse(sys.exit(1))
    println(maxLeafTree(graph))
    println(bfsSpanningTree(graph, graph.vertices.maxBy(_.degree).id))
end PerfectChain
