// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package layout

import io.GraphIO
import util.Random
import concurrent.duration.Duration
import collection.mutable

import core.{SimpleGraph, ClusterGraph}, SimpleGraph.*, PerfectChain.*, MatrixTools.*
import CuthillMcKee as CM

@main def bucketWidthOr(path: os.Path, minCapacity: Int): Unit =
  if !os.isDir(path) then sys.error(s"$path is not a directory")

  for dotFile <- os.list(path).filter(_.ext == "gv") do
    val in = GraphIO.readGv(dotFile)
    println:
      s"[DEBG] file=$dotFile n=${in.simpleGraph.numberOfVertices} m=${in.simpleGraph.numberOfEdges}"
    val (bucketWidth, clustering) =
      val bw = binSearchMinC(in.simpleGraph)
      if bw.c < minCapacity then
        val buckets = OrderedCC
          .refineClustering(in.simpleGraph, bw.clustering.wrap, minCapacity, 0x99c0ffee)
          .buckets
        minCapacity -> buckets
      else bw.c -> bw.clustering
    end val

    val cg = ClusterGraph.fromBuckets(in.simpleGraph, clustering.wrap)
    in.graphAttributes += "bucketCap" -> bucketWidth.toString
    val out = GraphIO.writeGv(cg, in.vertexAttributes, in.edgeAttributes, in.graphAttributes)
    os.write.over(path / s"${dotFile.baseName}_c$bucketWidth.gv", out)
  end for
end bucketWidthOr

@main def lzero2(path: os.Path, binCapacity: Int) =
  val graph = GraphIO.safeReadGv(path).getOrElse(sys.exit(1))
  val mlt = maxLeafTree(graph)
  val bfst = bfsSpanningTree(graph, graph.vertices.maxBy(_.degree).id)
  val cm = CM.bruteForceStart(graph)
  val cmt = CM.spanningTree(graph, cm.start)

  println(s"bw bfs-tree: ${impliedBandwidth(graph, bfst)}")
  println(s"bw max-leaf-tree: ${impliedBandwidth(graph, mlt)}")
  println(s"bw cuthill-mckee-tree: ${impliedBandwidth(graph, cmt)}")
  for init <- Seq("bfs", "mlt", "cm"); rev <- Seq(false, true) do
    println:
      val start = System.nanoTime()
      val tree = init match
        case "bfs" => bfst
        case "mlt" => mlt
        case "cm"  => cmt
      val res =
        if rev then PerfectChain.fromSpanningTree2(graph, binCapacity, tree)
        else PerfectChain.fromSpanningTree(graph, binCapacity, tree)
      val time = Duration.fromNanos(System.nanoTime() - start).toMillis / 1000.0
      val solution = res.fold("infeasible")(_.mkString("[", ", ", "]"))
      val revMarker = if rev then "-rev" else ""
      s"${path.baseName};lzero-$init$revMarker;$binCapacity;${time}s;$solution"
  end for
end lzero2

@main def lzero_lsp(path: os.Path, binCapacity: Int) =
  val graph = GraphIO.safeReadGv(path).getOrElse(sys.exit(1))
  val lspath = longestShortestPath(graph)
  val forest = mkConnectingForest(graph, lspath)
  println(s"lspath-size: ${{ lspath.size }}")
  println:
    val start = System.nanoTime()
    val res =
      PerfectChain.fromLongestShortestPath(graph, binCapacity, lspath, forest)
    val time = Duration.fromNanos(System.nanoTime() - start).toMillis / 1000.0
    val solution = res.fold("infeasible")(_.mkString("[", ", ", "]"))
    s"${path.baseName};lzero-longest-shortest-path;$binCapacity;${time}s;$solution"
end lzero_lsp

object PerfectChain:
  def cMin(g: SimpleGraph) = g.vertices.map(_.degree).max / 3 + 1
  def cMax(g: SimpleGraph) =
    g.numberOfVertices + 1 / 2 `min` NodeCentroidHillClimbing(g).run().bw

  def fromSpanningTree(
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
        || (bins(pos(edge.to)) > c)
        || (graph(edge.to).neighbors.exists: w =>
          pos(w) != -1 && (pos(edge.to) - pos(w)).abs >= 2)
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
  end fromSpanningTree

  def fromSpanningTree2(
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

      pos(edge.to) = pos(edge.from) // edge starts as a join
      bins(pos(edge.to)) += 1
      EdgeState(Action.Join, edge) +=: state

      // while infeasible do repair
      var knownInfeasible = false
      while knownInfeasible
        || (bins(pos(edge.to)) > c)
        || (graph(edge.to).neighbors.exists: w =>
          pos(w) != -1 && (pos(edge.to) - pos(w)).abs >= 2)
      do
        knownInfeasible = false
        bins(pos(edge.to)) -= 1
        state.head.action match
          case Action.Join => // edge becomes a left
            pos(edge.to) = pos(edge.from) - 1
            bins(pos(edge.to)) += 1
            state.head.action = Action.Left
          case Action.Left => // edge becomes a right
            pos(edge.to) = pos(edge.from) + 1
            bins(pos(edge.to)) += 1
            state.head.action = Action.Right
          case Action.Right => // edge becomes a join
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
  end fromSpanningTree2

  def fromLongestShortestPath(
      graph: SimpleGraph,
      c: Int,
      longestShortestPath: Seq[Int],
      connectingForest: Seq[Edge]
  ): Option[Array[Int]] =
    val n = graph.numberOfVertices
    val bins = Array.fill(longestShortestPath.length)(0)
    val pos = Array.fill(n)(-1)
    val remaining = mutable.ArrayDeque.from(connectingForest)
    val state = mutable.ArrayDeque.empty[EdgeState]

    // initialize
    for (i, j) <- longestShortestPath.zipWithIndex do
      bins(j) = 1
      pos(i) = j

    while remaining.nonEmpty do
      var edge = remaining.removeHead()

      if pos(edge.from) > 0 then // edge starts as a left
        pos(edge.to) = pos(edge.from) - 1
        bins(pos(edge.to)) += 1
        EdgeState(Action.Left, edge) +=: state
      else // edge starts as a right
        pos(edge.to) = pos(edge.from) + 1
        bins(pos(edge.to)) += 1
        EdgeState(Action.Right, edge) +=: state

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
          case Action.Left =>
            if pos(edge.from) < bins.length - 1 then // edge becomes a right
              pos(edge.to) = pos(edge.from) + 1
              bins(pos(edge.to)) += 1
              state.head.action = Action.Right
            else // edge becomes a join
              pos(edge.to) = pos(edge.from)
              bins(pos(edge.to)) += 1
              state.head.action = Action.Join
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
  end fromLongestShortestPath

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

    def expandAt(u: Int) = for v <- uw(u).toSeq do
      v +=: w2
      for w <- graph(v).neighbors do uw(w) -= v
      res += Edge(u, v)

    expandAt(start)

    while res.size < graph.numberOfVertices - 1 do
      if w2.nonEmpty then
        val u = w2.removeLast()
        if uw(u).size == 1 then u +=: w1 else expandAt(u)
      else if w1.nonEmpty then
        val u = w1.removeLast()
        if uw(u).size == 1 && uw(uw(u).head).size == 1 then u +=: w0
        else expandAt(u)
      else expandAt(w0.removeHead())
    end while

    res.toIndexedSeq
  end maxLeafTree

  def numberOfLeafs(edges: Seq[Edge]) =
    val (a, b) = mutable.BitSet.empty -> mutable.BitSet.empty
    var vmax = -1
    for Edge(u, v) <- edges do
      if a(u) then b += u else a += u
      if a(v) then b += v else a += v
      if vmax < (u max v) then vmax = u max v
    assert(
      a.size == vmax + 1,
      s"graph has isolated vertices (a.size=${a.size},vmax=$vmax)"
    )
    vmax + 1 - b.size
  end numberOfLeafs

  def longestShortestPath(graph: SimpleGraph) =
    val pseudoWeighted = MatrixTools.withUnitWeights(graph, 1.0)
    val (value = _, column = from, row = to) = MatrixTools
      .floydWarshallApsp(graph.numberOfVertices, pseudoWeighted)
      .largestEntry
    shortestPath(graph, from, to)
  end longestShortestPath

  def mkConnectingForest(graph: SimpleGraph, path: Seq[Int]) =
    val result = mutable.ArrayBuffer.empty[Edge]
    val explored = mutable.BitSet.fromSpecific(path)
    val queue = mutable.ArrayDeque.from(path)
    while queue.nonEmpty do
      val u = queue.removeHead()
      for v <- graph(u).neighbors if !explored(v) do
        explored += v
        result += Edge(u, v)
        queue += v
    result.toIndexedSeq
  end mkConnectingForest

  def impliedBandwidth(g: SimpleGraph, st: IndexedSeq[Edge]) =
    val order =
      val Edge(first, _) = st.head
      first +: st.map(_.to)
    bandwidth(g, order)

  def binSearchMinC(g: SimpleGraph, init: Option[IndexedSeq[Edge]] = None) =
    g.assertConnected
    val tree = init.getOrElse(bfsSpanningTree(g, g.vertices.maxBy(_.degree).id))
    val nchc = NodeCentroidHillClimbing(g).run()

    var bestC = nchc.bw
    var bestClustering = OrderedCC.mkBuckets(nchc.order, OrderedCC(g, bestC, nchc.order).binSizes)

    binSearch(cMin(g), bestC): capacity =>
      println(s"[INFO] trying capacity $capacity ...")
      val res = fromSpanningTree(g, capacity, tree)
      res.foreach: clusters =>
        assert(clusters.nonEmpty, "clusters was empty")
        bestC = capacity
        bestClustering = clusters
      res

    (c = bestC, clustering = bestClustering)
  end binSearchMinC
end PerfectChain
