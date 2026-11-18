// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.io

import chunkychains.core.SimpleGraph
import scala.collection.mutable
import scala.util.{Failure, Success, Try}

/** Facts are independent of recommendations, so clients can make their own decisions. */
object GraphInspection:
  enum Severity:
    case Error, Warning

  enum IssueCode:
    case InputReadFailed, EmptyGraph, Disconnected, IsolatedVertices,
      InvalidBucketAssignments, PartialBucketAssignments, NoncontiguousBuckets,
      InvalidCapacity, MissingCapacity, OverfullBucket

  case class Issue(code: IssueCode, severity: Severity, message: String)

  enum BucketState:
    case Absent, Partial, Invalid, Complete

  case class Coverage(present: Int, total: Int):
    def any: Boolean = present > 0
    def all: Boolean = total > 0 && present == total

  case class BucketFacts(
      state: BucketState,
      assignments: Coverage,
      capacity: Option[Int],
      sizes: Map[Int, Int],
      longEdges: Option[Int]
  )

  case class GraphFacts(
      vertices: Int,
      edges: Int,
      components: Int,
      isolatedVertices: Int,
      minDegree: Int,
      maxDegree: Int,
      buckets: BucketFacts,
      labels: Coverage,
      vertexColors: Coverage,
      edgeColors: Coverage
  ):
    /** The empty graph is considered connected. */
    def connected: Boolean = components <= 1
  end GraphFacts

  case class Report(facts: Option[GraphFacts], issues: Seq[Issue]):
    def valid: Boolean = !issues.exists(_.severity == Severity.Error)

  def inspect(path: os.Path): Report =
    if !os.isFile(path) then
      return Report(
        None,
        Seq(Issue(IssueCode.InputReadFailed, Severity.Error, s"Not a readable graph file: $path"))
      )
    Try(GraphIO.readGv(path)) match
      case Failure(e) =>
        val cause = Iterator.iterate(e)(_.getCause).takeWhile(_ != null).toSeq.last
        Report(
          None,
          Seq(
            Issue(
              IssueCode.InputReadFailed,
              Severity.Error,
              s"Could not read DOT graph: ${Option(cause.getMessage).getOrElse(cause.toString)}. " +
                "Expected a simple undirected DOT graph with contiguous integer vertex IDs starting at 0."
            )
          )
        )
      case Success(in) => analyze(in)
    end match
  end inspect

  /** Analyze an already imported graph without changing it. */
  def analyze(in: GraphIO.ProtoGraph): Report =
    val g = in.simpleGraph
    val n = g.numberOfVertices
    val issues = mutable.ArrayBuffer.empty[Issue]
    val seen = mutable.BitSet.empty
    var components = 0
    for v <- 0 until n if !seen(v) do
      seen ++= SimpleGraph.breadthFirstSearch(g, v)
      components += 1
    val degrees = g.vertices.map(_.degree)
    val isolated = degrees.count(_ == 0)
    if n == 0 then
      issues += Issue(
        IssueCode.EmptyGraph,
        Severity.Error,
        "The graph is empty; drawing algorithms require vertices."
      )
    if components > 1 then
      issues += Issue(
        IssueCode.Disconnected,
        Severity.Warning,
        "Graph is disconnected; some layout algorithms may require connected input."
      )
    if isolated > 0 then
      issues += Issue(
        IssueCode.IsolatedVertices,
        Severity.Warning,
        "Graph has isolated vertices; some layout algorithms may not support them."
      )

    val rawBuckets = in.vertexAttributes.map(_.get("bucket"))
    val present = rawBuckets.count(_.isDefined)
    val parsed = rawBuckets.map(_.flatMap(_.toIntOption).filter(_ >= 0))
    val invalid = rawBuckets.zip(parsed).count((raw, value) => raw.isDefined && value.isEmpty)
    val state =
      if invalid > 0 then BucketState.Invalid
      else if present == 0 then BucketState.Absent
      else if present < n then BucketState.Partial
      else BucketState.Complete
    if invalid > 0 then
      issues += Issue(
        IssueCode.InvalidBucketAssignments,
        Severity.Warning,
        s"$invalid bucket assignments are not nonnegative integers."
      )
    if present > 0 && present < n then
      issues += Issue(
        IssueCode.PartialBucketAssignments,
        Severity.Warning,
        "Bucket assignments are incomplete; every vertex needs an assignment to render an existing clustering."
      )
    val sizes = parsed.flatten.groupMapReduce(identity)(_ => 1)(_ + _)
    val rawCapacity = in.graphAttributes.get("bucketCap")
    val capacity = rawCapacity.flatMap(_.toIntOption).filter(_ > 0)
    if rawCapacity.isDefined && capacity.isEmpty then
      issues += Issue(
        IssueCode.InvalidCapacity,
        Severity.Warning,
        "bucketCap must be a positive integer."
      )
    if state == BucketState.Complete then
      if sizes.keys.min != 0 || sizes.size.toLong != sizes.keys.max.toLong + 1 then
        issues += Issue(
          IssueCode.NoncontiguousBuckets,
          Severity.Warning,
          "Bucket indices are not contiguous starting at 0."
        )
      if rawCapacity.isEmpty then
        issues += Issue(
          IssueCode.MissingCapacity,
          Severity.Warning,
          "A positive bucketCap is required to render the existing clustering."
        )
      if capacity.exists(c => sizes.values.exists(_ > c)) then
        issues += Issue(
          IssueCode.OverfullBucket,
          Severity.Warning,
          s"At least one bucket exceeds bucketCap ${capacity.get}."
        )
    end if
    val longEdges = Option.when(state == BucketState.Complete):
      g.edges.count(e => (parsed(e.from).get.toLong - parsed(e.to).get.toLong).abs > 1)
    val facts = GraphFacts(
      n,
      g.numberOfEdges,
      components,
      isolated,
      degrees.minOption.getOrElse(-1),
      degrees.maxOption.getOrElse(-1),
      BucketFacts(state, Coverage(present, n), capacity, sizes, longEdges),
      Coverage(in.vertexLabels.count(_.nonEmpty), n),
      Coverage(in.vertexAttributes.count(_.nodeColor.nonEmpty), n),
      Coverage(
        g.edges.count(e => in.edgeAttributes(e.undirected).edgeColor.nonEmpty),
        g.numberOfEdges
      )
    )
    Report(Some(facts), issues.toSeq)
  end analyze
end GraphInspection

@main def inspectGraph(path: String): Unit =
  val report = GraphInspection.inspect(os.Path(path, os.pwd))
  report.facts.foreach: f =>
    println(s"Vertices: ${f.vertices}; edges: ${f.edges}")
    println(s"Degree: min ${f.minDegree}, max ${f.maxDegree}")
    println(s"Connected components: ${f.components}; isolated vertices: ${f.isolatedVertices}")
    println(
      s"Bucket assignments: ${f.buckets.assignments.present}/${f.vertices} (${f.buckets.state}); capacity: ${f.buckets.capacity.fold("not set or invalid")(_.toString)}"
    )
    f.buckets.longEdges.foreach(n => println(s"Long edges: $n"))
    println(
      s"Labels: ${f.labels.present}/${f.labels.total}; vertex colors: ${f.vertexColors.present}/${f.vertexColors.total}; edge colors: ${f.edgeColors.present}/${f.edgeColors.total}"
    )
  report.issues.foreach(i => System.err.println(s"${i.severity}: ${i.message}"))
  if !report.valid then sys.exit(1)
end inspectGraph
