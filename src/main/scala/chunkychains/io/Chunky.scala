// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.io

import chunkychains.core.{ClusterGraph, SimpleGraph}
import chunkychains.draw.ChainEmbedding
import chunkychains.draw.ChainEmbedding.Track
import chunkychains.layout.{
  ConfluentLayout,
  ConGreedy,
  CrossingPortfolio,
  OrderedCC,
  TrackGreedy,
  TrackOrdering
}
import chunkychains.optimize.{BucketIntegrity, Bucketwidth, Crossings, OptimizationResult, ORTools}
import java.io.{BufferedReader, InputStreamReader, PrintWriter}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, LinkOption, StandardCopyOption}
import java.util.concurrent.{Executors, TimeUnit}
import org.jline.terminal.TerminalBuilder
import scala.concurrent.duration.*
import scala.util.control.NonFatal

/** Interactive and non-interactive Chunky Chain drawing workflow. */
object Chunky:
  private case class Options(
      input: os.Path,
      output: Option[os.Path],
      interactive: Boolean,
      overwrite: Boolean,
      arrangement: Option[String],
      capacity: Option[Int],
      bucketwidth: Option[String],
      dense: Option[Boolean],
      timeLimit: Int,
      bucketwidthTimeLimit: Option[Int],
      integrityTimeLimit: Option[Int],
      optimization: Option[String],
      maxInnerTimeLimit: Option[Int],
      confluent: Option[Boolean],
      crossings: Option[String],
      balance: Option[Boolean],
      trackTimeLimit: Option[Int],
      crossingTimeLimit: Option[Int],
      safeGeometry: Option[Boolean],
      style: Option[String],
      labels: Option[String]
  )

  private val usage = """Usage: chunky [OPTIONS] INPUT
    |Draw one .gv file or each .gv file in a directory.
    |
    |  -o, --output PATH           HTML file, or directory for a directory input
    |  --bucketwidth METHOD        sat, heuristic, or skip
    |  --arrangement METHOD        reuse, width, ordered, adaptive, or sat
    |  --capacity N                Bucket capacity (skip capacity prompt)
    |  --dense / --no-dense        Enable/disable dense SAT bucket integrity and optimization
    |  --optimization METHOD       heuristic, sat, or none (default: heuristic)
    |  --confluent / --no-confluent Enable/disable confluent edges (default: enabled)
    |  --crossings METHOD           sat, portfolio, ordering, track-greedy, greedy (default: sat)
    |  --balance / --no-balance    Balance SAT crossing layouts (default: enabled)
    |  --safe-geometry / --no-safe-geometry  Use safe geometry (default: off)
    |  --style STYLE               input or default (default: input)
    |  --labels MODE               input, id-fallback, or none (default: input)
    |  --time-limit SECONDS        Default per-solver-call limit (default: 1800)
    |  --bucketwidth-time-limit S  Override the bucketwidth SAT limit
    |  --integrity-time-limit S    Override the bucket-integrity SAT limit
    |  --max-inner-time-limit S    Override the max-inner SAT limit
    |  --track-time-limit S        Override the confluent track MILP limit
    |  --crossing-time-limit S     Override the crossing SAT limit
    |  --non-interactive           Apply defaults without prompting
    |  --overwrite                 Permit overwriting existing output files
    |  -h, --help                  Show this help
    |""".stripMargin

  private def parse(args: Seq[String]): Either[String, Option[Options]] =
    var input: Option[String] = None
    var output: Option[String] = None
    var arrangement: Option[String] = None
    var capacity: Option[Int] = None
    var bucketwidth: Option[String] = None
    var dense: Option[Boolean] = None
    var optimization: Option[String] = None
    var confluent: Option[Boolean] = None
    var crossings: Option[String] = None
    var balance: Option[Boolean] = None
    var safeGeometry: Option[Boolean] = None
    var style: Option[String] = None
    var labels: Option[String] = None
    val timeouts = scala.collection.mutable.Map.empty[String, Int]
    var interactive = true
    var overwrite = false
    var positionalOnly = false
    val it = args.iterator
    def nextValue(name: String): Either[String, String] =
      if !it.hasNext then Left(s"$name requires a value") else Right(it.next())
    while it.hasNext do
      val arg = it.next()
      if !positionalOnly && arg == "--" then positionalOnly = true
      else if !positionalOnly && (arg == "-h" || arg == "--help") then return Right(None)
      else if !positionalOnly && arg == "--non-interactive" then interactive = false
      else if !positionalOnly && arg == "--overwrite" then overwrite = true
      else if !positionalOnly && (arg == "-o" || arg == "--output" || arg.startsWith("--output="))
      then
        if output.nonEmpty then return Left("Output was specified more than once")
        val value =
          if arg.startsWith("--output=") then Right(arg.drop("--output=".length))
          else nextValue(arg)
        value match
          case Left(error) => return Left(error)
          case Right("")   => return Left("--output requires a path")
          case Right(path) => output = Some(path)
      else if !positionalOnly && (arg == "--arrangement" || arg.startsWith("--arrangement=")) then
        if arrangement.nonEmpty then return Left("Arrangement was specified more than once")
        val value =
          if arg.startsWith("--arrangement=") then Right(arg.drop("--arrangement=".length))
          else nextValue(arg)
        value match
          case Left(error) => return Left(error)
          case Right(method)
              if Set("reuse", "width", "ordered", "adaptive", "sat").contains(method) =>
            arrangement = Some(method)
          case Right(method) =>
            return Left(s"Unknown arrangement: $method")
      else if !positionalOnly && (arg == "--capacity" || arg.startsWith("--capacity=")) then
        if capacity.nonEmpty then return Left("Capacity was specified more than once")
        val value =
          if arg.startsWith("--capacity=") then Right(arg.drop("--capacity=".length))
          else nextValue(arg)
        value match
          case Left(error) => return Left(error)
          case Right(text) =>
            capacity = text.toIntOption.filter(_ > 0)
            if capacity.isEmpty then return Left("Capacity must be a positive integer")
      else if !positionalOnly && (arg == "--bucketwidth" || arg.startsWith("--bucketwidth=")) then
        if bucketwidth.nonEmpty then return Left("Bucketwidth method was specified more than once")
        val value =
          if arg.startsWith("--bucketwidth=") then Right(arg.drop("--bucketwidth=".length))
          else nextValue(arg)
        value match
          case Left(error) => return Left(error)
          case Right(method) if Set("sat", "heuristic", "skip").contains(method) =>
            bucketwidth = Some(method)
          case Right(method) => return Left(s"Unknown bucketwidth method: $method")
      else if !positionalOnly && (arg == "--dense" || arg == "--no-dense") then
        if dense.nonEmpty then return Left("Dense mode was specified more than once")
        dense = Some(arg == "--dense")
      else if !positionalOnly && (arg == "--optimization" || arg.startsWith("--optimization=")) then
        if optimization.nonEmpty then return Left("Optimization was specified more than once")
        val value =
          if arg.startsWith("--optimization=") then Right(arg.drop("--optimization=".length))
          else nextValue(arg)
        value match
          case Left(error) => return Left(error)
          case Right(method) if Set("none", "heuristic", "sat").contains(method) =>
            optimization = Some(method)
          case Right(method) => return Left(s"Unknown optimization method: $method")
      else if !positionalOnly && (arg == "--confluent" || arg == "--no-confluent") then
        if confluent.nonEmpty then return Left("Confluent mode was specified more than once")
        confluent = Some(arg == "--confluent")
      else if !positionalOnly && (arg == "--balance" || arg == "--no-balance") then
        if balance.nonEmpty then return Left("Balance was specified more than once")
        balance = Some(arg == "--balance")
      else if !positionalOnly && (arg == "--safe-geometry" || arg == "--no-safe-geometry") then
        if safeGeometry.nonEmpty then return Left("Safe geometry was specified more than once")
        safeGeometry = Some(arg == "--safe-geometry")
      else if !positionalOnly && (arg == "--style" || arg.startsWith("--style=")) then
        if style.nonEmpty then return Left("Style was specified more than once")
        val value = if arg.startsWith("--style=") then Right(arg.drop(8)) else nextValue(arg)
        value match
          case Left(error)                                     => return Left(error)
          case Right(s) if Set("input", "default").contains(s) => style = Some(s)
          case Right(s)                                        => return Left(s"Unknown style: $s")
      else if !positionalOnly && (arg == "--labels" || arg.startsWith("--labels=")) then
        if labels.nonEmpty then return Left("Labels were specified more than once")
        val value = if arg.startsWith("--labels=") then Right(arg.drop(9)) else nextValue(arg)
        value match
          case Left(error)                                                 => return Left(error)
          case Right(s) if Set("input", "id-fallback", "none").contains(s) => labels = Some(s)
          case Right(s) => return Left(s"Unknown label mode: $s")
      else if !positionalOnly && (arg == "--crossings" || arg.startsWith("--crossings=")) then
        if crossings.nonEmpty then return Left("Crossing method was specified more than once")
        val value =
          if arg.startsWith("--crossings=") then Right(arg.drop("--crossings=".length))
          else nextValue(arg)
        value match
          case Left(error)                                              => return Left(error)
          case Right(method) if Chunky.crossingMethods.contains(method) => crossings = Some(method)
          case Right(method) => return Left(s"Unknown crossing method: $method")
      else if !positionalOnly && Seq(
          "--time-limit",
          "--bucketwidth-time-limit",
          "--integrity-time-limit",
          "--max-inner-time-limit",
          "--track-time-limit",
          "--crossing-time-limit"
        ).exists(name => arg == name || arg.startsWith(name + "="))
      then
        val name = arg.takeWhile(_ != '=')
        if timeouts.contains(name) then return Left(s"$name was specified more than once")
        val value = if arg.contains('=') then Right(arg.drop(name.length + 1)) else nextValue(arg)
        value match
          case Left(error) => return Left(error)
          case Right(text) =>
            text.toIntOption.filter(_ > 0) match
              case Some(seconds) => timeouts(name) = seconds
              case None          => return Left(s"$name must be a positive number of seconds")
      else if !positionalOnly && arg.startsWith("-") then return Left(s"Unknown option: $arg")
      else if input.nonEmpty then return Left(s"Unexpected positional argument: $arg")
      else input = Some(arg)
      end if
    end while
    input match
      case None        => Left("An input file or directory is required")
      case Some(value) =>
        try
          Right(
            Some(
              Options(
                os.Path(value, os.pwd),
                output.map(os.Path(_, os.pwd)),
                interactive,
                overwrite,
                arrangement,
                capacity,
                bucketwidth,
                dense,
                timeouts.getOrElse("--time-limit", 1800),
                timeouts.get("--bucketwidth-time-limit"),
                timeouts.get("--integrity-time-limit"),
                optimization,
                timeouts.get("--max-inner-time-limit"),
                confluent,
                crossings,
                balance,
                timeouts.get("--track-time-limit"),
                timeouts.get("--crossing-time-limit"),
                safeGeometry,
                style,
                labels
              )
            )
          )
        catch case NonFatal(e) => Left(s"Invalid path: ${e.getMessage}")
    end match
  end parse

  private def exists(path: os.Path): Boolean = Files.exists(path.toNIO, LinkOption.NOFOLLOW_LINKS)

  private def writeHtml(path: os.Path, html: String, overwrite: Boolean): Unit =
    val parent = path.toNIO.getParent
    Files.createDirectories(parent)
    val temp = Files.createTempFile(parent, ".chunky-", ".html")
    try
      Files.writeString(temp, html, StandardCharsets.UTF_8)
      if overwrite then Files.move(temp, path.toNIO, StandardCopyOption.REPLACE_EXISTING)
      else Files.move(temp, path.toNIO)
    finally Files.deleteIfExists(temp)
  end writeHtml

  private case class Width(cg: ClusterGraph, capacity: Int, optimal: Boolean)
  private case class Arrangement(graph: ClusterGraph, capacity: Int, dense: Boolean = false)
  private case class SelectedTracks(tracks: IndexedSeq[Seq[Track]], confluent: Boolean)
  private case class SelectedEmbedding(embedding: ChainEmbedding, confluent: Boolean)

  private[io] val crossingMethods =
    IndexedSeq("sat", "portfolio", "ordering", "track-greedy", "greedy")
  private val heuristicMethods = Set("portfolio", "ordering", "track-greedy")

  private def settings(seconds: Int): ORTools.Settings =
    ORTools.defaults.copy(timeLimit = seconds.seconds, verbose = false)

  private def progress[A](label: String, out: PrintWriter)(work: => A): A =
    val started = System.nanoTime()
    out.println(s"$label started")
    out.flush()
    val timer = Executors.newSingleThreadScheduledExecutor((task: Runnable) =>
      val thread = new Thread(task, "chunky-progress")
      thread.setDaemon(true)
      thread
    )
    val ticker = timer.scheduleAtFixedRate(
      () => {
        out.println(s"$label: ${(System.nanoTime() - started) / 1000000000L}s elapsed"); out.flush()
      },
      10,
      10,
      TimeUnit.SECONDS
    )
    try work
    finally
      ticker.cancel(false)
      timer.shutdown()
      out.println(s"$label finished in ${(System.nanoTime() - started) / 1000000000L}s")
      out.flush()
  end progress

  private def heuristicWidth(g: SimpleGraph, out: PrintWriter): Option[Width] =
    val (cg = cg, c = c) =
      progress("Heuristic bucketwidth", out)(DrawingPipeline.heuristicWidth(g))
    out.println(s"Bucketwidth upper bound: $c (heuristic, not proven optimal)")
    Some(Width(cg, c, false))

  private def satWidth(
      g: SimpleGraph,
      options: Options,
      prompt: WizardPrompt,
      out: PrintWriter
  ): Either[String, Option[Width]] =
    var limit = options.bucketwidthTimeLimit.getOrElse(options.timeLimit)
    while true do
      progress("SAT bucketwidth", out)(Bucketwidth.solveBinSearchSat(g, settings(limit))) match
        case OptimizationResult.Optimal(result) =>
          out.println(s"Bucketwidth: ${result.c} (optimal)")
          return Right(Some(Width(result.cg, result.c, true)))
        case OptimizationResult.Feasible(result, lower) =>
          out.println(
            s"Bucketwidth upper bound: ${result.c}; lower bound: ${lower.toInt} (not proven optimal)"
          )
          return Right(Some(Width(result.cg, result.c, false)))
        case OptimizationResult.Infeasible =>
          return Left("Bucketwidth search reported infeasibility")
        case OptimizationResult.Unknown =>
          return Left("Bucketwidth search returned UNKNOWN")
        case OptimizationResult.Error(message) =>
          if !options.interactive then return Left(s"Bucketwidth search failed: $message")
          out.println(s"Bucketwidth search failed: $message")
          prompt.choose("Next action", IndexedSeq("retry", "heuristic", "skip"), "skip") match
            case Left(error)        => return Left(error)
            case Right("heuristic") => return Right(heuristicWidth(g, out))
            case Right("retry")     =>
              val suggested = math.min(Int.MaxValue.toLong, limit.toLong * 2).toInt
              prompt.integer("Time limit in seconds", 1, Int.MaxValue, suggested) match
                case Left(error)    => return Left(error)
                case Right(seconds) => limit = seconds
            case _ => return Left(s"Bucketwidth search skipped: $message")
    end while
    Left("Bucketwidth search did not produce a solution")
  end satWidth

  private def chooseWidth(
      g: SimpleGraph,
      options: Options,
      prompt: WizardPrompt,
      out: PrintWriter
  ): Either[String, Option[Width]] =
    val default = if g.numberOfVertices <= 150 then "sat" else "heuristic"
    prompt
      .choose("Bucketwidth", IndexedSeq("sat", "heuristic", "skip"), default, options.bucketwidth)
      .flatMap:
        case "skip"      => Right(None)
        case "heuristic" => Right(heuristicWidth(g, out))
        case "sat"       => satWidth(g, options, prompt, out)
        case other       => Left(s"Unknown bucketwidth method: $other")
  end chooseWidth

  private def satArrangement(
      g: SimpleGraph,
      capacity: Int,
      dense: Boolean,
      options: Options,
      prompt: WizardPrompt,
      out: PrintWriter
  ): Either[String, Arrangement] =
    BucketIntegrity.trivialArrangement(g, capacity) match
      case Some(cg) =>
        out.println("Bucket integrity: optimal (trivial arrangement); 0 long edges")
        return Right(Arrangement(cg, capacity, dense))
      case None => ()
    val heuristic =
      progress("Adaptive bucket-integrity heuristic", out)(DrawingPipeline.arrange(g, capacity))
    val validHint = BucketIntegrity.validSatHint(g, capacity, dense, heuristic)
    val initial = Option.when(validHint)(heuristic)
    if !validHint then
      out.println(
        "Heuristic does not satisfy the SAT bucket bound; no hint or fallback is available."
      )
    var limit = options.integrityTimeLimit.getOrElse(options.timeLimit)
    while true do
      val result = progress("SAT bucket integrity", out)(
        BucketIntegrity.sat(g, capacity, dense, settings(limit), initial)
      )
      result match
        case OptimizationResult.Optimal(cg) =>
          val scope = if dense then "optimal within dense bucket limit" else "optimal"
          out.println(s"Bucket integrity: $scope; ${cg.edgeRating.long} long edges")
          return Right(Arrangement(cg, capacity, dense))
        case OptimizationResult.Feasible(cg, _) =>
          val best = initial.filter(_.edgeRating.long < cg.edgeRating.long).getOrElse(cg)
          out.println(
            s"Bucket integrity: feasible, not proven optimal; ${best.edgeRating.long} long edges"
          )
          return Right(Arrangement(best, capacity, dense))
        case OptimizationResult.Unknown if initial.nonEmpty =>
          out.println(
            s"SAT returned UNKNOWN; using heuristic fallback with ${heuristic.edgeRating.long} long edges (not proven optimal)"
          )
          return Right(Arrangement(heuristic, capacity, dense))
        case failure =>
          val message = failure match
            case OptimizationResult.Infeasible => "INFEASIBLE"
            case OptimizationResult.Unknown    => "UNKNOWN"
            case OptimizationResult.Error(msg) => msg
            case _                             => sys.error("unexpected optimization result")
          if !options.interactive then return Left(s"SAT bucket integrity failed: $message")
          out.println(s"SAT bucket integrity did not produce a solution: $message")
          prompt.choose("Next action", IndexedSeq("retry", "adaptive", "skip"), "skip") match
            case Left(error)       => return Left(error)
            case Right("adaptive") =>
              out.println("Using adaptive arrangement without the dense restriction")
              return Right(Arrangement(heuristic, capacity, dense = false))
            case Right("retry") =>
              val suggested = math.min(Int.MaxValue.toLong, limit.toLong * 2).toInt
              prompt.integer("Time limit in seconds", 1, Int.MaxValue, suggested) match
                case Left(error)    => return Left(error)
                case Right(seconds) => limit = seconds
            case _ => return Left(s"SAT bucket integrity skipped: $message")
          end match
      end match
    end while
    Left("SAT bucket integrity did not produce a solution")
  end satArrangement

  private def chooseArrangement(
      in: GraphIO.ProtoGraph,
      facts: GraphInspection.GraphFacts,
      options: Options,
      prompt: WizardPrompt,
      out: PrintWriter
  ): Either[String, Arrangement] =
    val sizes = facts.buckets.sizes
    val complete = facts.buckets.state == GraphInspection.BucketState.Complete
    val contiguous = complete && sizes.keys.max.toLong - sizes.keys.min.toLong + 1 == sizes.size
    val largest = if complete then sizes.values.max else 0
    val reusable = contiguous && facts.buckets.capacity.forall(_ >= largest)
    if options.arrangement.contains("reuse") && !reusable then
      return Left(
        "Existing bucket assignments are incomplete, invalid, noncontiguous, or exceed capacity"
      )
    if options.arrangement.contains("reuse") && options.bucketwidth.exists(_ != "skip") then
      return Left("A bucketwidth search cannot be combined with --arrangement reuse")
    val reuse =
      if options.arrangement.contains("reuse") then Right(true)
      else if options.arrangement.nonEmpty || !reusable || options.bucketwidth.exists(_ != "skip")
      then Right(false)
      else
        prompt
          .choose("Existing buckets", IndexedSeq("reuse", "recalculate"), "reuse")
          .map(_ == "reuse")
    reuse.flatMap: useExisting =>
      if useExisting && options.dense.contains(true) then
        Left("--dense requires SAT bucket integrity; choose --arrangement sat")
      else if useExisting then
        val capacity = facts.buckets.capacity.orElse(options.capacity)
        val defaultCapacity = capacity.filter(_ >= largest).getOrElse(largest)
        val selected =
          if facts.buckets.capacity.isDefined && options.capacity.isEmpty then
            Right(defaultCapacity)
          else
            prompt.integer(
              "Bucket capacity",
              largest,
              Int.MaxValue,
              defaultCapacity,
              options.capacity
            )
        selected.map(c =>
          Arrangement(
            ClusterGraph.fromBuckets(in.simpleGraph, in.vertexAttributes.map(_.bucket)),
            c
          )
        )
      else
        for
          width <- chooseWidth(in.simpleGraph, options, prompt, out)
          maxCapacity = math.max((facts.vertices / 2) max 1, width.map(_.capacity).getOrElse(1))
          capacity <- prompt.integer(
            "Bucket capacity",
            1,
            maxCapacity,
            width.map(_.capacity).getOrElse(DrawingPipeline.defaultCapacity(in.simpleGraph)),
            options.capacity
          )
          _ = out.println(s"Bucket capacity: $capacity")
          _ = width
            .filter(_.capacity > capacity)
            .foreach: w =>
              if w.optimal then
                out.println(
                  "The chosen capacity is below the proven bucketwidth; long edges are unavoidable."
                )
              else
                out.println(
                  "The chosen capacity is below the heuristic upper bound; zero long edges are not guaranteed."
                )
          choices =
            if width.isDefined then IndexedSeq("width", "ordered", "adaptive", "sat")
            else IndexedSeq("adaptive", "sat")
          default =
            if width.exists(_.capacity <= capacity) then "width"
            else if facts.vertices <= 40 then "sat"
            else "adaptive"
          method <- prompt.choose("Bucket arrangement", choices, default, options.arrangement)
          arrangement <- method match
            case "width" =>
              width match
                case Some(w) if capacity >= w.capacity => Right(Arrangement(w.cg, capacity))
                case Some(_)                           =>
                  Left(
                    "Known width arrangement exceeds the selected capacity; choose ordered, adaptive, or sat"
                  )
                case None => Left("No bucketwidth arrangement is available")
            case "ordered" =>
              width match
                case Some(w) =>
                  val order = OrderedCC.orderFromBuckets(w.cg.mapping)
                  Right(
                    Arrangement(
                      DrawingPipeline.arrangeOrdered(in.simpleGraph, capacity, order),
                      capacity
                    )
                  )
                case None => Left("No bucketwidth ordering is available")
            case "adaptive" =>
              Right(
                Arrangement(
                  progress("Adaptive bucket arrangement", out)(
                    DrawingPipeline.arrange(in.simpleGraph, capacity)
                  ),
                  capacity
                )
              )
            case "sat" =>
              prompt
                .confirm("Use dense bucket assignment?", default = false, options.dense)
                .flatMap(dense =>
                  satArrangement(in.simpleGraph, capacity, dense, options, prompt, out)
                )
            case other => Left(s"Unknown bucket arrangement: $other")
          _ <- Either.cond(
            !options.dense.contains(true) || method == "sat",
            (),
            "--dense requires SAT bucket integrity"
          )
        yield arrangement
  end chooseArrangement

  private def heuristicOptimization(
      g: ClusterGraph,
      capacity: Int,
      dense: Boolean,
      out: PrintWriter
  ): ClusterGraph =
    val result =
      progress("Heuristic bucket optimization", out)(
        DrawingPipeline.optimizeHeuristic(g, capacity, dense)
      )
    out.println(s"Intra-bucket edges: ${g.edgeRating.intra} -> ${result.edgeRating.intra}")
    result
  end heuristicOptimization

  private def satOptimization(
      g: ClusterGraph,
      capacity: Int,
      dense: Boolean,
      options: Options,
      prompt: WizardPrompt,
      out: PrintWriter
  ): Either[String, ClusterGraph] =
    if g.numberOfEdges == 0 then
      out.println("Max-inner: optimal; no short edges to optimize")
      return Right(g)
    if !DrawingPipeline.fitsMaxInnerModel(g, capacity, dense) then
      val message =
        "Current arrangement cannot be used as a max-inner hint: it exceeds the model's bucket bound"
      if !options.interactive then return Left(message)
      out.println(message)
      return prompt
        .choose("Next action", IndexedSeq("heuristic", "skip"), "skip")
        .flatMap:
          case "heuristic" => Right(heuristicOptimization(g, capacity, dense, out))
          case _           => Left("Max-inner optimization skipped")
    end if
    var limit = options.maxInnerTimeLimit.getOrElse(options.timeLimit)
    while true do
      progress("SAT max-inner optimization", out)(
        Bucketwidth.maxInner(g, capacity, dense, settings(limit))
      ) match
        case OptimizationResult.Optimal(result) =>
          val cg = DrawingPipeline.compact(result.cg)
          if cg.edgeRating.intra < g.edgeRating.intra then
            return Left("SAT max-inner returned an optimum worse than its valid input")
          val scope =
            if dense then "optimal within dense bucket limit" else "optimal within bucket limit"
          out.println(s"Max-inner: $scope; ${cg.edgeRating.intra} intra-bucket edges")
          return Right(cg)
        case OptimizationResult.Feasible(result, _) =>
          val cg = DrawingPipeline.compact(result.cg)
          val best = if g.edgeRating.intra > cg.edgeRating.intra then g else cg
          out.println(
            s"Max-inner: feasible, not proven optimal; ${best.edgeRating.intra} intra-bucket edges"
          )
          return Right(best)
        case OptimizationResult.Unknown =>
          out.println(
            s"SAT returned UNKNOWN; using the input arrangement with ${g.edgeRating.intra} intra-bucket edges"
          )
          return Right(g)
        case failure =>
          val message = failure match
            case OptimizationResult.Infeasible => "INFEASIBLE"
            case OptimizationResult.Error(msg) => msg
            case _                             => sys.error("unexpected optimization result")
          if !options.interactive then return Left(s"SAT max-inner failed: $message")
          out.println(s"SAT max-inner did not produce a solution: $message")
          prompt.choose("Next action", IndexedSeq("retry", "heuristic", "skip"), "skip") match
            case Left(error)        => return Left(error)
            case Right("heuristic") => return Right(heuristicOptimization(g, capacity, dense, out))
            case Right("retry")     =>
              val suggested = math.min(Int.MaxValue.toLong, limit.toLong * 2).toInt
              prompt.integer("Time limit in seconds", 1, Int.MaxValue, suggested) match
                case Left(error)    => return Left(error)
                case Right(seconds) => limit = seconds
            case _ => return Left(s"SAT max-inner skipped: $message")
    end while
    Left("SAT max-inner did not produce a solution")
  end satOptimization

  private def chooseOptimization(
      g: ClusterGraph,
      capacity: Int,
      dense: Boolean,
      options: Options,
      prompt: WizardPrompt,
      out: PrintWriter
  ): Either[String, ClusterGraph] =
    prompt
      .choose(
        "Bucket optimization",
        IndexedSeq("heuristic", "sat", "none"),
        "heuristic",
        options.optimization
      )
      .flatMap:
        case "none"      => Right(g)
        case "heuristic" => Right(heuristicOptimization(g, capacity, dense, out))
        case "sat"       =>
          satOptimization(g, capacity min g.numberOfVertices, dense, options, prompt, out)
        case other => Left(s"Unknown optimization method: $other")
  end chooseOptimization

  private def solveConfluentTracks(
      g: ClusterGraph,
      options: Options,
      prompt: WizardPrompt,
      out: PrintWriter
  ): Either[String, SelectedTracks] =
    var limit = options.trackTimeLimit.getOrElse(options.timeLimit)
    while true do
      progress("Confluent track selection", out)(
        ConfluentLayout.solveTracks(g, settings(limit))
      ) match
        case OptimizationResult.Optimal(tracks) =>
          out.println(s"Confluent tracks: ${tracks.map(_.size).sum} (optimal)")
          return Right(SelectedTracks(tracks, true))
        case OptimizationResult.Feasible(tracks, bound) =>
          out.println(
            s"Confluent tracks: ${tracks.map(_.size).sum}; lower bound: $bound (not proven optimal)"
          )
          return Right(SelectedTracks(tracks, true))
        case failure =>
          val message = failure match
            case OptimizationResult.Infeasible => "INFEASIBLE"
            case OptimizationResult.Unknown    => "UNKNOWN"
            case OptimizationResult.Error(msg) => msg
            case _                             => sys.error("unexpected optimization result")
          if !options.interactive then return Left(s"Confluent track selection failed: $message")
          out.println(s"Confluent track selection failed: $message")
          prompt.choose("Next action", IndexedSeq("retry", "individual", "skip"), "skip") match
            case Left(error)         => return Left(error)
            case Right("individual") =>
              out.println("Using individual edges")
              return Right(SelectedTracks(ConfluentLayout.pseudoTracks(g), false))
            case Right("retry") =>
              val suggested = math.min(Int.MaxValue.toLong, limit.toLong * 2).toInt
              prompt.integer("Time limit in seconds", 1, Int.MaxValue, suggested) match
                case Left(error)    => return Left(error)
                case Right(seconds) => limit = seconds
            case _ => return Left(s"Confluent track selection skipped: $message")
          end match
    end while
    Left("Confluent track selection did not produce a solution")
  end solveConfluentTracks

  private def selectTracks(
      g: ClusterGraph,
      options: Options,
      prompt: WizardPrompt,
      out: PrintWriter
  ): Either[String, SelectedTracks] =
    prompt
      .confirm("Use confluent edges?", default = true, options.confluent)
      .flatMap: confluent =>
        if !confluent then
          if options.crossings.exists(heuristicMethods) then
            Left(s"${options.crossings.get} crossing minimization requires confluent edges")
          else Right(SelectedTracks(ConfluentLayout.pseudoTracks(g), false))
        else if options.crossings.contains("greedy") then
          Left("Greedy crossing minimization does not support confluent edges")
        else solveConfluentTracks(g, options, prompt, out)
  end selectTracks

  private def satCrossings(
      g: ClusterGraph,
      selected: SelectedTracks,
      balance: Boolean,
      options: Options,
      prompt: WizardPrompt,
      out: PrintWriter
  ): Either[String, SelectedEmbedding] =
    var limit = options.crossingTimeLimit.getOrElse(options.timeLimit)
    while true do
      progress("SAT crossing minimization", out)(
        Crossings(g, selected.tracks, balance).solveSat(settings(limit))
      ) match
        case OptimizationResult.Optimal((count, embedding)) =>
          out.println(s"Crossings: ${count.toInt} (optimal)")
          return Right(SelectedEmbedding(embedding, selected.confluent))
        case OptimizationResult.Feasible((count, embedding), bound) =>
          out.println(s"Crossings: ${count.toInt}; lower bound: $bound (not proven optimal)")
          return Right(SelectedEmbedding(embedding, selected.confluent))
        case failure =>
          val message = failure match
            case OptimizationResult.Infeasible => "INFEASIBLE"
            case OptimizationResult.Unknown    => "UNKNOWN"
            case OptimizationResult.Error(msg) => msg
            case _                             => sys.error("unexpected optimization result")
          if !options.interactive then return Left(s"SAT crossing minimization failed: $message")
          out.println(s"SAT crossing minimization failed: $message")
          val alternative = if selected.confluent then "individual-greedy" else "greedy"
          prompt.choose("Next action", IndexedSeq("retry", alternative, "skip"), "skip") match
            case Left(error)          => return Left(error)
            case Right(`alternative`) =>
              out.println("Using individual edges and greedy crossings")
              return Right(SelectedEmbedding(ConGreedy(g, verbose = false).mkEmbedding, false))
            case Right("retry") =>
              val suggested = math.min(Int.MaxValue.toLong, limit.toLong * 2).toInt
              prompt.integer("Time limit in seconds", 1, Int.MaxValue, suggested) match
                case Left(error)    => return Left(error)
                case Right(seconds) => limit = seconds
            case _ => return Left(s"SAT crossing minimization skipped: $message")
          end match
    end while
    Left("SAT crossing minimization did not produce a solution")
  end satCrossings

  private def selectCrossings(
      g: ClusterGraph,
      selected: SelectedTracks,
      options: Options,
      prompt: WizardPrompt,
      out: PrintWriter
  ): Either[String, SelectedEmbedding] =
    val choices =
      if selected.confluent then IndexedSeq("sat", "portfolio", "ordering", "track-greedy")
      else IndexedSeq("sat", "greedy")
    prompt
      .choose("Crossing minimization", choices, "sat", options.crossings)
      .flatMap:
        case method if method != "sat" && options.balance.contains(true) =>
          Left(s"--balance requires SAT crossing minimization, not $method")
        case "greedy" if selected.confluent =>
          Left("Greedy crossing minimization does not support confluent edges")
        case "greedy" =>
          val cg = ConGreedy(g, verbose = false)
          val emb = cg.mkEmbedding
          out.println(s"Crossings: ${cg.CROSSINGS_GLOBAL_DEBUG} (greedy)")
          Right(SelectedEmbedding(emb, false))
        case method if heuristicMethods(method) && !selected.confluent =>
          Left(s"$method crossing minimization requires confluent edges")
        case method if heuristicMethods(method) =>
          heuristicCrossings(g, selected, method, out)
        case "sat" =>
          prompt
            .confirm("Balance vertices between bucket sides?", default = true, options.balance)
            .flatMap(balance => satCrossings(g, selected, balance, options, prompt, out))
        case other => Left(s"Unknown crossing method: $other")
  end selectCrossings

  private def heuristicCrossings(
      g: ClusterGraph,
      selected: SelectedTracks,
      method: String,
      out: PrintWriter
  ): Either[String, SelectedEmbedding] =
    val label = s"$method crossing heuristic"
    try
      val (count, embedding) = progress(label, out):
        method match
          case "ordering" =>
            TrackOrdering.run(ConGreedy(g, verbose = false).mkEmbedding, selected.tracks)
          case "track-greedy" => TrackGreedy.run(g, selected.tracks)
          case _              => CrossingPortfolio.run(g, selected.tracks)
      out.println(s"Crossings: $count (${method})")
      Right(SelectedEmbedding(embedding, selected.confluent))
    catch case NonFatal(e) => Left(Option(e.getMessage).getOrElse(e.toString))
    end try
  end heuristicCrossings

  /** Returns an exit code; streams and prompts are injected for testing. */
  def run(args: Seq[String], prompt: WizardPrompt, out: PrintWriter, err: PrintWriter): Int =
    parse(args) match
      case Left(message) =>
        err.println(s"Error: $message")
        err.println(usage)
        err.flush()
        2
      case Right(None) =>
        out.println(usage)
        out.flush()
        0
      case Right(Some(options)) =>
        InputSelection.plan(options.input, options.output) match
          case Left(message) =>
            err.println(s"Error: $message")
            err.flush()
            1
          case Right(plan) =>
            var failures = 0
            for item <- plan.items do
              out.println(s"\nInput: ${item.input}")
              val report = GraphInspection.inspect(item.input)
              report.facts.foreach: facts =>
                out.println(s"Vertices: ${facts.vertices}; edges: ${facts.edges}")
                out.println(s"Degree: min ${facts.minDegree}; max ${facts.maxDegree}")
                out.println(
                  s"Components: ${facts.components}; isolated vertices: ${facts.isolatedVertices}"
                )
                out.println(
                  s"Bucket assignments: ${facts.buckets.state}; capacity: ${facts.buckets.capacity.fold("not set or invalid")(_.toString)}"
                )
              report.issues.foreach(i => out.println(s"${i.severity}: ${i.message}"))
              out.flush()
              val result =
                if !report.valid then Left("Invalid input graph")
                else
                  try
                    if os.isDir(item.output) then Left(s"Output is a directory: ${item.output}")
                    else if Files.exists(item.output.toNIO) && Files.isSameFile(
                        item.input.toNIO,
                        item.output.toNIO
                      )
                    then Left("Input and output refer to the same file")
                    else
                      val permission =
                        if !exists(item.output) then Right(false)
                        else if options.overwrite then Right(true)
                        else if !options.interactive then
                          Left(s"Output exists; pass --overwrite: ${item.output}")
                        else
                          prompt
                            .confirm(s"Output ${item.output} exists. Overwrite?", default = false)
                            .flatMap:
                              case true  => Right(true)
                              case false => Left("Skipped by user")
                      for
                        overwrite <- permission
                        in = GraphIO.readGv(item.input)
                        arrangement <- chooseArrangement(in, report.facts.get, options, prompt, out)
                        _ <- Either.cond(
                          arrangement.graph.numberOfClusters >= 2,
                          (),
                          "Single-bucket drawings are not supported yet"
                        )
                        parts = ClusterGraph.stripLongEdges(arrangement.graph)
                        optimized <- chooseOptimization(
                          parts.graph,
                          arrangement.capacity,
                          arrangement.dense,
                          options,
                          prompt,
                          out
                        )
                        _ <- Either.cond(
                          optimized.numberOfClusters >= 2,
                          (),
                          "Single-bucket drawings are not supported yet"
                        )
                        tracks <- selectTracks(optimized, options, prompt, out)
                        embedding <- selectCrossings(optimized, tracks, options, prompt, out)
                        safeGeometry <- prompt.confirm(
                          "Use safe geometry?",
                          default = false,
                          options.safeGeometry
                        )
                        style <- prompt.choose(
                          "Drawing style",
                          IndexedSeq("input", "default"),
                          "input",
                          options.style
                        )
                        labelMode <- prompt.choose(
                          "Vertex labels",
                          IndexedSeq("input", "id-fallback", "none"),
                          "input",
                          options.labels
                        )
                        drawingOptions = DrawingPipeline.DrawingOptions(
                          safeGeometry = safeGeometry,
                          inputStyles = style == "input",
                          labels = labelMode match
                            case "input"       => DrawingPipeline.Labels.Input
                            case "id-fallback" => DrawingPipeline.Labels.IdFallback
                            case _             => DrawingPipeline.Labels.None
                        )
                        _ =
                          if embedding.confluent && drawingOptions.inputStyles && report.facts.get.edgeColors.any
                          then
                            out.println(
                              "Warning: confluent edges may not preserve individual edge colors."
                            )
                        _ =
                          val labels = DrawingPipeline.vertexLabels(in, drawingOptions.labels)
                          if parts.longEdges.exists(e =>
                              labels(e.from).isEmpty || labels(e.to).isEmpty
                            )
                          then
                            out.println(
                              "Warning: missing vertex labels make some long-edge annotations unusable."
                            )
                        html = progress("Drawing", out)(
                          DrawingPipeline.render(
                            in,
                            embedding.embedding,
                            parts.longEdges,
                            item.input.baseName,
                            embedding.confluent,
                            drawingOptions
                          )
                        )
                      yield
                        writeHtml(item.output, html, overwrite)
                        out.println(s"Wrote: ${item.output}")
                      end for
                  catch case NonFatal(e) => Left(Option(e.getMessage).getOrElse(e.toString))
              result match
                case Left(message) =>
                  failures += 1
                  err.println(s"Failed ${item.input}: $message")
                case Right(_) => ()
              out.flush()
              err.flush()
            end for
            out.println(
              s"Drawing complete: ${plan.items.size - failures} written; $failures failed or skipped."
            )
            out.flush()
            if failures == 0 then 0 else 1
        end match
    end match
  end run

  def main(args: Array[String]): Unit =
    val interactive = !args.contains("--non-interactive")
    val out = new PrintWriter(System.out, true)
    val err = new PrintWriter(System.err, true)
    val status =
      if interactive && System.console() != null then
        val terminal = TerminalBuilder.builder().system(true).build()
        try
          run(args.toIndexedSeq, WizardPrompt.fromTerminal(terminal, interactive = true), out, err)
        finally terminal.close()
      else
        val input = new BufferedReader(new InputStreamReader(System.in))
        run(args.toIndexedSeq, new WizardPrompt(input, out, interactive), out, err)
    if status != 0 then sys.exit(status)
  end main
end Chunky
