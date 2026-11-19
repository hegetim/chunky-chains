// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.io

import chunkychains.core.{ClusterGraph, SimpleGraph}
import chunkychains.layout.OrderedCC
import chunkychains.optimize.{BucketIntegrity, Bucketwidth, OptimizationResult, ORTools}
import java.io.{BufferedReader, InputStreamReader, PrintWriter}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, LinkOption, StandardCopyOption}
import java.util.concurrent.{Executors, TimeUnit}
import org.jline.terminal.TerminalBuilder
import scala.concurrent.duration.*
import scala.util.control.NonFatal

/** Initial interactive drawing path. Solver and confluent options will follow. */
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
      integrityTimeLimit: Option[Int]
  )

  private val usage = """Usage: chunky [OPTIONS] INPUT
    |Draw one .gv file or each .gv file in a directory.
    |Drawing currently uses non-confluent greedy crossings.
    |
    |  -o, --output PATH           HTML file, or directory for a directory input
    |  --bucketwidth METHOD        sat, heuristic, or skip
    |  --arrangement METHOD        reuse, width, ordered, adaptive, or sat
    |  --capacity N                Bucket capacity (skip capacity prompt)
    |  --dense / --no-dense       Enable/disable dense SAT bucket integrity
    |  --time-limit SECONDS        Default per-solver-call limit (default: 1800)
    |  --bucketwidth-time-limit S  Override the bucketwidth SAT limit
    |  --integrity-time-limit S    Override the bucket-integrity SAT limit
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
      else if !positionalOnly && Seq(
          "--time-limit",
          "--bucketwidth-time-limit",
          "--integrity-time-limit"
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
                timeouts.get("--integrity-time-limit")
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
  ): Either[String, ClusterGraph] =
    BucketIntegrity.trivialArrangement(g, capacity) match
      case Some(cg) =>
        out.println("Bucket integrity: optimal (trivial arrangement); 0 long edges")
        return Right(cg)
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
          return Right(cg)
        case OptimizationResult.Feasible(cg, _) =>
          val best = initial.filter(_.edgeRating.long < cg.edgeRating.long).getOrElse(cg)
          out.println(
            s"Bucket integrity: feasible, not proven optimal; ${best.edgeRating.long} long edges"
          )
          return Right(best)
        case OptimizationResult.Unknown if initial.nonEmpty =>
          out.println(
            s"SAT returned UNKNOWN; using heuristic fallback with ${heuristic.edgeRating.long} long edges (not proven optimal)"
          )
          return Right(heuristic)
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
              return Right(heuristic)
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
  ): Either[String, ClusterGraph] =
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
        selected.map(_ =>
          ClusterGraph.fromBuckets(in.simpleGraph, in.vertexAttributes.map(_.bucket))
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
          cg <- method match
            case "width" =>
              width match
                case Some(w) if capacity >= w.capacity => Right(w.cg)
                case Some(_)                           =>
                  Left(
                    "Known width arrangement exceeds the selected capacity; choose ordered, adaptive, or sat"
                  )
                case None => Left("No bucketwidth arrangement is available")
            case "ordered" =>
              width match
                case Some(w) =>
                  val order = OrderedCC.orderFromBuckets(w.cg.mapping)
                  Right(DrawingPipeline.arrangeOrdered(in.simpleGraph, capacity, order))
                case None => Left("No bucketwidth ordering is available")
            case "adaptive" =>
              Right(
                progress("Adaptive bucket arrangement", out)(
                  DrawingPipeline.arrange(in.simpleGraph, capacity)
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
        yield cg
  end chooseArrangement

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
                        cg <- chooseArrangement(in, report.facts.get, options, prompt, out)
                        _ <- Either.cond(
                          cg.numberOfClusters >= 2,
                          (),
                          "Single-bucket drawings are not supported yet"
                        )
                        html = progress("Drawing", out)(
                          DrawingPipeline.html(in, cg, item.input.baseName)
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
