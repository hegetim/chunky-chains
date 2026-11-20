// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package optimize

import io.GraphIO
import core.{SimpleGraph, ClusterGraph}

import upickle.default.*
import collection.mutable

import GurobiSolution.*

@main def gurobi2csv(inPath: os.Path) =
  if !os.isDir(inPath) then sys.error(s"$inPath is not a directory")

  val results = mutable.ArrayBuffer("file;mode;solver;status;c;obj;bound;runtime")

  for file <- os.list(inPath).filter(_.ext == "json") do
    val fn = parseFileName(file.baseName)
    val json = os.read(file)
    val info = SolutionInfo(read[ujson.Value](json))
    results += s"${fn.input};${fn.mode};${fn.solver};${info.showStatus};${fn.c};${info.objVal};${info.objBound};${info.runtime}"

  println(results.mkString("\n"))
end gurobi2csv

@main def gurobi2gv(graphPath: os.Path, solPath: os.Path, out: os.Path) =
  val in = GraphIO.readGv(graphPath)
  val vars = gurobiVars(read[ujson.Value](os.read(solPath)))
  val (cg, c) = xVars2cg(in.simpleGraph, vars.toSeq)
  in.graphAttributes += "bucketCap" -> c.toString
  val dot = GraphIO.writeGv(cg, in.vertexAttributes, in.edgeAttributes, in.graphAttributes)
  os.write.over(out, dot)

@main def highs2csv(inPath: os.Path) =
  if !os.isDir(inPath) then sys.error(s"$inPath is not a directory")

  val results = mutable.ArrayBuffer("file;mode;solver;status;c;obj")

  for file <- os.list(inPath).filter(_.ext == "sol") do
    val fn = parseFileName(file.baseName)
    val (status = status, obj = obj, vars = _) = parseHighs(os.read(file).linesIterator)
    results += s"${fn.input};${fn.mode};${fn.solver};$status;${fn.c};$obj"

  println(results.mkString("\n"))
end highs2csv

@main def highsRuntimes(inPath: os.Path) =
  if !os.isDir(inPath) then sys.error(s"$inPath is not a directory")

  val results = mutable.ArrayBuffer("file;runtime")

  for
    file <- os.list(inPath).filter(_.ext == "out")
    (name, runtime) <- parseHighsLog(os.read(file).linesIterator)
  do results += s"$name;$runtime"

  println(results.mkString("\n"))
end highsRuntimes

object GurobiSolution:
  case class SolutionInfo(
      Status: Int,
      Runtime: Double,
      ObjVal: Option[Double] = None,
      ObjBound: Option[Double] = None
  ) derives ReadWriter:
    def showStatus = Status match
      case 2         => "optimal"
      case 3 | 4 | 5 => "infeasible_or_unbounded"
      case 6         => "cutoff"
      case 9         => "time_limit"
      case 11        => "interrupted"
      case x         => s"status code $x"

    inline def status = Status
    inline def runtime = Runtime
    inline def objVal = ObjVal.fold("n/a")(_.toString)
    inline def objBound = ObjBound.fold("n/a")(_.toString)
  end SolutionInfo

  object SolutionInfo:
    def apply(json: ujson.Value) = read[SolutionInfo](json("SolutionInfo"))

  case class ResultVar(VarName: String, X: Double) derives ReadWriter

  def gurobiVars(result: ujson.Value) =
    val res = mutable.HashMap.empty[String, Double]
    for ResultVar(name, x) <- result("Vars").arr.map(read[ResultVar](_)) do res += name -> x
    res

  def xVars2cg(g: SimpleGraph, vars: Seq[(String, Double)]) =
    val clustering = Array.fill(g.numberOfVertices)(-1)
    val bucketSizes = mutable.Map.empty[Int, Int].withDefaultValue(0)
    for (name, value) <- vars if value.toInt > 0 do
      name match
        case s"x${ii}_${vv}" =>
          val (i, v) = (ii.toInt, vv.toInt)
          assert(clustering(v) == -1)
          clustering(v) = i
          bucketSizes(i) += 1
        case _ => // ignore other vars
    val c = bucketSizes.values.max
    (cg = ClusterGraph.fromBuckets(g, clustering.wrap), c = c)
  end xVars2cg

  def parseFileName(s: String) = s match
    case s"${input}_c${c}_${mode}-${solver}" =>
      (input = input, c = c.toInt, mode = mode, solver = solver)

  def parseHighs(lines: Iterator[String]) =
    var status = -1
    var objective = -1.0
    val vars = mutable.HashMap.empty[String, Double]
    lines.foreach:
      case s"#$_"               => // comment
      case "Optimal"            => status = 0
      case "Time limit reached" => status = 1
      case "Infeasible"         => status = 2
      case s"Objective $d"      => objective = d.toDouble
      case s"$name $x $_"       => vars += name -> x.toDouble
      case _                    => // ignore
    assert(status > -1, "unsupported status")
    assert(status == 2 || objective > -1e-6, "no objective for feasible model")
    assert(status == 2 || vars.nonEmpty, "empty vars for feasible model")
    val readableStatus = status match
      case 0 => "optimal"
      case 1 => "time_limit"
      case 2 => "infeasible_or_unbounded"
      case x => s"status code $x"
    (status = readableStatus, obj = objective, vars = vars)
  end parseHighs

  private val modelLine = """\s+Model\s+(\S+)""".r
  private val timingLine = """\s+Timing\s+(\d+(?:\.\d*)?)""".r
  def parseHighsLog(lines: Iterator[String]) =
    val runtimes = mutable.HashMap.empty[String, Double]
    var model = ""
    var runtime = -1.0
    lines.foreach:
      case line @ modelLine(name) =>
        assert(model == "", s"$line\n! model name clash »$model«")
        model = name
        runtime = -1.0
      case line @ timingLine(time) =>
        assert(model != "", "timing line without prior model line")
        assert(runtime == -1, s"$line\n! timing clash »$runtime«")
        runtime = time.toDouble
        runtimes += model -> runtime
        model = ""
      case _ => // ignore all other lines
    runtimes.toMap
  end parseHighsLog
end GurobiSolution
