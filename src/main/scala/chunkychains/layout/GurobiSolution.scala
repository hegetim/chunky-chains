package chunkychains
package layout

import upickle.default.*
import collection.mutable

import GurobiSolution.*

@main def gurobi2csv(inPath: os.Path) =
  if !os.isDir(inPath) then sys.error(s"$inPath is not a directory")

  val results =
    mutable.ArrayBuffer("file;mode;solver;status;c;obj;bound;runtime")

  for file <- os.list(inPath).filter(_.ext == "json") do
    val fn = parseFileName(file.baseName)
    val json = os.read(file)
    val info = SolutionInfo(read[ujson.Value](json))
    results += s"${fn.input};${fn.mode};${fn.solver};${info.showStatus};${fn.c};${info.objVal};${info.objBound};${info.runtime}"

  println(results.mkString("\n"))
end gurobi2csv

object GurobiSolution:
  case class SolutionInfo(
      Status: Int,
      Runtime: Double,
      ObjVal: Double,
      ObjBound: Double
  ) derives ReadWriter:
    def showStatus = Status match
      case 2         => "optimal"
      case 3 | 4 | 5 => "infeasible_or_unbounded"
      case 6         => "cutoff"
      case 9         => "time_limit"
      case x         => s"status code $x"

    inline def status = Status
    inline def runtime = Runtime
    inline def objVal = ObjVal
    inline def objBound = ObjBound
  end SolutionInfo

  object SolutionInfo:
    def apply(json: ujson.Value) = read[SolutionInfo](json("SolutionInfo"))

  case class ResultVar(VarName: String, X: Double) derives ReadWriter

  def gurobiVars(result: ujson.Value) =
    val res = mutable.HashMap.empty[String, Double]
    for ResultVar(name, x) <- result("Vars").arr.map(read[ResultVar](_)) do
      res += name -> x
    res

  def parseFileName(s: String) = s match
    case s"${input}_c${c}_${mode}-${solver}" =>
      (input = input, c = c.toInt, mode = mode, solver = solver)

  // todo: reassemble solution...
end GurobiSolution
