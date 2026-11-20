// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

//> using dep com.lihaoyi::os-lib:0.11.8
//> using options "-deprecation"

import collection.mutable
import Model.*, Parse.*

@main def run(
    jobname: String,
    basics: os.Path,
    heuristics: os.Path,
    gurobi: os.Path,
    highsSolutions: os.Path,
    highsRuntime: os.Path,
    bucketwidth: os.Path
) =
  val highsRt = (for
    line <- os.read(highsRuntime).linesIterator
    x <- highsRtLine(line)
  yield s"${x.file}/${x.c}" -> x.runtime).toMap

  val highsRecords = (for
    line <- os.read(highsSolutions).linesIterator
    x <- highsSolLine(line)
    key = s"${x.file}/${x.c}"
  yield key -> BySolver(x.isOptimal, x.objective, highsRt(key))).toMap

  val gurobiRecords = (for
    line <- os.read(gurobi).linesIterator
    x <- gurobiLine(line)
  yield s"${x.file}/${x.c}" -> x.record).toMap

  val heuristicsRecords = (for
    line <- os.read(heuristics).linesIterator
    x <- heuristicsLine(line)
  yield s"${x.file}/${x.mode}/${x.c}" -> x.record).toMap

  val bwRecords = (for
    line <- os.read(bucketwidth).linesIterator
    x <- bucketwidthLine(line)
  yield x.file -> x.record).toMap

  val data = (for
    line <- os.read(basics).linesIterator
    x <- basicsLine(line)
    c4 = ByCap(
      gurobi = gurobiRecords(s"${x.file}/4"),
      highs = highsRecords(s"${x.file}/4"),
      cmk = heuristicsRecords(s"${x.file}/cmk/4"),
      pca = heuristicsRecords(s"${x.file}/pca/4"),
      nchc = heuristicsRecords(s"${x.file}/nchc/4"),
      cmk_star = heuristicsRecords(s"${x.file}/cmk*/4"),
      pca_star = heuristicsRecords(s"${x.file}/pca*/4"),
      nchc_star = heuristicsRecords(s"${x.file}/nchc*/4")
    )
    c8 = Option.when(x.n > 16):
      ByCap(
        gurobi = gurobiRecords(s"${x.file}/8"),
        highs = highsRecords(s"${x.file}/8"),
        cmk = heuristicsRecords(s"${x.file}/cmk/8"),
        pca = heuristicsRecords(s"${x.file}/pca/8"),
        nchc = heuristicsRecords(s"${x.file}/nchc/8"),
        cmk_star = heuristicsRecords(s"${x.file}/cmk*/8"),
        pca_star = heuristicsRecords(s"${x.file}/pca*/8"),
        nchc_star = heuristicsRecords(s"${x.file}/nchc*/8")
      )
    c12 = Option.when(x.n > 24):
      ByCap(
        gurobi = gurobiRecords(s"${x.file}/12"),
        highs = highsRecords(s"${x.file}/12"),
        cmk = heuristicsRecords(s"${x.file}/cmk/12"),
        pca = heuristicsRecords(s"${x.file}/pca/12"),
        nchc = heuristicsRecords(s"${x.file}/nchc/12"),
        cmk_star = heuristicsRecords(s"${x.file}/cmk*/12"),
        pca_star = heuristicsRecords(s"${x.file}/pca*/12"),
        nchc_star = heuristicsRecords(s"${x.file}/nchc*/12")
      )
    bw = bwRecords(x.file)
  yield PerGraph(x.file, x.n, x.m, x.delta, x.diam, c4, c8, c12, bw)).toSeq

  val rainbowPlot = data
    .map(x => s"${x.n}\t${x.m}\t${x.color}")
    .mkString("n\tm\tcolor\n", "\n", "\n")
  os.write.over(os.pwd / s"basics-$jobname.dat", rainbowPlot)

  val cmlScatterPlot = data
    .map(x =>
      Seq(
        x.m,
        if x.c4.anyOpt then "nan" else (x.m - x.c4.bestObj).toString,
        x.c8.filter(!_.anyOpt).fold("nan")(c8 => (x.m - c8.bestObj).toString),
        x.c12.filter(!_.anyOpt).fold("nan")(c12 => (x.m - c12.bestObj).toString),
        if x.c4.anyOpt then x.m - x.c4.bestObj else "nan",
        x.c8.filter(_.anyOpt).fold("nan")(c8 => (x.m - c8.bestObj).toString),
        x.c12.filter(_.anyOpt).fold("nan")(c12 => (x.m - c12.bestObj).toString)
      )
    )
    .toSet
    .map(_.mkString("\t"))
    .mkString("m\tc4h\tc8h\tc12h\tc4o\tc8o\tc12o\n", "\n", "\n")
  os.write.over(os.pwd / s"cml-$jobname.dat", cmlScatterPlot)

  val bwScatterPlot = data
    .map(x =>
      Seq(
        x.n,
        x.m,
        x.bw.objective,
        if x.bw.isOptimal then x.bw.objective else "nan",
        if !x.bw.isOptimal then x.bw.objective else "nan"
      )
    )
    .toSet
    .map(_.mkString("\t"))
    .mkString("n\tm\tbw\topt\theur\n", "\n", "\n")
  os.write.over(os.pwd / s"bw-$jobname.dat", bwScatterPlot)

  val cmlHistogram =
    val hist = mutable.Map(
      "c4l0" -> 0,
      "c8l0" -> 0,
      "c12l0" -> 0,
      "c4lso" -> 0,
      "c4lsh" -> 0,
      "c8lso" -> 0,
      "c8lsh" -> 0,
      "c12lso" -> 0,
      "c12lsh" -> 0,
      "c4llo" -> 0,
      "c4llh" -> 0,
      "c8llo" -> 0,
      "c8llh" -> 0,
      "c12llo" -> 0,
      "c12llh" -> 0
    )
    for x <- data do
      (x.m - x.c4.bestObj, x.c4.anyOpt) match
        case (0, _)                => hist("c4l0") += 1
        case (l, true) if l <= 10  => hist("c4lso") += 1
        case (l, false) if l <= 10 => hist("c4lsh") += 1
        case (l, true)             => hist("c4llo") += 1
        case (l, false)            => hist("c4llh") += 1
      x.c8.map(c8 => (x.m - c8.bestObj, c8.anyOpt)) match
        case Some(0, _)                => hist("c8l0") += 1
        case Some(l, true) if l <= 10  => hist("c8lso") += 1
        case Some(l, false) if l <= 10 => hist("c8lsh") += 1
        case Some(l, true)             => hist("c8llo") += 1
        case Some(l, false)            => hist("c8llh") += 1
        case _                         => // ignore
      x.c12.map(c12 => (x.m - c12.bestObj, c12.anyOpt)) match
        case Some(0, _)                => hist("c12l0") += 1
        case Some(l, true) if l <= 10  => hist("c12lso") += 1
        case Some(l, false) if l <= 10 => hist("c12lsh") += 1
        case Some(l, true)             => hist("c12llo") += 1
        case Some(l, false)            => hist("c12llh") += 1
        case _                         => // ignore
    end for
    // format: off
    s"""{(0,${hist("c4l0")}) (1,0) (2,0) (4,${hist("c4lso")}) (5,0) (6,0) (8,${hist("c4llo")}) (9,0) (10,0)};
       |{(0,0) (1,0) (2,0) (4,${hist("c4lsh")}) (5,0) (6,0) (8,${hist("c4llh")}) (9,0) (10,0)};
       |
       |{(0,0) (1,${hist("c8l0")}) (2,0) (4,0) (5,${hist("c8lso")}) (6,0) (8,0) (9,${hist("c8llo")}) (10,0)};
       |{(0,0) (1,0) (2,0) (4,0) (5,${hist("c8lsh")}) (6,0) (8,0) (9,${hist("c8llh")}) (10,0)};
       |
       |{(0,0) (1,0) (2,${hist("c12l0")}) (4,0) (5,0) (6,${hist("c12lso")}) (8,0) (9,0) (10,${hist("c12llo")})};
       |{(0,0) (1,0) (2,0) (4,0) (5,0) (6,${hist("c12lsh")}) (8,0) (9,0) (10,${hist("c12llh")})};
       |""".stripMargin
    // format: on
  end cmlHistogram
  os.write.over(os.pwd / s"cml-hist-$jobname.txt", cmlHistogram)

  val bwHistogram =
    val opt = data.map(_.bw).filter(_.isOptimal).groupMapReduce(_.objective)(_ => 1)(_ + _)
    val heur = data.map(_.bw).filter(!_.isOptimal).groupMapReduce(_.objective)(_ => 1)(_ + _)
    val keys = opt.keySet ++ heur.keySet
    val (min, max) = keys.min -> keys.max
    (min to max)
      .map(bw => s"$bw\t${opt.getOrElse(bw, 0)}\t${heur.getOrElse(bw, 0)}")
      .mkString("bw\topt\theur\n", "\n", "\n")
  os.write.over(os.pwd / s"bw-hist-$jobname.dat", bwHistogram)

  val cmlkBoxPlot =
    val cmlk = data
      .flatMap: x =>
        Seq((x, 4, x.c4)) ++ x.c8.map(c8 => (x, 8, c8)) ++ x.c12.map(c12 => (x, 12, c12))
      .groupMap((x, c, _) => x.k.map(k => k -> c))((x, _, z) => (x.m - z.bestObj).toDouble / x.m)
      .collect:
        case (Some((k, c)), xs) =>
          val s = Statistics(xs)
          (k, c) ->
            (s"lower whisker=${s.min},lower quartile=${s.q1},median=${s.q2},"
              + s"upper quartile=${s.q3},upper whisker=${s.max}")
    if cmlk.nonEmpty then
      s"""\\addplot+[boxplot prepared={draw position=1,${cmlk(3 -> 4)}}] coordinates {};
         |\\addplot+[boxplot prepared={draw position=2,${cmlk(3 -> 8)}}] coordinates {};
         |\\addplot+[boxplot prepared={draw position=3,${cmlk(3 -> 12)}}] coordinates {};
         |
         |\\addplot+[boxplot prepared={draw position=5,${cmlk(5 -> 4)}}] coordinates {};
         |\\addplot+[boxplot prepared={draw position=6,${cmlk(5 -> 8)}}] coordinates {};
         |\\addplot+[boxplot prepared={draw position=7,${cmlk(5 -> 12)}}] coordinates {};
         |
         |\\addplot+[boxplot prepared={draw position=9,${cmlk(7 -> 4)}}] coordinates {};
         |\\addplot+[boxplot prepared={draw position=10,${cmlk(7 -> 8)}}] coordinates {};
         |\\addplot+[boxplot prepared={draw position=11,${cmlk(7 -> 12)}}] coordinates {};
         |""".stripMargin
    else ""
    end if
  end cmlkBoxPlot
  os.write.over(os.pwd / s"cmlk-$jobname.txt", cmlkBoxPlot)

  val heuristicsBoxPlot =
    def tpe(m: Int, bc: ByCap) = if bc.bestObj == m then 0 else if bc.anyOpt then 1 else 2
    val heur = data
      .flatMap: x =>
        Seq((x.m, tpe(x.m, x.c4), x.c4))
          ++ x.c8.map(c8 => (x.m, tpe(x.m, c8), c8))
          ++ x.c12.map(c12 => (x.m, tpe(x.m, c12), c12))
      .flatMap: (m, tpe, cx) =>
        Seq(
          (tpe, "gurobi") -> (cx.bestObj - cx.gurobi.objective).toDouble / m,
          (tpe, "highs") -> (cx.bestObj - cx.highs.objective).toDouble / m,
          (tpe, "cmk") -> (cx.bestObj - cx.cmk.objective).toDouble / m,
          (tpe, "pca") -> (cx.bestObj - cx.pca.objective).toDouble / m,
          (tpe, "nchc") -> (cx.bestObj - cx.nchc.objective).toDouble / m,
          (tpe, "cmk*") -> (cx.bestObj - cx.cmk_star.objective).toDouble / m,
          (tpe, "pca*") -> (cx.bestObj - cx.pca_star.objective).toDouble / m,
          (tpe, "nchc*") -> (cx.bestObj - cx.nchc_star.objective).toDouble / m
        )
      .groupMap(_._1)(_._2)
    val bp = heur.view.mapValues: xs =>
      val s = Statistics(xs)
      s"lower whisker=${s.min},lower quartile=${s.q1},median=${s.q2},"
        + s"upper quartile=${s.q3},upper whisker=${s.max}"
    s"""% l=0 (${heur(0, "gurobi").length} instances)
       |\\addplot+[boxplot prepared={draw position=1,${bp(0 -> "cmk")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=2,${bp(0 -> "nchc")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=3,${bp(0 -> "pca")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=4,${bp(0 -> "cmk*")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=5,${bp(0 -> "nchc*")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=6,${bp(0 -> "pca*")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=7,${bp(0 -> "gurobi")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=8,${bp(0 -> "highs")}}] coordinates {};
       |% opt, l>0 (${heur(1, "gurobi").length} instances)
       |\\addplot+[boxplot prepared={draw position=10,${bp(1 -> "cmk")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=11,${bp(1 -> "nchc")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=12,${bp(1 -> "pca")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=13,${bp(1 -> "cmk*")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=14,${bp(1 -> "nchc*")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=15,${bp(1 -> "pca*")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=16,${bp(1 -> "gurobi")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=17,${bp(1 -> "highs")}}] coordinates {};
       |% no opt (${heur(2, "gurobi").length} instances)
       |\\addplot+[boxplot prepared={draw position=19,${bp(2 -> "cmk")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=20,${bp(2 -> "nchc")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=21,${bp(2 -> "pca")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=22,${bp(2 -> "cmk*")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=23,${bp(2 -> "nchc*")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=24,${bp(2 -> "pca*")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=25,${bp(2 -> "gurobi")}}] coordinates {};
       |\\addplot+[boxplot prepared={draw position=26,${bp(2 -> "highs")}}] coordinates {};
       |""".stripMargin
  end heuristicsBoxPlot
  os.write.over(os.pwd / s"heur-$jobname.txt", heuristicsBoxPlot)

  val runtimePlot =
    val rt = data
      .flatMap(x => Seq(x.c4) ++ x.c8 ++ x.c12)
      .flatMap(_.bySolvers)
      .groupMap(_._1)(_._2.runtime)
      .view
      .mapValues(Statistics(_))
    val keys = rt.keys.toSeq
    (0 to 1000)
      .map(_ / 1000.0)
      .map: q =>
        keys
          .map: key =>
            val res = rt(key).quantile(q)
            if key == "gurobi" || key == "highs" then if res >= 3600 then "nan" else res.toString
            else res.toString
          .mkString(s"$q\t", "\t", "")
      .mkString(("x" +: keys).mkString("", "\t", "\n"), "\n", "\n")
  end runtimePlot
  os.write.over(os.pwd / s"runtime-$jobname.dat", runtimePlot)

  val bwRuntimePlot =
    val rt = Statistics(data.map(_.bw.runtime))
    (0 to 1000)
      .map(_ / 1000.0)
      .map: q =>
        val res = rt.quantile(q)
        s"$q\t${if res >= 3600 then "nan" else res}"
      .mkString("x\tbw\n", "\n", "\n")
  os.write.over(os.pwd / s"bw-runtime-$jobname.dat", bwRuntimePlot)
end run

object Model:
  case class PerGraph(
      name: String,
      n: Int,
      m: Int,
      delta: Int,
      diam: Int,
      c4: ByCap,
      c8: Option[ByCap],
      c12: Option[ByCap],
      bw: BySolver
  ):
    def color = List(c4.anyOpt, c8.fold(true)(_.anyOpt), c12.fold(true)(_.anyOpt)).count(x => x)
    def k = name match
      case s"k${k}_n$_" => k.toIntOption
      case _            => None
  end PerGraph

  case class ByCap(
      gurobi: BySolver,
      highs: BySolver,
      cmk: BySolver,
      pca: BySolver,
      nchc: BySolver,
      cmk_star: BySolver,
      pca_star: BySolver,
      nchc_star: BySolver
  ):
    def anyOpt = Tuple.fromProductTyped(this).toList.exists(_.isOptimal)
    def bestObj = Tuple.fromProductTyped(this).toList.map(_.objective).max
    def bySolvers = Seq("cmk" -> cmk, "pca" -> pca, "nchc" -> nchc)
      ++ Seq("cmk*" -> cmk_star, "pca*" -> pca_star, "nchc*" -> nchc_star)
      ++ Seq("gurobi" -> gurobi, "highs" -> highs)
  end ByCap

  case class BySolver(isOptimal: Boolean, objective: Int, runtime: Double)
end Model

object Parse:
  def basicsLine(line: String) = line match
    case "file;n;m;max-deg;diam"     => None // ignore header
    case s"$file;$n;$m;$delta;$diam" =>
      Some((file = file, n = n.toInt, m = m.toInt, delta = delta.toInt, diam = diam.toInt))
    case _ =>
      println(s"not in basic format: $line")
      None

  def gurobiLine(line: String) = line match
    case "file;mode;solver;status;c;obj;bound;runtime" | ""   => None // ignore header / empty
    case s"$file;$_;gurobi;$status;$c;$objective;$_;$runtime" =>
      val obj =
        if status == "optimal" || status == "time_limit" then objective.toDouble.round.toInt else -1
      Some:
        (file = file, c = c.toInt, record = BySolver(status == "optimal", obj, runtime.toDouble))
    case _ =>
      println(s"not in gurobi format: $line")
      None

  def highsSolLine(line: String) = line match
    case "file;mode;solver;status;c;obj" | ""    => None // ignore header and empty lines
    case s"$file;$_;highs;$status;$c;$objective" =>
      val obj = objective.toDouble.round.toInt
      Some((file = file, c = c.toInt, isOptimal = status == "optimal", objective = obj))
    case _ =>
      println(s"not in highs solution format: $line")
      None

  def highsRtLine(line: String) = line match
    case "file;runtime" | ""     => None // ignore header and empty lines
    case s"${file}_c$c;$runtime" => Some((file = file, c = c.toInt, runtime = runtime.toDouble))
    case _                       =>
      println(s"not in highs runtime format: $line")
      None

  def heuristicsLine(line: String) = line match
    case "file;n;m;mode;c;runtime;obj;bins" | ""        => None // ignore header and empty lines
    case s"$file;$_;$m;$mode;$c;$runtime;$objective;$_" =>
      val obj = objective.toDouble.floor.toInt
      val isOpt = m.toInt == obj
      Some((file = file, c = c.toInt, mode = mode, record = BySolver(isOpt, obj, runtime.toDouble)))
    case _ =>
      println(s"not in heuristics format: $line")
      None

  def bucketwidthLine(line: String) = line match
    case "file;mode;solver;status;objective;best_bound;runtime" | "" =>
      None // ignore header and empty lines
    case s"$file;bucketwidth;cp-sat;$status;$objective;$_;$runtime" =>
      val obj = objective.toInt
      Some((file = file, record = BySolver(status == "OPTIMAL", obj, runtime.toDouble)))
    case _ =>
      println(s"not in bucketwidth format: $line")
      None
end Parse

class Statistics(data: Seq[Double]):
  private val sorted = mutable.ArrayBuffer.from(data)
  sorted.sortInPlace()
  private val n = sorted.length

  val min = sorted(0)
  val max = sorted(n - 1)

  val q1 = sorted(k(1)) + alpha(1) * (sorted(k(1) + 1) - sorted(k(1)))
  val q2 = sorted(k(2)) + alpha(2) * (sorted(k(2) + 1) - sorted(k(2)))
  val q3 = sorted(k(3)) + alpha(3) * (sorted(k(3) + 1) - sorted(k(3)))

  private def k(quart: Int) = (quart * (n + 1)) / 4
  private def k(q: Double) = (q * (n + 1)).floor.toInt
  private def alpha(quart: Int) = (quart * (n + 1)) / 4.0 - k(quart)
  private def alpha(q: Double) = (q * (n + 1)) - k(q)

  // if q == 1.0 then max // fixme potential bug
  def quantile(q: Double) = if k(q) + 1 >= n then max
  else sorted(k(q)) + alpha(q) * (sorted(k(q) + 1) - sorted(k(q)))

  def whiskers =
    val iqr = q3 - q1
    val lower = sorted.find(_ >= q1 - 1.5 * iqr).get
    val upper = sorted.findLast(_ <= q3 + 1.5 * iqr).get
    (lower = lower, upper = upper)
end Statistics

given scala.util.CommandLineParser.FromString[os.Path] = (s: String) =>
  os.FilePath(s) match
    case path: os.RelPath => os.pwd / path
    case path: os.SubPath => os.pwd / path
    case path: os.Path    => path
