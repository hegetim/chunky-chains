package chunkychains

given scala.util.CommandLineParser.FromString[os.Path] = (s: String) =>
  os.FilePath(s) match
    case path: os.RelPath => os.pwd / path
    case path: os.SubPath => os.pwd / path
    case path: os.Path    => path

extension (obj: Ordering.type)
  def derived[A <: reflect.Enum]: Ordering[A] = Ordering.by(_.ordinal)

def binSearch(from: Int, to: Int)(runMin: (i: Int) => Boolean): Int =
  if from == to then to
  else
    val m = from + (to - from) / 2
    val res = runMin(m)
    if res then
      if from == m then m
      else binSearch(from, m)(runMin)
    else binSearch(m + 1, to)(runMin)

enum LR derives Ordering { case Left, Right }

def timeIt[R](run: => R): (R, Double) =
  val start = System.nanoTime()
  val res = run
  val time = (System.nanoTime() - start) / 1e9
  res -> time

extension [T](xs: Array[T])
  def wrap = collection.immutable.ArraySeq.unsafeWrapArray(xs)

extension [T](buf: scala.collection.mutable.ArrayBuffer[T])
  def swapRemove(i: Int) =
    if i == buf.length - 1 then buf.remove(buf.length - 1)
    else
      val res = buf(i)
      buf(i) = buf.remove(buf.length - 1)
      res
