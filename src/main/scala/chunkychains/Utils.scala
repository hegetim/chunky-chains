package chunkychains

import scala.collection.mutable

given scala.util.CommandLineParser.FromString[os.Path] = (s: String) =>
  os.FilePath(s) match
    case path: os.RelPath => os.pwd / path
    case path: os.SubPath => os.pwd / path
    case path: os.Path    => path

def binSearch(from: Int, to: Int)(runMin: (i: Int) => Boolean): Int =
  if from == to then to
  else
    val m = from + (to - from) / 2
    val res = runMin(m)
    if res then
      if from == m then m
      else binSearch(from, m)(runMin)
    else binSearch(m + 1, to)(runMin)

extension (buf: mutable.ArrayBuffer[?])
  def reverseInPlace() =
    for i <- 0 until buf.length / 2 do
      val tmp = buf(i)
      buf(i) = buf(buf.length - i - 1)
      buf(buf.length - i - 1) = tmp
