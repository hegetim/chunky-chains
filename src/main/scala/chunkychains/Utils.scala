// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

given scala.util.CommandLineParser.FromString[os.Path] = PathUtils.parse(_)

object PathUtils:
  def parse(s: String) = os.FilePath(s) match
    case path: os.RelPath => os.pwd / path
    case path: os.SubPath => os.pwd / path
    case path: os.Path    => path

extension (obj: Ordering.type) def derived[A <: reflect.Enum]: Ordering[A] = Ordering.by(_.ordinal)

def binSearch[T](from: Int, to: Int)(runMin: (i: Int) => Option[T]): (Int, Option[T]) =
  var (l, r) = from -> to
  var res = Option.empty[T]
  while l <= r do
    val m = l + (r - l) / 2
    val next = runMin(m)
    if next.isDefined then
      r = m - 1
      res = next
    else l = m + 1
  l -> res
end binSearch

def binSearchMax[T](from: Int, to: Int)(runMax: (i: Int) => Option[T]): (Int, Option[T]) =
  var (l, r) = from -> to
  var res = Option.empty[T]
  while l <= r do
    val m = l + (r - l + 1) / 2
    val next = runMax(m)
    if next.isDefined then
      l = m + 1
      res = next
    else r = m - 1
  r -> res
end binSearchMax

enum LR derives Ordering { case Left, Right }

def timeIt[R](run: => R): (R, Double) =
  val start = System.nanoTime()
  val res = run
  val time = (System.nanoTime() - start) / 1e9
  res -> time

extension [T](xs: Array[T]) def wrap = collection.immutable.ArraySeq.unsafeWrapArray(xs)

extension [T](buf: scala.collection.mutable.ArrayBuffer[T])
  def swapRemove(i: Int) =
    if i == buf.length - 1 then buf.remove(buf.length - 1)
    else
      val res = buf(i)
      buf(i) = buf.remove(buf.length - 1)
      res
