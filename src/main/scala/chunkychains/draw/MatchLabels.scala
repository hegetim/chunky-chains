// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.draw

object MatchLabels:
  def leastSquares(candidates: IndexedSeq[Double], targets: Seq[Double]) =
    if candidates.size < targets.size then
      sys.error("not enough label candidates")
    else if targets.isEmpty then IndexedSeq.empty
    else ls(candidates, targets)

  private def ls(candidates: IndexedSeq[Double], targets: Seq[Double]) =
    val n = candidates.size
    val t = Array.fill(targets.size, n)(Double.PositiveInfinity)
    val first = targets.head
    for (c, j) <- candidates.zipWithIndex do t(0)(j) = (first - c) * (first - c)
    for (x, i) <- targets.zipWithIndex.tail do
      for (c, j) <- candidates.zipWithIndex.drop(i) do
        val t1 = (x - c) * (x - c)
        val t2 = t(i - 1).take(j).min
        t(i)(j) = t1 + t2

    val res = Array.fill(targets.size)(-1)
    var j = n
    for i <- targets.size - 1 to 0 by -1 do
      j = (0 until j).minBy(t(i))
      res(i) = j

    res.toIndexedSeq
  end ls

  def poolAdjacentViolators(targets: Seq[Double], delta: Double) =
    val mod = targets.zipWithIndex.map((x, i) => x - i * delta)
    val res = pava(mod)
    res.zipWithIndex.map((x, i) => x + i * delta)

  private def pava(targets: Seq[Double]) =
    val buf = Array.from(targets)
    var i = 1
    while i < buf.length do
      if buf(i) < buf(i - 1) then
        var j = i - 2
        while j >= 0 && buf(j) > buf(i) do j -= 1
        var m = 0.0
        for k <- j + 1 to i do m += buf(k)
        m = m / (i - j)
        for k <- j + 1 to i do buf(k) = m
      i += 1
    buf.toIndexedSeq
  end pava

end MatchLabels
