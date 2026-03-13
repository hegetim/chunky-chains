package chunkychains

object MatchLabels:
  def leastSquares(candidates: IndexedSeq[Double], targets: Seq[Double]) =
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
  end leastSquares

  @main def testMatchLabels() =
    val targets = List(1.0, 2.0, 3.0, 4.0)
    val candidates = Vector(0.5, 0.8, 1.5, 2.1, 2.2, 2.3, 3.0, 3.2, 5.0, 5.4)
    MatchLabels.leastSquares(candidates, targets)
end MatchLabels
