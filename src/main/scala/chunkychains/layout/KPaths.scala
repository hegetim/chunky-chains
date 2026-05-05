package chunkychains
package layout

import core.SimpleGraph
import collection.mutable

@main def genKPaths(out: os.Path) =
  val rnd = util.Random(0x99c0ffee)
  for k <- Seq(3, 5, 7); n <- 10 to 200 by 5; i <- 0 to 9 do
    val kp = KPaths.randomKPath(k, n, rnd.nextLong())
    val gv = GraphIO.writePlainGv(kp)
    os.write.over(out / s"k${k}_n${n}_$i.gv", gv)

@main def debugKPath =
  KPaths.randomKPath(k = 3, n = 10, seed = 0x99c0ffee)

object KPaths:
  def randomKPath(k: Int, n: Int, seed: Long) =
    if n <= k then kn(n).mkGraph
    else
      val rnd = util.Random(seed)
      val res = kn(k)
      val open = mutable.ArrayBuffer.from(0 until k)
      while res.numberOfVertices < n do
        val next = res.numberOfVertices
        println(s"next=$next open=${open.mkString("[", ", ", "]")}")
        for u <- open do
          res += u -> next
          println(s"$u -> $next")
        open.swapRemove(rnd.nextInt(k))
        open += next
      res.mkGraph

  def kn(n: Int) =
    val buf = SimpleGraph.GraphBuffer.empty
    for u <- 0 until n; v <- 0 until n if u < v do buf += u -> v
    buf
end KPaths
