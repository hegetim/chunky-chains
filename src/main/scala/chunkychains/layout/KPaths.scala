package chunkychains
package layout

import core.SimpleGraph
import collection.mutable

object KPaths:
  def randomKPath(k: Int, n: Int, seed: Long) =
    if n <= k then kn(n).mkGraph
    else
      val rnd = util.Random(seed)
      val res = kn(k)
      val open = mutable.ArrayBuffer.from(0 until k)
      while res.numberOfVertices < n do
        val next = res.numberOfVertices
        open.swapRemove(rnd.nextInt(k))
        for u <- open do res += u -> next
        open += next
      res.mkGraph

  def kn(n: Int) =
    val buf = SimpleGraph.GraphBuffer.empty
    for u <- 0 until n; v <- 0 until n if u < v do buf += u -> v
    buf
end KPaths
