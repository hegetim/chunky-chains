// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package layout

import core.SimpleGraph, SimpleGraph.*
import collection.mutable

object CuthillMcKee:

  def bruteForceStart(g: SimpleGraph) =
    var bestStart = 0
    var bestOrder = order(g, start = 0)
    var bw = bandwidth(g, bestOrder)
    for s <- 1 until g.numberOfVertices do
      val ord = order(g, s)
      val nbw = bandwidth(g, ord)
      if nbw < bw then
        bestStart = s
        bestOrder = ord
        bw = nbw
    (start = bestStart, order = bestOrder, bandwidth = bw)
  end bruteForceStart

  def order(g: SimpleGraph, start: Int) =
    val result = mutable.ArrayBuffer(start)
    val queue = mutable.ArrayDeque(start)
    val explored = mutable.BitSet(start)
    while queue.nonEmpty do
      val u = queue.removeHead()
      for v <- g(u).neighbors.sortBy(g(_).degree) if !explored(v) do
        explored += v
        result += v
        queue += v
    result.toIndexedSeq
  end order

  def spanningTree(g: SimpleGraph, start: Int) =
    val result = mutable.ArrayBuffer.empty[Edge]
    val queue = mutable.ArrayDeque(start)
    val explored = mutable.BitSet(start)
    while queue.nonEmpty do
      val u = queue.removeHead()
      for v <- g(u).neighbors.sortBy(g(_).degree) if !explored(v) do
        explored += v
        result += Edge(u, v)
        queue += v
    result.toIndexedSeq
  end spanningTree

end CuthillMcKee
