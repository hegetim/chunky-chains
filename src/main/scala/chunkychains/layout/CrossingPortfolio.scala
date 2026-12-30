// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.layout

import chunkychains.core.ClusterGraph
import chunkychains.draw.ChainEmbedding
import chunkychains.draw.ChainEmbedding.Track

/** Both candidates use the same fixed cover. Prefer ConGreedy on ties. */
object CrossingPortfolio:
  type Candidate = (Long, ChainEmbedding)

  def best(ordered: Candidate, greedy: Candidate): Candidate =
    if ordered._1 <= greedy._1 then ordered else greedy

  def run(g: ClusterGraph, tracks: IndexedSeq[Seq[Track]]): Candidate =
    best(
      TrackOrdering.run(ConGreedy(g, verbose = false).mkEmbedding, tracks),
      TrackGreedy.run(g, tracks)
    )
end CrossingPortfolio
