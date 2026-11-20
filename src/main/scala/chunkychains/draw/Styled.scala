// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.draw

import chunkychains.core.SimpleGraph.Edge
import scalatags.stylesheet.{StyleSheetFrag, Cls}

import collection.mutable, collection.BitSet

object Styled:
  private enum Target:
    case Vertices, ShortEdges, VertexLabels, LongEdgeLabels, LongEdgeLeaders,
      Svg
  private enum Mask:
    case Everything
    case Vertices(m: BitSet)
    case Edges(m: Set[Edge])

  private case class MaskedCls(cls: Cls, mask: Mask, inverted: Boolean):
    def hitsVertex(v: Int) = mask match
      case Mask.Everything  => !inverted
      case Mask.Vertices(m) => if inverted then !m(v) else m(v)
      case Mask.Edges(_)    => false

    def hitsEdge(e: Edge) = mask match
      case Mask.Everything  => !inverted
      case Mask.Vertices(_) => false
      case Mask.Edges(m)    =>
        if inverted then !m(e.undirected) else m(e.undirected)
  end MaskedCls

  class Styles private[Styled] ():
    private[Styled] val byTarget =
      Map.from(Target.values.map(_ -> mutable.ArrayBuffer.empty[MaskedCls]))

    def vertexClasses(v: Int) =
      byTarget(Target.Vertices).toSeq.filter(_.hitsVertex(v)).map(_.cls)
    def vertexLabelClasses(v: Int) =
      byTarget(Target.VertexLabels).toSeq.filter(_.hitsVertex(v)).map(_.cls)
    def shortEdgeClasses(e: Edge) =
      byTarget(Target.ShortEdges).toSeq.filter(_.hitsEdge(e)).map(_.cls)
    def longEdgeLabelClasses(e: Edge) =
      byTarget(Target.LongEdgeLabels).toSeq.filter(_.hitsEdge(e)).map(_.cls)
    def longEdgeLeaderClasses(e: Edge) =
      byTarget(Target.LongEdgeLeaders).toSeq.filter(_.hitsEdge(e)).map(_.cls)
    def svgClasses = byTarget(Target.Svg).toSeq.map(_.cls)

    def styleSheetText = byTarget.values
      .flatMap(_.iterator.map(_.cls))
      .toSet
      .map(_.structure.stringify(Nil))
      .mkString("\n")
  end Styles

  class Targeted private[Styled] (
      private[Styled] val ts: Seq[(target: Target, inv: Boolean, mask: Mask)]
  ):
    infix def &(o: Targeted) = Targeted(ts ++ o.ts)
    def apply(init: (Targeted, Styles) ?=> Unit)(using Styles) =
      given t: Targeted = this
      init

  object Targeted:
    private[Styled] def tgt(t: Target, m: Mask) = Targeted(Seq((t, false, m)))
    private[Styled] def tgi(t: Target, m: Mask) = Targeted(Seq((t, true, m)))
    private[Styled] def tga(t: Target) = Targeted:
      Seq((t, false, Mask.Everything))
    private[Styled] def vmask(vs: Seq[Int]) = Mask.Vertices(BitSet(vs*))
    private[Styled] def emask(es: Seq[Edge]) =
      Mask.Edges(es.map(_.undirected).toSet)

  import Targeted.*, Target as T

  def cls(name: String, pseudoSelectors: String*)(
      args: StyleSheetFrag*
  )(using s: Styles, t: Targeted) =
    val c = Cls(name, pseudoSelectors, args)
    for (target, inv, mask) <- t.ts do
      s.byTarget(target) += MaskedCls(c, mask, inv)

  def styles(init: Styles ?=> Unit) =
    given s: Styles = new Styles()
    init
    s

  def forAllVertices = tga(T.Vertices)
  def forVerticesIn(vs: Int*) = tgt(T.Vertices, vmask(vs))
  def forVerticesNotIn(vs: Int*) = tgi(T.Vertices, vmask(vs))

  def forAllVertexLabels = tga(T.VertexLabels)
  def forVertexLabelsIn(vs: Int*) = tgt(T.VertexLabels, vmask(vs))
  def forVertexLabelsNotIn(vs: Int*) = tgi(T.VertexLabels, vmask(vs))

  def forAllShortEdges = tga(T.ShortEdges)
  def forShortEdgesIn(es: Edge*) = tgt(T.ShortEdges, emask(es))
  def forShortEdgesNotIn(es: Edge*) = tgi(T.ShortEdges, emask(es))

  def forAllLongEdgeLeaders = tga(T.LongEdgeLeaders)
  def forLongEdgeLeadersIn(es: Edge*) = tgt(T.LongEdgeLeaders, emask(es))
  def forLongEdgeLeadersNotIn(es: Edge*) = tgi(T.LongEdgeLeaders, emask(es))

  def forAllLongEdgeLabels = tga(T.LongEdgeLabels)
  def forLongEdgeLabelsIn(es: Edge*) = tgt(T.LongEdgeLabels, emask(es))
  def forLongEdgeLabelsNotIn(es: Edge*) = tgi(T.LongEdgeLabels, emask(es))

  def forTheParentSvg = tga(T.Svg)
end Styled
