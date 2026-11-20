// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package draw

import core.SimpleGraph, SimpleGraph.Edge

import scalatags.Text.implicits.*, scalatags.Text.svgTags.*,
  scalatags.Text.svgAttrs.*, scalatags.Text.TypedTag

import collection.mutable
import Math.sqrt

/* `order` starts with top-left vertex, then lrlrlr...  Vacant entries are -1 */
class BiLinearEmbedding(base: SimpleGraph, order: IndexedSeq[Int]):
  export base.{productElementNames => _, productIterator => _, *}

  private val left =
    val buf = mutable.BitSet.empty
    order
      .grouped(2)
      .foreach: duo =>
        if duo.head >= 0 then buf += duo.head
    buf.toImmutable

  private val level =
    val buf = Array.fill(numberOfVertices)(-1)
    order
      .grouped(2)
      .zipWithIndex
      .foreach:
        case (a +: b +: _, i) =>
          if a >= 0 then buf(a) = i
          if b >= 0 then buf(b) = i
        case (a +: _, i) => if a >= 0 then buf(a) = i
        case err         => sys.error(s"unreachable case: $err")
    buf
  end level

  val numberOfLayers = level.max + 1

  export level.apply as layer

  def side(vtx: Int) = if left(vtx) then LR.Left else LR.Right

  def levelBandwidth(e: Edge): Int = (level(e.from) - level(e.to)).abs
end BiLinearEmbedding

import BiLinearDrawing.*

class BiLinearDrawing(config: Config)(
    emb: BiLinearEmbedding,
    vertexLabels: IndexedSeq[String]
):
  import config.{layerGap as unt, styles as cls, *}

  val width = emb.edges
    .map: e =>
      emb.side(e.from) -> emb.side(e.to) match
        case (LR.Left, LR.Left) | (LR.Right, LR.Right) =>
          emb.levelBandwidth(e) + 2.0
        case (LR.Left, LR.Right) | (LR.Right, LR.Left) =>
          val dy = emb.levelBandwidth(e) / 2.0
          2 * sqrt((1 + sqrt(2)) * dy * dy)
    .max * unt

  def singleArc(top: Vec2D, dy: Double, side: LR) =
    val r = dy / 2
    val cw = side match { case LR.Left => "1"; case LR.Right => "0" }
    path(
      cls.`edge-arc`,
      d := s"M $top a $r,$r 0,0,$cw ${Vec2D(0, dy)}"
    ).asFrag

  def doubleArc(top: Vec2D, dy: Double, topSide: LR) =
    val r = (width * width + dy * dy) / (4 * dy)
    val pathDef = topSide match
      case LR.Left =>
        s"M $top a $r,$r 0,0,1 ${width / 2},${dy / 2} a $r,$r 0,0,0 ${width / 2},${dy / 2}"
      case LR.Right =>
        s"M $top a $r,$r 0,0,0 ${-width / 2},${dy / 2} a $r,$r 0,0,1 ${-width / 2},${dy / 2}"
    path(cls.`edge-arc`, d := pathDef).asFrag

  def hline(y: Double) = path(cls.`edge-arc`, d := s"M 0,$y H $width").asFrag

  def node(center: Vec2D) = nodeMarker match
    case NodeMarker.Disk =>
      circle(
        cls.`node-marker`,
        cx := center.x,
        cy := center.y,
        r := nodeSize / 2
      ).asFrag
    case NodeMarker.Square =>
      rect(
        cls.`node-marker`,
        x := center.x - nodeSize / 2,
        y := center.y - nodeSize / 2,
        scalatags.Text.svgAttrs.width := nodeSize,
        height := nodeSize
      ).asFrag

  def vertexLabel(nodeAt: Vec2D, vtx: Int) =
    val s = vertexLabels(vtx)
    val w = s.length * letterAspectRatio
    val sign = emb.side(vtx) match { case LR.Left => -1; case LR.Right => 1 }

    SvgFrag(
      text(
        cls.`vertex-label`,
        x := nodeAt.x + sign * (nodeSize / 2 + labelDisplacement),
        y := nodeAt.y - (baselineRatio - 0.5) * labelFontSize,
        textAnchor := (if sign > 0 then "start" else "end"),
        s
      )
    )(
      nodeAt - Vec2D(0, labelFontSize),
      nodeAt + Vec2D(sign * w, 1) * labelFontSize
        + Vec2D(nodeSize / 2 + labelDisplacement, 0) * sign
    )
  end vertexLabel

  def mkFragments =
    val vertexMarkers = mutable.ArrayBuffer.empty[SvgFrag]
    val vertexLabels = mutable.ArrayBuffer.empty[SvgFrag]
    val pos = mutable.ArrayBuffer.empty[Vec2D]
    val edgeArcs = mutable.ArrayBuffer.empty[SvgFrag]

    for v <- 0 until emb.numberOfVertices do
      val side = emb.side(v)
      val layer = emb.layer(v)
      pos += (side match
        case LR.Left  => Vec2D(0, layer * unt)
        case LR.Right => Vec2D(width, layer * unt))

      vertexMarkers += node(pos(v))
      vertexLabels += vertexLabel(pos(v), v)

    for Edge(u, v) <- emb.edges do
      val (ul, vl) = (emb.layer(u), emb.layer(v))
      val (us, vs) = (emb.side(u), emb.side(v))
      val dy = (ul - vl).abs * unt
      val (top, ts) = if ul < vl then (pos(u), us) else (pos(v), vs)
      assert(
        us != vs || ul != vl,
        s"$u and $v have identical positions (layler=$ul, side=$us)"
      )
      edgeArcs += (if us == vs then singleArc(top, dy, us)
                   else if ul == vl then hline(top.y)
                   else doubleArc(top, dy, ts))
    end for

    edgeArcs.toSeq ++ vertexLabels ++ vertexMarkers
  end mkFragments

  def mkSvg = SvgUtils.mkSvg(mkFragments, Vec2D(10, 10), ???)
end BiLinearDrawing

object BiLinearDrawing:
  case class Config(
      layerGap: Double,
      nodeSize: Double,
      nodeMarker: NodeMarker,
      nodeStroke: String,
      nodeStrokeWidth: Double,
      nodeFill: String,
      edgeStrokeWidth: Double,
      edgeStroke: String,
      labelFontSize: Double,
      baselineRatio: Double,
      letterAspectRatio: Double,
      labelColor: String,
      labelDisplacement: Double
  ):
    lazy val styles = BiLinearStyles(this)
  end Config

  enum NodeMarker:
    case Disk, Square

  object withDefauls:
    private val cfg = Config(
      layerGap = 20,
      nodeSize = 6,
      nodeMarker = NodeMarker.Disk,
      nodeStroke = "none",
      nodeStrokeWidth = 0,
      nodeFill = "#ff7f00",
      edgeStrokeWidth = 1,
      edgeStroke = "#ffffff",
      labelFontSize = 11,
      baselineRatio = 0.15,
      letterAspectRatio = 0.61,
      labelColor = "#ffffff",
      labelDisplacement = 4
    )

    def apply(
        emb: BiLinearEmbedding,
        vertexLabels: IndexedSeq[String]
    ): BiLinearDrawing = BiLinearDrawing(cfg)(emb, vertexLabels)
    def apply(f: Config => Config)(
        emb: BiLinearEmbedding,
        vertexLabels: IndexedSeq[String]
    ): BiLinearDrawing =
      BiLinearDrawing(f(cfg))(emb, vertexLabels)
  end withDefauls

  extension [O <: String](tt: TypedTag[O])
    def asFrag = SvgFrag(tt, Vec2D(0, 0), Vec2D(0, 0))
end BiLinearDrawing
