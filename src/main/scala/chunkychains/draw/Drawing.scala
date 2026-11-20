// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package draw

import Drawing.{LabelType => LT, *}
import core.SimpleGraph, SimpleGraph.{GraphBuffer, Edge, Vertex}
import Vec2D.fromPolar, Geometry.{intersectCircles, intersectCircleLine}
import SvgUtils.FontSettings

import scalatags.Text as tags, scalatags.Text.implicits.*, scalatags.Text.svgTags.*,
  scalatags.Text.svgAttrs.*

import Math.{sin, cos, tan, atan, sqrt, signum, PI => pi}
import collection.mutable

class Drawing(config: Drawing.Config, css: Styled.Styles)(
    inputEmbedding: ChainEmbedding,
    vertexLabels: IndexedSeq[String]
):
  import config.{gateAngle => alpha, *}, emb.numberOfClusters

  private val eps = 1e-8

  val emb =
    if inputEmbedding.tracks.isEmpty then inputEmbedding.withPseudoTracks else inputEmbedding

  val longEdgeGraph =
    val buf = GraphBuffer.reserve(emb.numberOfVertices)
    buf ++= emb.longEdges
    buf.mkGraph

  private val gatesRadiusBound = emb.tracks.map(_.length + 1).max * edgeGap / (2 * sin(alpha / 2))
  private val groupsRadiusBound =
    def groupSize(cid: Int, side: LR) =
      val span = if cid == 0 || cid == numberOfClusters - 1 then 2 * pi - alpha else pi - alpha
      if useConfluentEdges then (emb.group(cid, side).length + 1) / span
      else emb.group(cid, side).map(emb(_).degree + 1).sum / span
    (for cid <- 0 until numberOfClusters; side <- Seq(LR.Left, LR.Right)
    yield groupSize(cid, side)).max

  val radius = gatesRadiusBound max groupsRadiusBound

  private val r2 = radius * radius
  private val gateHeight = radius * cos(alpha / 2)
  private val gateWidth = 2 * sqrt(r2 - gateHeight * gateHeight)

  private def nodeArc(vtx: Int, fromPhi: Double, toPhi: Double, center: Vec2D) =
    def from = fromPolar(radius, fromPhi + nodeGap / (2 * radius)).flipY
    def to = fromPolar(radius, toPhi - nodeGap / (2 * radius)).flipY
    def la = if (toPhi + 2 * pi - fromPhi) % (2 * pi) >= pi then "1" else "0"
    SvgFrag(
      frag = path(
        id := s"v$vtx",
        css.vertexClasses(vtx),
        d := s"M ${from + center} A $radius,$radius 0,$la,0 ${to + center}"
      ),
      bbCenter = center,
      bbSpan = Vec2D(radius, radius)
    )
  end nodeArc

  def chordArc(fromPhi: Double, toPhi: Double) =
    val from = fromPolar(radius, fromPhi).flipY
    val to = fromPolar(radius, toPhi).flipY
    val dp = toPhi - fromPhi
    if dp.abs - eps < pi && dp.abs + eps > pi then s"l ${to - from}"
    else
      val r1 = radius * tan((dp + 2 * pi) % (2 * pi) / 2)
      val cw = if dp < -pi || dp > 0 && dp < pi then "1" else "0"
      s"a $r1,$r1 0,0,$cw ${to - from}"

  def intraClusterEdge(e: Edge, fromPhi: Double, toPhi: Double, center: Vec2D) =
    val from = fromPolar(radius, fromPhi).flipY
    SvgFrag(
      frag = path(css.shortEdgeClasses(e), d := s"M ${from + center} ${chordArc(fromPhi, toPhi)}"),
      bbCenter = center,
      bbSpan = Vec2D(radius, radius)
    )

  private def pseudoArc(fromPhi: Double, toPhi: Double, outgoing: Boolean) =
    val from = fromPolar(radius, fromPhi).flipY
    val to = fromPolar(radius, toPhi).flipY
    val psi =
      (toPhi - fromPhi + 2 * pi) % (2 * pi) min (fromPhi - toPhi + 2 * pi) % (2 * pi)
    val l = 4 * radius * tan(psi / 2) / 3 * tan((pi - psi) / 4)
    val o = 1 + 0.618 * sin(
      if outgoing then (toPhi - 1.5 * pi) * signum(cos(fromPhi))
      else (fromPhi - 0.5 * pi) * signum(-cos(toPhi))
    )
    if outgoing then s"c ${-from.unit * l} ${to - from - Vec2D(0, l * o)} ${to - from}"
    else s"c ${Vec2D(0, l * o)} ${to - from - (to.unit * l)} ${to - from}"
  end pseudoArc

  private def safeArc(fromPhi: Double, toPhi: Double, outgoing: Boolean) =
    val from = fromPolar(radius, fromPhi).flipY
    val to = fromPolar(radius, toPhi).flipY
    val dp = toPhi - fromPhi
    val ma = (fromPhi + (((toPhi - fromPhi + pi) % (2 * pi)) - pi) / 2) % (2 * pi)
    val isLeft = ma > pi / 2 && ma < 3 * pi / 2
    val h = 2 * radius * cos(alpha / 2)

    // special case dp = 180°±ε:
    if (dp + 2 * pi) % (2 * pi) - eps < pi && (dp + 2 * pi) % (2 * pi) + eps > pi then
      if outgoing then
        val b = intersectCircleLine(Vec2D(0, h), radius, from, to).get.toList.minBy(_.length)
        val z = to.copy(y = radius)
        val l = 0.382 * (z - b).length
        s"l ${b - from} c ${(b - from).unit * l} ${z - Vec2D(0, l) - b} ${z - b}"
      else
        val b = intersectCircleLine(Vec2D(0, -h), radius, to, from).get.toList.minBy(_.length)
        val z = from.copy(y = -radius)
        val l = 0.382 * (b - z).length
        s"c ${Vec2D(0, l)} ${(b - to).unit * l - z} ${b - z} l ${to - b}"
    else
      val s = radius * tan(((dp + 2 * pi) % (2 * pi) min (2 * pi - dp) % (2 * pi)) / 2)
      val cw = if dp < -pi || dp > 0 && dp < pi then "1" else "0"

      if outgoing then
        val q = Vec2D(0, h)
        val p = if isLeft then from + from.unit.flipCw * s else from + from.unit.flipCcw * s
        val b = intersectCircles(p, s, q, radius).get.toList.minBy(_.length)
        val z = to.copy(y = radius)
        val l = 0.382 * (z - b).length
        val c1 = if isLeft then (b - p).unit.flipCcw * l else (b - p).unit.flipCw * l
        s"a $s,$s 0,0,$cw ${b - from} c $c1 ${z - Vec2D(0, l) - b} ${z - b}"
      else // incoming
        val q = Vec2D(0, -h)
        val p = if isLeft then to + to.unit.flipCcw * s else to + to.unit.flipCw * s
        val b = intersectCircles(p, s, q, radius).get.toList.minBy(_.length)
        val z = from.copy(y = -radius)
        val l = 0.382 * (b - z).length
        val c2 = b + (if isLeft then (b - p).unit.flipCw else (b - p).unit.flipCcw) * l - z
        s"c ${Vec2D(0, l)} $c2 ${b - z} a $s,$s 0,0,$cw ${to - b}"
      end if
    end if
  end safeArc

  def interClusterEdge(
      e: Edge,
      fromPhi: Double,
      midPhi: Double,
      toPhi: Double,
      top: Vec2D
  ) =
    val from = fromPolar(radius, fromPhi).flipY

    val pathDef =
      if useSafeGeo then
        val pt1 = safeArc(fromPhi, midPhi, outgoing = true)
        val pt2 = safeArc(2 * pi - midPhi, toPhi, outgoing = false)
        s"M ${from + top} $pt1 v $clusterGap $pt2"
      else
        val dy = 2 * radius + clusterGap - 2 * fromPolar(radius, midPhi).y.abs
        val pt1 = pseudoArc(fromPhi, midPhi, outgoing = true)
        val pt2 = pseudoArc(2 * pi - midPhi, toPhi, outgoing = false)
        s"M ${from + top} $pt1 v $dy $pt2"
    SvgFrag(
      frag = path(css.shortEdgeClasses(e), d := pathDef),
      bbCenter = top + Vec2D(0, radius + 0.5 * clusterGap),
      bbSpan = Vec2D(radius, 2 * radius)
    )
  end interClusterEdge

  def halfEdge(center: Vec2D, fromPhi: Double, toPhi: Double, outgoing: Boolean) =
    val pathDef = if outgoing then
      val from = fromPolar(radius, fromPhi).flipY
      if useSafeGeo then s"M ${from + center} ${safeArc(fromPhi, toPhi, true)} v ${clusterGap / 2}"
      else
        val dy = 2 * radius + clusterGap - 2 * fromPolar(radius, toPhi).y.abs
        s"M ${from + center} ${pseudoArc(fromPhi, toPhi, true)} v ${dy / 2}"
    else
      val from = fromPolar(radius, fromPhi).flipY.copy(y = -radius - clusterGap / 2)
      if useSafeGeo then s"M ${from + center} v ${clusterGap / 2} ${safeArc(fromPhi, toPhi, false)}"
      else
        val dy = 2 * radius + clusterGap - 2 * fromPolar(radius, fromPhi).y.abs
        s"M ${from + center} v ${dy / 2} ${pseudoArc(fromPhi, toPhi, false)}"
    SvgFrag(
      path(css.shortEdgeClasses(Edge(-1, -1)), d := pathDef), // fixme unapplicable for confluent
      bbCenter = center,
      bbSpan = Vec2D(radius, radius)
    )
  end halfEdge

  private def clampLabelX(y: Double, isTerminal: Boolean) =
    val x = sqrt(r2 - y * y)
    val xmin = if isTerminal then 0 else gateWidth / 2
    if x.isNaN || x < xmin then xmin else x

  private val baselineOffset = labelFont.size * (labelFont.baselineRatio - 0.5)

  private def targetTriple(t: LabelTarget) =
    (t, fromPolar(radius + labelDisplacement, t.phi).flipY.y, t.tpe)

  def labelGroup(targets: Seq[LabelTarget], center: Vec2D, cid: Int) =
    def placeLabel(side: LR, y: Double, tpe: LT, len: Int) =
      val isTerm = cid == 0 && y < 0 || cid == numberOfClusters - 1 && y > 0
      val yy = y + labelFont.size / 2 * -signum(y)
      val dx = tpe match
        case LT.Vertex(_)   => labelDisplacement
        case LT.LongEdge(_) => 3 * labelDisplacement + 10 // * edgeStrokeWidth
      val xx = clampLabelX(yy, isTerm) + dx
      val ref = side match
        case LR.Left  => Vec2D(-xx, y - baselineOffset)
        case LR.Right => Vec2D(xx, y - baselineOffset)
      val w = labelFont.letterAspectRatio * len * labelFont.size
      val bb = side match
        case LR.Left =>
          Vec2D(-xx - w / 2, y) -> Vec2D(w / 2, labelFont.size / 2)
        case LR.Right =>
          Vec2D(xx + w / 2, y) -> Vec2D(w / 2, labelFont.size / 2)
      ref *: bb
    end placeLabel

    def leaderDef(phi: Double, y: Double, side: LR) =
      val from = fromPolar(radius, phi).flipY
      val isTerm = cid == 0 && y < 0 || cid == numberOfClusters - 1 && y > 0
      val yy = y + labelFont.size / 2 * -signum(y)
      val xx = clampLabelX(yy, isTerm) + 1.5 * labelDisplacement
      val (mid, to) = side match
        case LR.Left  => Vec2D(-xx, y) -> Vec2D(-xx - labelDisplacement, y)
        case LR.Right => Vec2D(xx, y) -> Vec2D(xx + labelDisplacement, y)
      s"M ${from + center} L ${mid + center} L ${to + center}"
    end leaderDef

    val lbls = mutable.ArrayBuffer.empty[SvgFrag]
    val ldrs = mutable.ArrayBuffer.empty[SvgFrag]
    val (groupSorted, yTargets, _) =
      targets.filter(_.text.nonEmpty).map(targetTriple).sortBy(_.tail).unzip3
    val delta = labelFont.lineHeight * labelFont.size
    val ys = MatchLabels.poolAdjacentViolators(yTargets, delta)
    for (t @ LabelTarget(phi, s, tpe), yy) <- groupSorted zip ys do
      val (ref, bbc, bbs) = placeLabel(t.side, yy, tpe, s.length)
      lbls += SvgFrag(
        frag = text(
          x := center.x + ref.x,
          y := center.y + ref.y,
          textAnchor := (t.side match
            case LR.Left  => "end"
            case LR.Right => "start"),
          (tpe match
            case LT.Vertex(v)   => css.vertexLabelClasses(v)
            case LT.LongEdge(e) => css.longEdgeLabelClasses(e)
          ),
          tpe match
            case _: LT.Vertex   => Option.empty[Modifier]
            case LT.LongEdge(e) => Some(tags.attrs.attr("meta-target") := s"v${e.to}"),
          s
        ),
        bbCenter = bbc + center,
        bbSpan = bbs
      )
      (showLeaders, tpe) match
        case (true, LT.LongEdge(e)) =>
          ldrs += SvgFrag(
            frag = path(
              css.longEdgeLeaderClasses(e),
              markerEnd := "url(#arrow-extra)",
              d := leaderDef(phi, yy, t.side)
            ),
            bbCenter = center,
            bbSpan = Vec2D(0, 0)
          )
        case _ =>
      end match
    end for
    (lbls, ldrs)
  end labelGroup

  private def mkFragmentsConfluent =
    val nodes = Array.fill[(center: Vec2D, phi: Double)](emb.numberOfVertices)(Vec2D(0, 0) -> -1)
    val nodeFrags = mutable.ArrayBuffer.empty[SvgFrag]
    val edgeFrags = mutable.ArrayBuffer.empty[SvgFrag]
    val labelFrags = mutable.ArrayBuffer.empty[SvgFrag]
    val leaderFrags = mutable.ArrayBuffer.empty[SvgFrag]

    def mkNodes(center: Vec2D, cid: Int, side: LR, isTerminal: Boolean) =
      val span = if isTerminal then 2 * pi - alpha else pi - alpha
      val stride = span / emb.group(cid, side).size

      val phi = side match
        case LR.Left  => (pi + alpha) / 2
        case LR.Right => 2 * pi - (pi - alpha) / 2

      for (v, i) <- emb.group(cid, side).zipWithIndex do
        nodes(v) = center -> (phi + (i + 0.5) * stride) % (2 * pi)
        nodeFrags += nodeArc(v, phi + i * stride, phi + (i + 1) * stride, center)
    end mkNodes

    def mkLabels(center: Vec2D, cid: Int, side: LR, isTerminal: Boolean) =
      val labels = mutable.ArrayBuffer.empty[LabelTarget]
      for u <- emb.group(cid, side) do
        labels += LabelTarget(nodes(u).phi, vertexLabels(u), LT.Vertex(u))
        for v <- longEdgeGraph(u).neighbors do
          labels += LabelTarget(nodes(u).phi, vertexLabels(v), LT.LongEdge(Edge(u, v)))
      if isTerminal then
        val (lb, ld) = labelGroup(labels.toSeq.filter(_.side != side), center, cid)
        labelFrags ++= lb
        leaderFrags ++= ld
      val (lb, ld) = labelGroup(labels.toSeq.filter(_.side == side), center, cid)
      labelFrags ++= lb
      leaderFrags ++= ld
    end mkLabels

    def mkEdges(center: Vec2D, cid: Int) =
      for e @ Edge(u, v) <- emb.edgesInCluster(cid) do
        assert(nodes(u).phi >= 0 && nodes(v).phi >= 0)
        edgeFrags += intraClusterEdge(e, nodes(u).phi, nodes(v).phi, center)

      for
        ts = if cid > 0 then emb.tracks(cid - 1) else Nil
        k = ts.size + 1
        (t, i) <- ts.zipWithIndex
      do
        val fromPhi = 0.5 * pi - atan((i + 1 - k / 2.0) * (gateWidth / k) / gateHeight)
        for v <- t.toVertices do
          edgeFrags += halfEdge(center, fromPhi, nodes(v).phi, outgoing = false)

      for
        ts = if cid < numberOfClusters - 1 then emb.tracks(cid) else Nil
        k = ts.size + 1
        (t, i) <- ts.zipWithIndex
      do
        val toPhi = 1.5 * pi + atan((i + 1 - k / 2.0) * (gateWidth / k) / gateHeight)
        for u <- t.fromVertices do
          edgeFrags += halfEdge(center, nodes(u).phi, toPhi, outgoing = true)
    end mkEdges

    // first bucket:
    mkNodes(Vec2D(0, radius), cid = 0, side = LR.Right, isTerminal = true)
    mkLabels(Vec2D(0, radius), cid = 0, side = LR.Right, isTerminal = true)
    mkEdges(Vec2D(0, radius), cid = 0)

    for cid <- 1 to numberOfClusters - 2 do // inner buckets
      val center = Vec2D(0, (2 * radius + clusterGap) * cid + radius)
      mkNodes(center, cid, side = LR.Right, isTerminal = false)
      mkNodes(center, cid, side = LR.Left, isTerminal = false)
      mkLabels(center, cid, side = LR.Right, isTerminal = false)
      mkLabels(center, cid, side = LR.Left, isTerminal = false)
      mkEdges(center, cid)
    end for

    // last bucket
    val center = Vec2D(0, (2 * radius + clusterGap) * (numberOfClusters - 1) + radius)
    mkNodes(center, cid = numberOfClusters - 1, side = LR.Left, isTerminal = true)
    mkLabels(center, cid = numberOfClusters - 1, side = LR.Left, isTerminal = true)
    mkEdges(center, cid = numberOfClusters - 1)

    leaderFrags.toSeq ++ edgeFrags ++ nodeFrags ++ labelFrags
  end mkFragmentsConfluent

  private def mkFragmentsClassic =
    import PartialEdgeType.*

    val nodeArcs = mutable.ArrayBuffer.empty[SvgFrag]
    val edgeArcs = mutable.ArrayBuffer.empty[SvgFrag]
    val labelFrags = mutable.ArrayBuffer.empty[SvgFrag]
    val leaderFrags = mutable.ArrayBuffer.empty[SvgFrag]
    val edgeParts = mutable.HashMap.empty[Edge, PartialEdge]

    def handleGroup(cid: Int, side: LR, isTerminal: Boolean) =
      val labels = mutable.ArrayBuffer.empty[LabelTarget]
      val center = Vec2D(0, (2 * radius + clusterGap) * cid + radius)
      val group = emb.group(cid, side)
      val groupSize = group.map(emb(_).degree).sum + group.size
      val groupSpan = if isTerminal then 2 * pi - alpha else pi - alpha
      val edgeSpan = groupSpan / groupSize

      var phi = side match
        case LR.Left  => (pi + alpha) / 2
        case LR.Right => 2 * pi - (pi - alpha) / 2

      for Vertex(u, nbrs) <- group.map(emb(_)) do
        val start = phi
        phi = (phi + edgeSpan) % (2 * pi)
        for edge <- emb.edgesAtVertexOrdered(u) do
          edgeParts.updateWith(edge.undirected):
            case None                                    => Some(PartialEdge(center, HasStart(phi)))
            case Some(PartialEdge(t, HasStart(fromPhi))) =>
              edgeArcs += intraClusterEdge(edge, fromPhi, phi, t)
              None
            case Some(PartialEdge(t, HasMid(fromPhi, midPhi))) =>
              edgeArcs += interClusterEdge(edge, fromPhi, midPhi, phi, t)
              None
          phi = (phi + edgeSpan) % (2 * pi)
        end for

        phi = (start + (nbrs.size + 1) / 2.0 * edgeSpan) % (2 * pi)
        labels += LabelTarget(phi, vertexLabels(u), LT.Vertex(u))
        for v <- longEdgeGraph(u).neighbors do
          labels += LabelTarget(phi, vertexLabels(v), LT.LongEdge(Edge(u, v)))

        phi = (start + (nbrs.size + 1) * edgeSpan) % (2 * pi)
        nodeArcs += nodeArc(u, start, phi, center)
      end for

      if isTerminal then
        val (lb, ld) = labelGroup(labels.toSeq.filter(_.side != side), center, cid)
        labelFrags ++= lb
        leaderFrags ++= ld

      val (lb, ld) = labelGroup(labels.toSeq.filter(_.side == side), center, cid)
      labelFrags ++= lb
      leaderFrags ++= ld
    end handleGroup

    def handleGate(cid: Int) =
      val edges = emb.edgesToNextOrdered(cid)
      val k = edges.size + 1
      val edgeDist = gateWidth / k
      for (edge, j) <- edges.zipWithIndex do
        val phi = 1.5 * pi + atan((j + 1 - k / 2.0) * edgeDist / gateHeight)
        edgeParts.updateWith(edge.undirected):
          case Some(PartialEdge(top, HasStart(fromPhi))) =>
            Some(PartialEdge(top, HasMid(fromPhi, phi)))
          case err => sys.error(s"inter cluster edge $edge should be mid (but was $err)")
      end for
    end handleGate

    handleGroup(cid = 0, side = LR.Right, isTerminal = true)
    handleGate(cid = 0)
    for cid <- 1 to numberOfClusters - 2 do
      handleGroup(cid, side = LR.Right, isTerminal = false)
      handleGroup(cid, side = LR.Left, isTerminal = false)
      handleGate(cid)
    handleGroup(cid = numberOfClusters - 1, side = LR.Left, isTerminal = true)

    leaderFrags.toSeq ++ edgeArcs ++ nodeArcs ++ labelFrags
  end mkFragmentsClassic

  def mkSvg = SvgUtils.mkSvg(
    if useConfluentEdges then mkFragmentsConfluent else mkFragmentsClassic,
    Vec2D(10, 10),
    css
  )
end Drawing

object Drawing:
  private[Drawing] case class PartialEdge(
      top: Vec2D,
      tpe: PartialEdgeType
  )

  private[Drawing] enum PartialEdgeType:
    case HasStart(fromPhi: Double)
    case HasMid(fromPhi: Double, midPhi: Double)

  private[Drawing] case class NodeArc(
      fromPhi: Double,
      toPhi: Double,
      center: Vec2D
  )

  private[Drawing] case class LabelTarget(phi: Double, text: String, tpe: LabelType):
    val side = if phi >= pi / 2 && phi <= 3 * pi / 2 then LR.Left else LR.Right

  private[Drawing] enum LabelType derives Ordering:
    case Vertex(vtx: Int)
    case LongEdge(e: Edge)

  case class Config(
      gateAngle: Double,
      edgeGap: Double,
      nodeGap: Double,
      clusterGap: Double,
      useSafeGeo: Boolean,
      useConfluentEdges: Boolean,
      labelDisplacement: Double,
      showLeaders: Boolean,
      labelFont: FontSettings
  )

  object withDefaults:
    private val cfg = Drawing.Config(
      gateAngle = Math.PI / 3,
      edgeGap = 10,
      nodeGap = 4,
      clusterGap = 10,
      useSafeGeo = true,
      useConfluentEdges = false,
      labelDisplacement = 4,
      showLeaders = true,
      labelFont = FontSettings.defaults
    )

    def apply(emb: ChainEmbedding, vertexLabels: IndexedSeq[String]): Drawing =
      Drawing(cfg, PearlChainStyles.defaultDark(cfg))(emb, vertexLabels)

    def apply(f: Config => Config, g: Config => Styled.Styles)(
        emb: ChainEmbedding,
        vertexLabels: IndexedSeq[String]
    ): Drawing =
      val modified = f(cfg)
      Drawing(modified, g(modified))(emb, vertexLabels)
  end withDefaults
end Drawing
