package chunkychains

import scala.annotation.targetName
import scalatags.Text.implicits.*, scalatags.Text.svgTags.{attr => _, *},
  scalatags.Text.svgAttrs.*, scalatags.Text.TypedTag

object SvgUtils:
  def mkSvg(frags: Seq[SvgFrag], padding: Vec2D) =
    val (center = center, span = span) = SvgFrag.bbox(frags)
    val tl = center - span - padding
    val wh = 2 * (span + padding)
    svg(
      attr("xmlns") := "http://www.w3.org/2000/svg",
      viewBox := s"${tl.x} ${tl.y} ${wh.x} ${wh.y}",
      frags.map(_.frag)
    )
end SvgUtils

case class SvgFrag(frag: TypedTag[String], bbCenter: Vec2D, bbSpan: Vec2D)

object SvgFrag:
  def apply(frag: TypedTag[String])(pts: Seq[Vec2D]): SvgFrag =
    val (center = bbCenter, span = bbSpan) = bbox(pts)
    SvgFrag(frag, bbCenter, bbSpan)

  @targetName("bboxOfPts") def bbox(
      pts: Seq[Vec2D]
  ): (center: Vec2D, span: Vec2D) =
    val (xmin, xmax) = pts.map(_.x).min -> pts.map(_.x).max
    val (ymin, ymax) = pts.map(_.y).min -> pts.map(_.y).max
    val span = 0.5 * Vec2D(xmax - xmin, ymax - ymin)
    (center = Vec2D(xmin + span.x, ymin + span.y), span = span)

  @targetName("bboxOfFrags") def bbox(
      frags: Seq[SvgFrag]
  ): (center: Vec2D, span: Vec2D) =
    bbox:
      frags.flatMap: f =>
        Seq(
          f.bbCenter - f.bbSpan,
          f.bbCenter - f.bbSpan.flipY,
          f.bbCenter + f.bbSpan,
          f.bbCenter + f.bbSpan.flipY
        )
end SvgFrag
