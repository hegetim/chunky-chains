// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.draw

import scalatags.Text.implicits.*, scalatags.Text.styles as css

import Styled.*
import chunkychains.core.SimpleGraph, SimpleGraph.{Edge, Attrs}

object PearlChainStyles:
  def defaultDark(config: Drawing.Config) =
    styles:
      forAllVertices:
        cls("node-arc")(
          css.css("stroke") := "#ff7f00",
          css.css("stroke-width") := 4,
          css.css("fill") := "none"
        )
      forAllShortEdges:
        cls("edge-arc")(
          css.css("stroke") := "#ffffff",
          css.css("stroke-width") := 1,
          css.css("fill") := "none"
        )
      forAllVertexLabels:
        cls("vertex-label")(
          css.fontSize := config.labelFont.size,
          css.fontFamily := "sans-serif",
          css.css("fill") := "#ffffff"
        )
      forAllLongEdgeLabels:
        cls("long-edge-label")(
          css.fontSize := config.labelFont.size * 0.85,
          css.fontFamily := "sans-serif",
          css.css("fill") := "#ffffff",
          css.textDecoration.underline,
          css.cursor.pointer
        )
      forAllLongEdgeLeaders:
        cls("long-edge-leader")(
          css.css("stroke") := "#ffffff",
          css.css("stroke-width") := 1,
          css.css("fill") := "none"
        )
      forTheParentSvg(cls("parent")(css.backgroundColor := "#222226"))

  def defaultLight(config: Drawing.Config) =
    styles:
      forAllVertices:
        cls("node-arc")(
          css.css("stroke") := "#1f78b4",
          css.css("stroke-width") := 4,
          css.css("fill") := "none"
        )
      forAllShortEdges:
        cls("edge-arc")(
          css.css("stroke") := "#000000",
          css.css("stroke-width") := 1,
          css.css("fill") := "none"
        )
      forAllVertexLabels:
        cls("vertex-label")(
          css.fontSize := config.labelFont.size,
          css.fontFamily := "sans-serif",
          css.css("fill") := "#000000"
        )
      forAllLongEdgeLabels:
        cls("long-edge-label")(
          css.fontSize := config.labelFont.size * 0.85,
          css.fontFamily := "sans-serif",
          css.css("fill") := "#808080",
          css.textDecoration.underline,
          css.cursor.pointer
        )
      forAllLongEdgeLeaders:
        cls("long-edge-leader")(
          css.css("stroke") := "#e31a1c",
          css.css("stroke-width") := 1,
          css.css("fill") := "none"
        )
      forTheParentSvg(cls("parent")(css.backgroundColor := "#ffffff"))

  def highlightPath(path: Seq[Int], config: Drawing.Config) =
    val pathEdges = path
      .sliding(2)
      .map:
        case Seq(from, to) => Edge(from, to)
      .toSeq

    styles:
      forAllVertices:
        cls("node-arc")(
          css.css("stroke-width") := 4,
          css.css("fill") := "none"
        )
      forVerticesIn(path*):
        cls("node-arc-highlighted")(css.css("stroke") := "#ff7f00")
      (forVerticesNotIn(path*) & forShortEdgesNotIn(pathEdges*)
        & forAllLongEdgeLeaders):
        cls("flat")(css.css("stroke") := "#7f7f7f")
      forAllVertexLabels:
        cls("vertex-label")(
          css.fontSize := config.labelFont.size,
          css.fontFamily := "sans-serif"
        )
      (forVertexLabelsNotIn(path*) & forAllLongEdgeLabels):
        cls("text-flat")(css.css("fill") := "#7f7f7f")
      forVertexLabelsIn(path*):
        cls("text-highlighted")(css.css("fill") := "#ffffff")
      forAllShortEdges:
        cls("edge-arc")(
          css.css("stroke-width") := 1,
          css.css("fill") := "none"
        )
      forShortEdgesIn(pathEdges*):
        cls("edge-highlighted")(css.css("stroke") := "#ffffff")
      forAllLongEdgeLabels:
        cls("long-edge-label")(
          css.fontSize := config.labelFont.size * 0.85,
          css.fontFamily := "sans-serif",
          css.textDecoration.underline,
          css.cursor.pointer
        )
      forAllLongEdgeLeaders:
        cls("long-edge-leader")(
          css.css("stroke-width") := 1,
          css.css("fill") := "none"
        )
      forTheParentSvg(cls("parent")(css.backgroundColor := "#222226"))
  end highlightPath

  private def byAttr(attrs: IndexedSeq[Attrs], f: Attrs => String) =
    attrs.zipWithIndex
      .groupMap((va, _) => f(va))(_._2)
      .zipWithIndex
      .map:
        case ((key, vs), nr) => (key, (nr, vs))
      .toMap

  private def byAttr(attrs: Map[Edge, Attrs], f: Attrs => String) =
    attrs
      .groupMap((_, ea) => f(ea))(_._1)
      .zipWithIndex
      .map:
        case ((key, es), nr) => (key, (nr, es.toSeq))
      .toMap

  def attrsLight(
      config: Drawing.Config,
      vAttrs: IndexedSeq[Attrs],
      eAttrs: Map[Edge, Attrs]
  ) =
    val byNodeColor = byAttr(vAttrs, _.nodeColor).filter(_._1.nonEmpty)
    val byNodeLabelColor = byAttr(vAttrs, _.labelColor).filter(_._1.nonEmpty)
    val byNodeStrokeWidth = byAttr(vAttrs, _.strokeWidth.toString)
    val byEdgeColor = byAttr(eAttrs, _.edgeColor).filter(_._1.nonEmpty)
    styles:
      forAllVertices:
        cls("node-arc")(
          css.css("stroke") := "#1f78b4",
          css.css("stroke-width") := 4,
          css.css("fill") := "none"
        )
      forAllVertexLabels:
        cls("vertex-label")(
          css.fontSize := config.labelFont.size,
          css.fontFamily := "sans-serif",
          css.css("fill") := "#000000"
        )
      for (color, (id, vs)) <- byNodeColor do
        forVerticesIn(vs*)(cls(s"node-arc-color-$id")(css.css("stroke") := color))
      for (strokeWidth, (id, vs)) <- byNodeStrokeWidth do
        forVerticesIn(vs*)(cls(s"node-arc-width-$id")(css.css("stroke-width") := strokeWidth))
      for (labelColor, (id, vs)) <- byNodeLabelColor do
        forVertexLabelsIn(vs*)(cls(s"vertex-label-color-$id")(css.css("fill") := labelColor))
      forAllShortEdges:
        cls("edge-arc")(
          css.css("stroke") := "#000000",
          css.css("stroke-width") := 1,
          css.css("fill") := "none"
        )
      forAllLongEdgeLeaders:
        cls("long-edge-leader")(
          css.css("stroke") := "#e31a1c",
          css.css("stroke-width") := 1,
          css.css("fill") := "none"
        )
      for (edgeColor, (id, es)) <- byEdgeColor do
        (forShortEdgesIn(es*) & forLongEdgeLeadersIn(es*)):
          cls(s"edge-arc-color-$id")(css.css("stroke") := edgeColor)
      forAllLongEdgeLabels:
        cls("long-edge-label")(
          css.fontSize := config.labelFont.size * 0.85,
          css.fontFamily := "sans-serif",
          css.css("fill") := "#000000",
          css.textDecoration.underline,
          css.cursor.pointer
        )
      forTheParentSvg(cls("parent")(css.backgroundColor := "#ffffff"))
  end attrsLight
end PearlChainStyles
