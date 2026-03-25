package chunkychains.draw

import chunkychains.core.SimpleGraph.Edge
import scalatags.stylesheet.{StyleSheetFrag, Cls}

import collection.mutable, collection.BitSet

object Styled:
  private enum Target:
    case AllVertices, AllShortEdges, AllVertexLabels, AllLongEdgeLabels,
      AllLongEdgeLeaders, Svg
    case VertexMask(m: BitSet)
    case LabelMask(m: BitSet)
    case EdgeMask(m: BitSet, targetLeaders: Boolean)

  private case class ClassFor(cls: Cls, target: Target):
    def targetsVertex(v: Int) = PartialFunction.cond(target):
      case Target.AllVertices   => true
      case Target.VertexMask(m) => m(v)

    def targetsVertexLabel(v: Int) = PartialFunction.cond(target):
      case Target.AllVertexLabels => true
      case Target.LabelMask(m)    => m(v)

    def targetsShortEdge(e: Edge, n: Int) = PartialFunction.cond(target):
      case Target.AllShortEdges      => true
      case Target.EdgeMask(m, false) =>
        m((e.from min e.to) * n + (e.from max e.to))

    def targetsLongEdgeLabel(e: Edge, n: Int) = PartialFunction.cond(target):
      case Target.AllLongEdgeLabels  => true
      case Target.EdgeMask(m, false) =>
        m((e.from min e.to) * n + (e.from max e.to))

    def targetsLongEdgeLeader(e: Edge, n: Int) = PartialFunction.cond(target):
      case Target.AllLongEdgeLeaders => true
      case Target.EdgeMask(m, true)  =>
        m((e.from min e.to) * n + (e.from max e.to))

    def targetsSvg = target == Target.Svg
  end ClassFor

  class Styles private[Styled] (n: Int):
    private[Styled] val allStyles = mutable.ArrayBuffer.empty[ClassFor]
    private[Styled] def eid(e: Edge) = (e.from min e.to) * n + (e.from max e.to)

    def vertexClasses(v: Int) =
      allStyles.toSeq.filter(_.targetsVertex(v)).map(_.cls)
    def vertexLabelClasses(v: Int) =
      allStyles.toSeq.filter(_.targetsVertexLabel(v)).map(_.cls)
    def shortEdgeClasses(e: Edge) =
      allStyles.toSeq.filter(_.targetsShortEdge(e, n)).map(_.cls)
    def longEdgeLabelClasses(e: Edge) =
      allStyles.toSeq.filter(_.targetsLongEdgeLabel(e, n)).map(_.cls)
    def longEdgeLeaderClasses(e: Edge) =
      allStyles.toSeq.filter(_.targetsLongEdgeLeader(e, n)).map(_.cls)
    def svgClasses = allStyles.toSeq.filter(_.targetsSvg).map(_.cls)

    def styleSheetText =
      allStyles.map(_.cls.structure.stringify(Nil)).mkString("\n")
  end Styles

  class ClsPt private[Styled] (name: String, pseudoSelectors: Seq[String])(using
      s: Styles
  ):
    private def cls(args: Seq[StyleSheetFrag], target: Target) =
      ClassFor(Cls(name, pseudoSelectors, args), target)

    def forAllVertices(args: StyleSheetFrag*) =
      s.allStyles += cls(args, Target.AllVertices)
      this
    def forAllVertexLabels(args: StyleSheetFrag*) =
      s.allStyles += cls(args, Target.AllVertexLabels)
      this
    def forAllShortEdges(args: StyleSheetFrag*) =
      s.allStyles += cls(args, Target.AllShortEdges)
      this
    def forAllLongEdgeLabels(args: StyleSheetFrag*) =
      s.allStyles += cls(args, Target.AllLongEdgeLabels)
      this
    def forAllLongEdgeLeaders(args: StyleSheetFrag*) =
      s.allStyles += cls(args, Target.AllLongEdgeLeaders)
      this
    def forSomeVertices(vs: Int*)(args: StyleSheetFrag*) =
      s.allStyles += cls(args, Target.VertexMask(BitSet(vs*)))
      this
    def forSomeVertexLabels(vs: Int*)(args: StyleSheetFrag*) =
      s.allStyles += cls(args, Target.LabelMask(BitSet(vs*)))
      this
    def forSomeShortEdges(es: Edge*)(args: StyleSheetFrag*) =
      s.allStyles += cls(args, Target.EdgeMask(BitSet(es.map(s.eid)*), false))
      this
    def forSomeLongEdgeLabels(es: Edge*)(args: StyleSheetFrag*) =
      s.allStyles += cls(args, Target.EdgeMask(BitSet(es.map(s.eid)*), false))
      this
    def forSomeLongEdgeLeadera(es: Edge*)(args: StyleSheetFrag*) =
      s.allStyles += cls(args, Target.EdgeMask(BitSet(es.map(s.eid)*), true))
      this
    def forParentSvg(args: StyleSheetFrag*) =
      s.allStyles += cls(args, Target.Svg)
      this
  end ClsPt

  def cls(name: String, pseudoSelectors: String*)(using s: Styles) =
    new ClsPt(name, pseudoSelectors)

  def styles(numberOfVertices: Int)(init: Styles ?=> Unit) =
    given s: Styles = new Styles(numberOfVertices)
    init
    s
end Styled
