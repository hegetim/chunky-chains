// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.draw

import scala.annotation.targetName
import math.{sin, cos}

case class Vec2D(x: Double, y: Double) derives CanEqual:
  require(!x.isNaN && !y.isNaN, s"$show must not have NaN coordinates")

  @targetName("plus") def +(o: Vec2D) = Vec2D(x + o.x, y + o.y)
  @targetName("minus") def -(o: Vec2D) = Vec2D(x - o.x, y - o.y)
  @targetName("scale") def *(l: Double) = Vec2D(x * l, y * l)
  @targetName("dot") def *(o: Vec2D) = x * o.x + y * o.y
  @targetName("perpDot") def ><(o: Vec2D) = x * o.y - y * o.x

  def unary_- = Vec2D(-x, -y)
  def length = Math.sqrt(x * x + y * y)

  def midwayTo(o: Vec2D) = (o - this) * 0.5 + this
  def cosTo(o: Vec2D) = (this * o) / (length * o.length)

  def flipY = Vec2D(x, -y)
  def unit = this * (1 / length)

  def flipCcw = Vec2D(-y, x)
  def flipCw = Vec2D(y, -x)

  def show = s"($x, $y)"
  override def toString() = s"$x,$y"
end Vec2D

object Vec2D:
  val zero = Vec2D(0, 0)

  def fromPolar(r: Double, phi: Double) = Vec2D(r * cos(phi), r * sin(phi))

  extension (s: Double) @targetName("scale") def *(v: Vec2D) = Vec2D(v.x * s, v.y * s)

  given Ordering[Vec2D] = Ordering.by(Tuple.fromProductTyped)

object Geometry:
  def intersectCircles(c1: Vec2D, r1: Double, c2: Vec2D, r2: Double) =
    val d = (c1 - c2).length
    if d > r1 + r2 || d < (r1 - r2).abs || d == 0 then None
    else
      val l = (r1 * r1 - r2 * r2 + d * d) / (2 * d)
      val h = Math.sqrt(r1 * r1 - l * l)
      val (x1, x2) = (l / d * (c2.x - c1.x), h / d * (c2.y - c1.y))
      val (y1, y2) = (l / d * (c2.y - c1.y), h / d * (c2.x - c1.x))
      Some((Vec2D(x1 + x2 + c1.x, y1 - y2 + c1.y), Vec2D(x1 - x2 + c1.x, y1 + y2 + c1.y)))

  def intersectCircleLine(c: Vec2D, r: Double, v1: Vec2D, v2: Vec2D) =
    val a = (v2 - v1) * (v2 - v1)
    val b = 2 * (v2 - v1) * (v1 - c)
    val e = (v1 - c) * (v1 - c) - r * r
    val d = b * b - 4 * a * e
    if d < 0 then None
    else
      val t1 = (-b + Math.sqrt(d)) / (2 * a)
      val t2 = (-b - Math.sqrt(d)) / (2 * a)
      Some((v1 + t1 * (v2 - v1), v1 + t2 * (v2 - v1)))
  end intersectCircleLine
end Geometry

case class Segment(p1: Vec2D, p2: Vec2D):
  infix def intersect(o: Segment) = Segment.intersection(this, o)
  infix def intersects(o: Segment) = Segment.intersection(this, o).isDefined

  infix def distanceTo(p: Vec2D) =
    if p1 == p2 then (dist = (p - p1).length, closest = p1, t = 0.0)
    else
      val v = p2 - p1
      val t = 0.0 max (1.0 min (((p - p1) * v) / (v * v)))
      val s = p1 + (v * t)
      (dist = (p - s).length, closest = s, t = t)
end Segment

object Segment:
  def intersection(s1: Segment, s2: Segment) =
    val (Segment(Vec2D(x1, y1), Vec2D(x2, y2)), Segment(Vec2D(x3, y3), Vec2D(x4, y4))) = s1 -> s2

    val d = (x1 - x2) * (y3 - y4) - (y1 - y2) * (x3 - x4)
    if d == 0 then None
    else
      val t = ((x1 - x3) * (y3 - y4) - (y1 - y3) * (x3 - x4)) / d
      val u = -((x1 - x2) * (y1 - y3) - (y1 - y2) * (x1 - x3)) / d
      Option.when(0 <= t && t <= 1 && 0 <= u && u <= 1):
        s1.p1 + (s1.p2 - s1.p1) * t
  end intersection
end Segment
