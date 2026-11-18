// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import chunkychains.io.GraphInspection
import GraphInspection.{BucketState, IssueCode, Report}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class GraphInspectionSpec extends AnyFlatSpec with Matchers:
  private def inspect(dot: String): Report =
    val dir = os.temp.dir(prefix = "chunky-inspect-")
    try
      val path = dir / "graph.gv"
      os.write(path, dot)
      GraphInspection.inspect(path)
    finally os.remove.all(dir)

  private def has(report: Report, code: IssueCode): Boolean =
    report.issues.exists(_.code == code)

  "Graph inspection" should "report graph and attribute coverage" in:
    val report = inspect(
      "graph { 0 [label=\"a\", node_color=\"red\"]; 1 [label=\"b\"]; 0 -- 1 [edge_color=\"blue\"]; }"
    )
    val facts = report.facts.get
    report.valid shouldBe true
    report.issues shouldBe empty
    facts.connected shouldBe true
    facts.labels.all shouldBe true
    facts.vertexColors.present shouldBe 1
    facts.edgeColors.present shouldBe 1
    facts.buckets.state shouldBe BucketState.Absent

  it should "reject empty graphs while considering them connected" in:
    val report = inspect("graph {}")
    report.valid shouldBe false
    val facts = report.facts.get
    facts.connected shouldBe true
    facts.minDegree shouldBe -1
    facts.maxDegree shouldBe -1

  it should "reject sparse or symbolic vertex IDs" in:
    val sparse = inspect("graph { 0 -- 2; }")
    sparse.valid shouldBe false
    sparse.facts shouldBe None
    inspect("graph { a -- b; }").valid shouldBe false

  it should "report isolated vertices and disconnectedness" in:
    val report = inspect("graph { 0; 1; }")
    report.valid shouldBe true
    has(report, IssueCode.IsolatedVertices) shouldBe true
    report.facts.get.connected shouldBe false

  it should "report partial bucket assignments" in:
    val report = inspect("graph { 0 [bucket=0]; 1; 0 -- 1; }")
    report.facts.get.buckets.state shouldBe BucketState.Partial
    has(report, IssueCode.PartialBucketAssignments) shouldBe true

  it should "report invalid bucket assignments and capacity" in:
    val report = inspect("graph { bucketCap=bad; 0 [bucket=bad]; 1; 0 -- 1; }")
    report.facts.get.buckets.state shouldBe BucketState.Invalid
    has(report, IssueCode.InvalidBucketAssignments) shouldBe true
    has(report, IssueCode.InvalidCapacity) shouldBe true

  it should "report overfull buckets" in:
    val report = inspect("graph { bucketCap=1; 0 [bucket=0]; 1 [bucket=0]; 0 -- 1; }")
    has(report, IssueCode.OverfullBucket) shouldBe true
    report.facts.get.buckets.longEdges shouldBe Some(0)

  it should "report noncontiguous buckets and long edges" in:
    val report = inspect("graph { bucketCap=2; 0 [bucket=0]; 1 [bucket=2]; 0 -- 1; }")
    has(report, IssueCode.NoncontiguousBuckets) shouldBe true
    report.facts.get.buckets.longEdges shouldBe Some(1)

  it should "reject missing files" in:
    val dir = os.temp.dir(prefix = "chunky-inspect-")
    try GraphInspection.inspect(dir / "missing.gv").valid shouldBe false
    finally os.remove.all(dir)
end GraphInspectionSpec
