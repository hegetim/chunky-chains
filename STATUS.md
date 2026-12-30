<!-- SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de> -->
<!-- SPDX-License-Identifier: CC-BY-SA-4.0 -->

# Project status

Chunky Chains is a Scala 3 toolkit for arranging undirected graphs into bounded-capacity bucket chains and rendering them as vertically scrollable SVG drawings. The interactive-by-default `chunky` CLI reads `.gv` files, runs the selected arrangement and drawing pipeline, and writes HTML. [README.md](README.md) covers getting started; [CLI.md](CLI.md) documents the command, its defaults, and limitations.

## Implemented

- Input inspection, validation, single-file and sequential directory processing, overwrite protection, and non-interactive operation.
- Reuse of complete valid bucket assignments, SAT or heuristic bucketwidth search, ordered/adaptive/SAT arrangements, and optional dense SAT bucket integrity.
- Heuristic or SAT max-inner bucket optimization, or preservation of the selected assignment without optimization. Long edges are retained as drawing annotations.
- Confluent track selection or individual edges, SAT or greedy crossing minimization where supported, optional balance, input/default styling, label modes, and optional safe geometry.
- Disconnected graph and isolate handling, including component-wise node-centroid hill climbing. Interior buckets with empty bottom gates are split evenly during crossing-embedding post-processing without dummy separator variables.
- Per-call solver limits, typed feasible/infeasible/unknown results, selected heuristic fallbacks, phase timing, and basic progress messages. `UNKNOWN` is not equated with infeasibility or necessarily a timeout.

## Verification

The latest full suite run after the drawing-option changes passed **102 tests** across 12 ScalaTest suites, using a temporary sbt target directory. `sbt stage` also succeeded with that target, and the staged `chunky --help` launcher ran successfully. These checks do not establish correctness or visual quality for every graph and solver path.

## Open work and limitations

- **Empty-gate geometry:** interior buckets still reserve both gate gaps even when a gate is empty. Explore terminal-style geometry for one empty gate while preserving cyclic order and edge routing; decide separately how to handle two empty gates.
- **Visual checks:** inspect representative drawings, including `watzmann.gv`, for both geometry modes, confluent and individual edges, missing labels, and long edges.
- **Single-bucket drawings:** not supported; the CLI skips them. Empty graphs are rejected.
- **Input IDs:** symbolic and non-sequential vertex IDs are unsupported. Consecutive existing bucket IDs can be normalized even when they do not start at zero.
- **SAT max-inner hints:** the CLI currently requires the input arrangement to fit the model's bucket bound; otherwise it offers heuristic optimization interactively or fails in non-interactive mode.
- **Solver reporting:** phase and elapsed-time reporting exists, but live incumbent/objective bounds and crossing warm starts are future work.
- **Exports and interaction:** HTML is the supported CLI output; standalone SVG export, saving arranged `.gv` files, preview, and reproducible saved configurations have not been implemented.

## Source map

- `src/main/scala/chunkychains/core/`: graph, cluster graph, and subgraph representations.
- `layout/`: ordering, bucket arrangement, refinement, and confluent layout algorithms.
- `optimize/`: bucketwidth, bucket integrity, crossing and biclique optimization, solver expressions, and OR-Tools integration.
- `draw/`: chain embeddings, geometry, SVG drawing, and styles.
- `io/`: `Chunky` CLI, wizard prompts, input selection, inspection, DOT import/export, and drawing pipeline adapters.
- `Main.scala` and `Experiments.scala`: older individual algorithm, drawing, and experiment entry points.
- `src/test/scala/chunkychains/`: ScalaTest suites for the CLI, drawing pipeline, graph inspection, solvers, and layout behavior.
- `build.sbt`: Scala 3.10.1 build, sbt-native-packager configuration, and dependencies including OR-Tools and ScalaTest.

The repository root contains example graphs, drawings, experiment data, and solver artifacts alongside source files; distinguish these from generated build output when cleaning the tree.
