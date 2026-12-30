<!-- SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de> -->
<!-- SPDX-License-Identifier: CC-BY-SA-4.0 -->

# Chunky Chains

Chunky Chains is a Scala toolkit for arranging graphs into a chain of bounded-size buckets and drawing them as compact, vertically scrollable diagrams. The `chunky` command reads an undirected Graphviz DOT graph (`.gv`) and produces an HTML page containing an SVG drawing. It supports interactive use, scripted runs, disconnected graphs, and input with existing bucket assignments.

## Installation

Build from source with a JDK and [sbt](https://www.scala-sbt.org/). The project uses Scala 3.10.1 and sbt 1.12.11; sbt resolves the Scala compiler and other dependencies, including OR-Tools.

```sh
sbt stage
```

The launcher is `target/universal/stage/bin/chunky` (or `chunky.bat` on Windows). Alternatively, run the CLI through sbt without staging it:

```sh
sbt 'run --help'
```

## How to use

Run the launcher with an input file. The wizard inspects the graph, asks about layout and drawing options, and writes an HTML file in the current directory by default.

```sh
target/universal/stage/bin/chunky watzmann.gv
```

For scripts, use `--non-interactive` to accept defaults, and specify any choices you want to fix explicitly:

```sh
target/universal/stage/bin/chunky --non-interactive --labels id-fallback -o graph.html graph.gv
```

Pass a directory instead of a file to process its immediate `.gv` files sequentially. With directory input, `-o` names an output directory; otherwise it names an HTML file. Existing output requires confirmation, or `--overwrite` in non-interactive mode. A batch continues after errors and returns a nonzero exit code if any graph fails or is skipped.

Input must be a nonempty undirected simple graph whose vertex IDs are consecutive integers starting at zero. Complete bucket assignments can be reused; choose `--optimization none` to prevent bucket optimization from moving vertices. Existing labels and supported color attributes are used by default, but missing labels are left blank. Long edges are represented by annotations; the CLI warns if missing labels make these unusable.

See [CLI.md](CLI.md) for the workflow, all options, defaults, and limitations. Run `chunky --help` for a concise option list. One-bucket drawings are not currently supported.

## Development and tests

```sh
sbt compile
sbt test
sbt scalafmtAll
```

Sources are under `src/main/scala/chunkychains`; ScalaTest suites are under `src/test/scala/chunkychains`. The project also contains older algorithm and experiment entry points in `Main.scala` and `Experiments.scala`. See [STATUS.md](STATUS.md) for the source map and current limitations.

## Licensing

Source files carry SPDX license headers, generally `AGPL-3.0-or-later`. Documentation files, including this README, use `CC-BY-SA-4.0`; consult each file's header for its applicable license.

## Publication

Most of the algorithms are described in:

- Tim Hegemann, Dominik Jilg, Marie Diana Sieper and Samuel Wolf. [Chunky Chains: Graph Drawing on Narrow Screens (Poster Abstract).](https://dx.doi.org/10.4230/LIPIcs.GD.2026.47) GD 2026, vol. 396 of LIPIcs, pp. 47:01–47:05, Schloss Dagstuhl – Leibniz-Zentrum für Informatik (2026).
- Tim Hegemann, Dominik Jilg, Marie Diana Sieper and Samuel Wolf. [A Combinatorial Framework for Narrow Graph Drawings.](https://arxiv.org/abs/2607.06029) SOFSEM 2027, LNCS, to appear, Springer (2027).

## Contributors

This library has been developed by the [algorithms and complexity group](https://www.informatik.uni-wuerzburg.de/algo), University of Würzburg, Germany.

For contact, email `hegemann` at `informatik.uni-wuerzburg.de`.
