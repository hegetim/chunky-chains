<!-- SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de> -->
<!-- SPDX-License-Identifier: CC-BY-SA-4.0 -->

# Chunky CLI guide

`chunky` is an interactive-by-default command for drawing Graphviz `.gv` graphs as HTML. It is the default sbt main class, and `sbt stage` builds a `chunky` launcher. See [README.md](README.md) for installation and a quick start.

```text
chunky [OPTIONS] INPUT
```

The input is a single `.gv` file or a directory. This is one command, not a set of `draw`, `inspect`, or `render` subcommands. An explicitly supplied option skips its corresponding wizard prompt. `--non-interactive` applies the same defaults without reading from the terminal. Capable terminals use arrow-key menus; other terminals use line input. General back-navigation is not supported.

## Input and output

The importer expects a nonempty undirected simple graph with vertex IDs `0` through `n-1`. Disconnected graphs and isolated vertices are supported. Symbolic or non-sequential vertex IDs are not. Existing bucket IDs must be complete and consecutive for reuse; they need not start at zero. A supplied bucket capacity must accommodate the buckets. The wizard offers recalculation if assignments cannot be reused, and explicitly requesting reuse fails instead.

For a file, the default output is `<basename>.html` **in the current working directory**; `-o` specifies an HTML file. For a directory, the immediate `.gv` files are processed in sorted order, with separate prompts per graph. The default output directory is the input directory; `-o` specifies a different directory. Output directories are created as needed.

Existing files require confirmation interactively or `--overwrite` in non-interactive mode. Batch processing continues after failures or skips; the command exits nonzero if any graph fails or is skipped.

## Workflow and defaults

1. **Inspect and arrange.** The CLI reports graph size, degree range, components, isolates, and bucket metadata. Complete, contiguous, capacity-respecting buckets are reused by default. If no valid capacity is supplied with a reusable assignment, the wizard asks for one.
2. **For a new arrangement, choose bucketwidth and capacity.** The bucketwidth search defaults to SAT for at most 150 vertices and to a heuristic for larger graphs. It may be skipped. Capacity defaults to the computed width or heuristic upper bound, if available; otherwise it uses `min(max(1, floor(n/2)), max(1, ceil(1.5 * maxDegree)))`. Smaller capacity can force long edges and does not directly specify the drawing's pixel width.
3. **Select an arrangement.** When a computed width fits the selected capacity, its arrangement is the default. Otherwise, SAT bucket integrity is the default for at most 40 vertices and adaptive arrangement for larger graphs. An ordered arrangement based on a computed width ordering is also available. Dense mode is optional for SAT bucket integrity.
4. **Optimize buckets.** Heuristic optimization is the default; SAT max-inner or no optimization may be selected. Optimization can move vertices, including when reusing an input assignment. Select `--optimization none` to preserve it. The dense bucket limit applies if and only if the selected arrangement came from dense SAT bucket integrity. Long edges are retained as annotations, not passed into the short-edge optimization.
5. **Choose edges and crossings.** Confluent edges, SAT crossing minimization, and balancing are enabled by default. The fast track-aware heuristics `portfolio` (better of the two below), `ordering`, and `track-greedy` are alternatives for confluent edges; they ignore `--balance`. `greedy` remains available only with individual edges. Confluent edges may not preserve individual input edge colors.
6. **Choose appearance and write HTML.** Input styles and explicit input labels are used by default; missing labels are omitted. Standard geometry is the default, with safe geometry available as an opt-in.

Long edges are represented by annotations at their endpoints rather than continuous edges. These depend on vertex labels: if an endpoint has no displayed label, the CLI warns that some annotations will be unusable. `--labels id-fallback` supplies IDs where input labels are missing; `--labels none` suppresses all labels and makes long-edge annotations unusable.

Solver calls default to **1,800 seconds per call**, not per graph or batch. The CLI reports optimal versus feasible results where available. `UNKNOWN` means no conclusion was obtained; it is not necessarily a timeout or proof of infeasibility. Some phases use validated heuristic fallbacks. When no suitable result is available, the wizard may offer retry or an alternative; non-interactive runs fail that graph instead. Phase names and elapsed time are reported while work runs.

## Options

| Option | Meaning |
| --- | --- |
| `-o, --output PATH` | Output HTML file, or output directory for directory input. |
| `--bucketwidth sat\|heuristic\|skip` | Bucketwidth search; default depends on graph size. |
| `--capacity N` | Bucket capacity. |
| `--arrangement reuse\|width\|ordered\|adaptive\|sat` | Arrangement method; available choices depend on existing buckets and whether a width was computed. |
| `--dense` / `--no-dense` | Enable or disable dense SAT bucket integrity; optimization inherits the selected arrangement's dense mode. |
| `--optimization heuristic\|sat\|none` | Bucket optimization; default `heuristic`. |
| `--confluent` / `--no-confluent` | Enable or disable confluent edges; default enabled. |
| `--crossings sat\|portfolio\|ordering\|track-greedy\|greedy` | Crossing minimization; default `sat`. The heuristics ignore `--balance`; `portfolio`, `ordering`, and `track-greedy` require confluent edges, while `greedy` requires `--no-confluent`. |
| `--balance` / `--no-balance` | Balance SAT crossing layouts; default enabled. |
| `--safe-geometry` / `--no-safe-geometry` | Enable or disable safe drawing geometry; default disabled. |
| `--style input\|default` | Use supported input styles or built-in defaults; default `input`. |
| `--labels input\|id-fallback\|none` | Use input labels only, fall back to IDs for missing labels, or suppress labels; default `input`. |
| `--time-limit SECONDS` | Default limit per solver call; default 1800. |
| `--bucketwidth-time-limit SECONDS` | Override the SAT bucketwidth limit. |
| `--integrity-time-limit SECONDS` | Override the SAT bucket-integrity limit. |
| `--max-inner-time-limit SECONDS` | Override the SAT max-inner limit. |
| `--track-time-limit SECONDS` | Override the confluent-track MILP limit. |
| `--crossing-time-limit SECONDS` | Override the SAT crossing limit. |
| `--non-interactive` | Apply defaults without prompting. |
| `--overwrite` | Permit replacement of existing output. |
| `-h, --help` | Show usage. |

The input style mode recognizes `node_color`, `label_color`, and `stroke_width` on vertices and `edge_color` on edges; missing attributes use drawing defaults. Vertex text comes from the DOT `label` attribute. Graph-level `bucketCap` and vertex-level `bucket` attributes supply reusable bucket metadata.

## Examples

```sh
# Interactive drawing; output defaults to ./watzmann.html
chunky watzmann.gv

# Preserve a graph's existing bucket assignment and its vertex colors
chunky --non-interactive --arrangement reuse --optimization none watzmann.gv

# Use individual edges and a fast greedy crossing layout
chunky --non-interactive --no-confluent --crossings greedy graph.gv

# Use the fast track-aware portfolio heuristic with confluent edges
chunky --non-interactive --crossings portfolio graph.gv

# Draw all .gv files in a directory, supplying IDs for missing labels
chunky --non-interactive --labels id-fallback -o drawings graphs
```

For a standalone inspection report without drawing, use `sbt 'runMain chunkychains.io.inspectGraph graph.gv'` or the staged `inspect-graph` launcher. The `GraphInspection` API provides structured facts and diagnostics; a valid input report does not guarantee that every drawing path can run.

## Current limitations

- Single-bucket drawings are skipped. Empty graphs are rejected.
- Interior buckets with an empty gate are split evenly in crossing post-processing, but the drawing geometry still reserves both interior gate gaps.
- SAT max-inner currently requires the initial arrangement to fit its model's bucket bound; otherwise the CLI offers a heuristic interactively or fails in non-interactive mode.
- The command writes HTML, not standalone SVG or arranged `.gv` files. There is no interactive drawing preview or saved configuration.
- Solver progress shows phase and elapsed time, not live objective bounds. Crossing warm starts remain future work.
