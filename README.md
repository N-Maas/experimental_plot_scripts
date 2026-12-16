# experimental_plot_scripts

Plot scripts for (hyper)graph partitioning experiments.

To start a new evaluation, copy `template.R` (or `multiconstraint.R` for a larger example) and
run it from the repository root: `Rscript my_script.R`. Required packages: `install.R`.

## Structure

| File | Content |
| --- | --- |
| `functions.R` | Entry point: loads the libraries, `plots/` and `lib/` |
| `plots/*.R` | The plot implementations (performance profiles, running time plots, ...) |
| `lib/config.R` | `setup(...)`: folders, tex export, sizes, k/epsilon filters, time limit (stored in `cfg`) |
| `lib/aggregation.R` | Aggregation of the runs of an instance (`make_aggreg`, `default_aggreg`, `aggreg_data`) |
| `lib/data.R` | Reading result files (`read_data`, `get_data`, `add_alias`), instance filtering (`filterData`) |
| `lib/output.R` | Writing plots with consistent sizes (`save_plot`) |
| `lib/markers.R` | Marker shapes and line types for line plots (see below) |
| `lib/plot_wrappers.R` | `create_*` (returns the plot) and `plot*` (writes it) for all plot types |
| `lib/combined.R` | Several panels (e.g. one per tag) with a common legend (`plotCombined`) |
| `lib/tables.R` | LaTeX table rows (`printTable`, `printTableRT`, `printTimeTable`) |

## Data

`read_data(files, names, color, ...)` reads one or more csv files, aggregates the runs per
instance (graph, k, epsilon, num_threads, tag) and registers the result under the given name(s).

- **Tags**: taken from the `tag` column; set manually with `tag = "hg"`; or pass a named vector of
  files (`c(hg = "a.csv", irregular = "b.csv")`) to tag each file. Files without tag get `"untagged"`.
- **k and epsilon**: `setup(k = c(2, 128))` (range), `setup(k_values = c(2, 8))`,
  `setup(epsilon = 0.03)`; each can be overridden per `read_data` call. The epsilon of a run is
  taken from the `epsilon` column, so files with several epsilons work (instances are identified
  by graph, k and epsilon).
- **Aggregation**: `default_aggreg` computes `min_`/`avg_` of the objectives, imbalance and running
  times. Columns that do not exist are skipped (using them later in a plot is an error). Extend it
  with `make_aggreg(base = default_aggreg, avg = c("my_column"), derived = rlang::exprs(...))`.
- **Parallel reading**: `read_data_parallel(list("a.csv", "A"), list("b.csv", "B", color = 3), ...)`
  reads and aggregates the files in parallel; each list contains the arguments of one `read_data`
  call. The algorithms are registered in the given order (same colors as sequential calls).
- **Validity**: as before, `timeout`, `failed`, `infeasible` and `invalid` columns; objectives of
  imbalanced/failed/timed out runs are invalidated.

## Colors and markers

Each algorithm gets a color (`color =` palette index or color string, default: next unused color).
With `setup(markers = T)`, algorithms are additionally distinguished by marker shapes and line
types in performance profiles, relative running time plots and legends (`shape =` / `linetype =`
index into `cfg$shapes` / `cfg$linetypes`, default: next unused one). A few markers are placed on
each line (`cfg$marker_count`), shifted per algorithm so that they do not overlap. The line of an
algorithm has a small gap around its own markers (`cfg$marker_gap`, other lines are not affected);
non-filled shapes are drawn with a bolder outline and a white fill. Each marker is drawn directly
after the line of its algorithm. The option can also be set per plot (`markers = T`).

The line style is set with `setup(line_style = ...)` (or per plot): `"auto"` (default: different line
types with markers, otherwise solid), `"per_algorithm"`, or a single line type used for all
algorithms, e.g. `"solid"`, `"dashed"` or `"22"`.

## Plot sizes

Sizes are given for the tikz output (inches); `width` is `"full"` (`text_width`), `"half"`,
`"third"` or a number. The height is computed from the plot by default, so that it fits without
white space (all plots have a fixed aspect ratio). svg output is scaled by `cfg$svg_scale`.
