# Changelog

## moneca (development version)

### New Data

- New dataset `inst/extdata/employer_matrix_lombardia.rds`, a sparse
  10,001 x 10,001 `dgCMatrix` between the 10,000 employers with the most
  hirings of residents of Lombardy (2016-06-30 to 2026-06-30), plus a
  `Total` row and column. It counts the same transitions as the other
  matrices (closed transitions between employment episodes with more
  than 8 days without employment): the 2,689,836 transitions with both
  ends among the 10,000 employers, 34.8% of the 7,718,812 transitions.
  These employers account for 53.4% of hirings. Labels are anonymous:
  the hiring rank and the modal ATECO group of the employer (for example
  `"D00001 – 47.7 ..."`); no employer identifier is included. Analyse it
  with
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  on the sparse path.

## moneca 1.9.2

### Performance

- On sparse input,
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  now computes the weight matrix of each level in compiled code (Rcpp),
  in one pass over the column structure of the sparse matrix. On the
  7,967-node ATECO × occupation matrix shipped in `inst/extdata` (median
  of repeated runs, same machine), a complete run with
  `symmetric_method = "sum"` falls from 0.35 s to 0.22 s, and with
  `symmetric_method = "min"` from 4.5 s to 0.12 s. Segments and
  `mat.list` are unchanged. The dense path is unchanged.

## moneca 1.9.1

### Performance

- The merge loop of
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  on sparse input now runs in compiled code (Rcpp). On the 7,967-node
  ATECO × occupation matrix shipped in `inst/extdata` the run time falls
  from about 2.8 s to about 0.6 s. The segments are unchanged. The
  package now contains compiled code and requires a C++ compiler when
  installed from source. Correction (1.9.2): the timing above was
  measured on a build without compiler optimisation; on an optimised
  build the run takes about 0.35 s with 1.9.1 (3.1 s with 1.9.0).
- The final relabelling step of each level of
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  no longer scans the membership once per segment.

### Documentation

- README, vignettes and the help page of
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  describe the limits of
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  and
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  on real mobility tables. Both enumerate cliques: with default
  parameters they exceed 32 GB of memory on the 127-occupation and
  286-sector tables shipped in `inst/extdata`. For these tables
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  is the recommended function. Statements that
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  rejects sparse matrices have been removed.

## moneca 1.9.0

### New Features

- [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  accepts sparse `Matrix` input (for example a `dgCMatrix`). The sparse
  path computes the relative risks, the edges and the merge test on the
  non-zero cells only, so memory grows with the number of non-zero cells
  instead of the square of the number of categories. It returns the same
  segments as the dense path. `mat.list` holds `dgCMatrix` objects.
  `cut.off < 0`, `auto_tune = TRUE` and `reduce_density = TRUE` or
  `"auto"` are not available with sparse input; convert with
  [`as.matrix()`](https://rdrr.io/r/base/matrix.html) to use them.
- New Italian vignette, “moneca_fast2(): funzionamento e applicazione
  alla mobilità tra professioni in Lombardia”. It describes step by step
  how
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  builds the segmentation and applies it to occupational mobility in
  Lombardy.
- New Italian vignette, “moneca_fast2(): documentazione tecnica
  dell’implementazione”. It follows a call to
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  through its internal functions and shows why the pair test is
  equivalent to the clique test of
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md).

### Bug Fixes

- [`segment.quality()`](https://gmontaletti.github.io/MONECA/reference/segment.quality.md)
  returned `NA` in `within.mobility` and `share.of.mobility` when
  `mat.list` held sparse matrices, as with
  `moneca_fast(use.sparse = TRUE)`. It now computes them with the
  `Matrix` methods, without converting the levels to dense matrices.

### New Data

- New dataset `inst/extdata/profession_matrix_lombardia.rds`, a 128 x
  128 integer mobility matrix. It counts transitions between employment
  episodes of residents of Lombardy, from mandatory communications
  (Comunicazioni Obbligatorie), 2016 to 2026. Rows and columns are the
  127 ISTAT occupation codes at three digits, plus a `Total` row and
  column. Only transitions with more than 8 days without employment
  between the two episodes are counted, and the unit is the transition.
  Load it with:

  ``` r

  mx <- readRDS(system.file("extdata", "profession_matrix_lombardia.rds",
                            package = "moneca"))
  ```

- New dataset `inst/extdata/sector_matrix_lombardia.rds`, a 287 x 287
  integer mobility matrix between the 286 ATECO groups (three digits),
  plus a `Total` row and column. Same transitions as
  `profession_matrix_lombardia.rds` (7,718,812). Labels are the group
  names; 32 groups without a name in the source domain are labelled with
  their code.

- New dataset `inst/extdata/sector_profession_matrix_lombardia.rds`, a
  sparse 7,968 x 7,968 `dgCMatrix` between the 7,967 observed pairs of
  ATECO division (two digits) and occupation (three digits), plus a
  `Total` row and column. Armed forces are excluded, as in the
  occupation matrix (7,718,721 transitions). Load it with
  [`readRDS()`](https://rdrr.io/r/base/readRDS.html) and analyse it with
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  or `moneca_fast(use.sparse = TRUE)`.

## moneca 1.8.0

Label-mobility diagnostics and corrections for separating
semantic-attribution noise from real professional mobility.

### New Features

- New
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  returns the same segmentation as
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  without enumerating the cliques of the network. It is intended for
  dense mobility tables, where clique enumeration dominates the run
  time. The output (`segment.list` and `mat.list`) matches
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  on the tested inputs: synthetic grids, and a 127-category real
  mobility table compared with `moneca(use_maximal_cliques = TRUE)`. The
  computation uses base R only.
  - Defaults follow
    [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md):
    `has_margins = TRUE` and `reduce_density = FALSE`.
    [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
    uses `"auto"` for both, so for a table without a totals row and
    column pass `has_margins = "auto"`.
  - Not supported: sparse matrices, `max.clique.size`, `use.sparse`,
    `min.density`, `isolates` and `progress`.
  - `auto_tune = TRUE` is accepted, but this path is not accelerated.
    With `tune_method = "performance"` the selected value depends on run
    times, so results are not reproducible even from the same seed.
  - The returned object has no `segment_metadata` component, as for
    [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md);
    [`moneca_segments()`](https://gmontaletti.github.io/MONECA/reference/moneca_segments.md)
    computes it on request.
  - Timings on a 127-category real mobility table, three levels, median
    of `bench::mark()` runs on macOS (Apple silicon):
    [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
    about 1.7 s, `moneca_fast(use_maximal_cliques = TRUE)` about 0.4 s,
    [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
    about 3 ms, and `moneca_fast2(reduce_density = "auto")` about 6 ms.
    [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
    with `use_maximal_cliques = TRUE` takes about 30 s on the same
    table.
- [`generate_mobility_data()`](https://gmontaletti.github.io/MONECA/reference/generate_mobility_data.md)
  gains an `emission_noise` argument for injecting controlled
  label-mobility noise: each true class is expanded into multiple
  observed codes that share a parent hierarchy and exhibit bidirectional
  cross-emission. When `emission_noise = NULL` (the default), behaviour
  is unchanged.
- New
  [`detect_label_twins()`](https://gmontaletti.github.io/MONECA/reference/detect_label_twins.md)
  scores every observed code pair by a TwinScore that combines
  bidirectional relative-risk reciprocity, low directional asymmetry,
  and an optional hierarchy bonus when both codes share a parent in an
  external code hierarchy.
- New
  [`merge_label_twins()`](https://gmontaletti.github.io/MONECA/reference/merge_label_twins.md)
  collapses pairs flagged as twins into super-codes via union-find
  closure (so chained pairs `A-B`, `B-C` produce a single super-code),
  preserving the grand total of the mobility matrix. The result is a
  smaller square matrix with margins ready for
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  or
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md).
- [`merge_label_twins()`](https://gmontaletti.github.io/MONECA/reference/merge_label_twins.md)
  gains a `max_group_size` parameter (default `Inf`, no behaviour
  change) that bounds the size of any super-code. When finite, merges
  are applied greedily in decreasing `twin_score` order and edges that
  would push a component beyond the cap are recorded in a new
  `dropped_pairs` attribute. Motivated by Italian COB validation: at low
  twin_score cutoffs the transitive closure chained marginal
  reciprocities into super-codes spanning multiple 2-digit categories;
  the cap restores tractable merging.

### Notes

- Scalable clustering backends (hierarchical DC-SBM via `moneca_sbm()`,
  plus future bipartite / flow / NMF / DuckDB directions) now live in
  the sister package
  [`monecascale`](https://github.com/gmontaletti/monecascale). The work
  was briefly developed inside `moneca` on branch `new_directions`
  (v1.8.0.9000 dev line) before being extracted to keep `moneca`’s
  `Suggests` surface light and the clique-based core focused. See
  `reference/moneca/SCALING_ROADMAP.md` for the full roadmap.

### Bug Fixes

- `vignettes/moneca-introduction.Rmd`: updated a stale
  [`plot_moneca_dendrogram()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_dendrogram.md)
  call that used pre-v1.4 parameter names (`color_segments`,
  `show_labels = TRUE`, `label_size`). The arguments partial-matched on
  the post-v1.4 signature, breaking the pkgdown CI with “argument 5
  matches multiple formal arguments”. Now uses
  `color_by = "top_segment"`, `show_labels = "leaves"`, and
  `label_size_leaf`.

## moneca 1.7.2

### Bug Fixes

- [`plot_moneca_dendrogram()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_dendrogram.md):
  v1.7.1’s label-space fix over-corrected, expanding the data y-scale so
  far downward that the tree collapsed into a thin band at the top with
  vast empty space below the labels. The scale is no longer expanded;
  space is reserved via `plot.margin` (sized in millimetres from the
  longest label and `sin(leaf_angle)`) together with
  `coord_cartesian(clip = "off")`, which lets `geom_text` render outside
  the panel into that margin. The tree now occupies the full panel and
  labels sit in the reserved margin below.

## moneca 1.7.1

### Bug Fixes

- [`plot_moneca_dendrogram()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_dendrogram.md):
  leaf labels placed below the leaf row could clip at the panel
  boundary, especially at `leaf_angle = 90` and for long node names. The
  y-scale now expands downward by an amount proportional to
  `max(nchar(leaf_names)) * label_size_leaf * abs(sin(leaf_angle))`, and
  `coord_cartesian(clip = "off")` is applied with a matching
  `plot.margin` so labels render fully into the expanded margin. Affects
  both `vertical = TRUE` (bottom margin) and `vertical = FALSE` (right
  margin under `coord_flip`).

## moneca 1.7.0

### Breaking Changes (opt-out available)

- [`plot_moneca_dendrogram()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_dendrogram.md)
  has been redesigned for readability. The default rendering now uses
  classic L-shaped dendrogram elbows (no more smooth curves) so that the
  level at which two nodes merge is visible as an explicit horizontal
  bar. The new default `height_method = "level"` puts y on an integer
  “Level k” scale so you can read joins directly from the axis. Segment
  colours now propagate down each subtree from its top-level ancestor
  (previously intermediate edges were all black). Internal-node segment
  labels, computed from `meta$levels[[k]]$map$label`, are now actually
  rendered when `show_labels = "both"` or `"internal"`.
- The previous curved renderer is still reachable via `style = "curved"`
  and emits a [`.Deprecated()`](https://rdrr.io/r/base/Deprecated.html)
  message. Plan to remove it in v2.0.0.

### New Features

- [`plot_moneca_dendrogram()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_dendrogram.md)
  gains: `top_level` (highest level to render), `style`
  (`"elbow"`/`"curved"`), `color_by`
  (`"top_segment"`/`"level"`/`"none"`), `show_labels`
  (`"leaves"`/`"both"`/`"internal"`/`"none"`), `highlight` (leaf name or
  index to draw a bold path to the root), `level_guides`,
  `level_axis_labels`, `leaf_angle`, `leaf_label_position`
  (`"below"`/`"on_axis"`), `label_size_leaf`, `label_size_internal`,
  `highlight_width`. Leaf angle auto-rotates for wide hierarchies (90°
  when n \> 20, 45° when n \> 10).

## moneca 1.6.0

### New Features

- [`plot_moneca_hierarchical()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_hierarchical.md)
  gains a `label_levels` parameter for fine-grained control over which
  segment-hierarchy levels receive labels. `NULL` (default) preserves
  the prior behaviour (top tier + sub tier, plus leaf when
  `show_node_labels = TRUE`). `"all"` labels every level from 1 to
  `top_level`; `"none"` suppresses every label. An explicit integer
  vector like `c(top_level, top_level - 2L)` lets you label intermediate
  tiers and skip others. Sizes for intermediate levels interpolate
  linearly between `label_size_sub` and `label_size_leaf`.

## moneca 1.5.1

### Bug Fixes

- [`plot_moneca_hierarchical()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_hierarchical.md):
  fixed an off-by-one in the recursion that caused the outermost regions
  to be drawn at level `top_level - 1` instead of the requested
  `top_level`. With `top_level = k` the outermost partition now
  corresponds exactly to `meta$levels[[k]]$groups`. The recursion is now
  seeded at a virtual root one level above `top_level`; the synthetic
  root region is filtered out before rendering and before the public
  `attr(p, "moneca_regions")` is attached. A regression test asserts the
  outer-region count equals the segment count at the requested level for
  every `top_level` in `2:n_levels`.

## moneca 1.5.0

### New Features

- [`plot_moneca_hierarchical()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_hierarchical.md)
  — new top-down recursive renderer for nested MONECA segments. Solves
  the hull-overlap problem of
  [`plot_moneca_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_ggraph.md)
  at levels \> 1 by partitioning the canvas into non-overlapping
  circular regions at the chosen anchor level (default: the most
  aggregated level) and recursively packing sub-segments inside their
  parent region. Each region carries two labels — the current level
  (large, bold) and the preceding level (smaller) — making the hierarchy
  readable at a glance. Supports `circle_pack` (via the optional
  `packcircles` package), `fr_pack`, and `stress_pack` meta-layouts.
  Returns a single `ggplot` object. See
  [`?plot_moneca_hierarchical`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_hierarchical.md).

## moneca 1.4.0

### Bug Fixes

- Fixed memory blow-up in `moneca_fast(use.sparse = TRUE)`: the sparse
  path now preserves `dgCMatrix` sparsity end-to-end via new internal
  helpers (weight matrix, segment aggregation, edge extraction, and
  `pmin` symmetrization). Memory now scales with the number of non-zero
  mobility cells rather than `n^2`.
- Fixed sparse-vs-dense parity regression in
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  at segmentation level 2+ on inputs with `n >= 300`. The dense path
  produces `NaN` at positions where core = 0 and expected count = 0
  (0/0), which propagates through `rr + t(rr)` and drops the edge; the
  sparse path previously treated the missing reciprocal as a silent zero
  and kept those edges, diverging from
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md).
  `weight_matrix_sparse()` now detects reciprocal-NaN positions and
  drops them to match the dense contract. Inf values (x/0 with x \> 0,
  arising from inconsistent margins) are now preserved on the sparse
  path instead of being dropped, again matching the dense path.

### New Features

- Sparse mobility matrices (`dgCMatrix`) are now auto-detected and
  routed through the sparse path without setting `use.sparse = TRUE`.
- [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  `use_maximal_cliques` argument accepts `"auto"`: uses
  [`igraph::edge_density`](https://r.igraph.org/reference/edge_density.html)
  of the post-cut-off weight graph to choose between all-cliques and
  maximal-cliques per level. On the 127x127 Lombardy real fixture
  (density \> 0.12), auto routes to maximal and produces a ~12x
  wall-time speedup; on sparse synthetic fixtures it stays on the
  all-cliques path and preserves bit-exact parity with
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md).
  Default remains `FALSE`.
- `moneca_fast(use.sparse = TRUE)` on a dense base matrix with \> 50%
  non-zero density now emits an informational message and falls back to
  the dense path (no wall-time benefit from sparse storage on dense
  data, ~20% memory overhead). Passing an explicit `sparseMatrix` still
  forces the sparse path.
- [`segment.membership.dataframe()`](https://gmontaletti.github.io/MONECA/reference/segment.membership.dataframe.md)
  gains a `label_strategy` parameter (`"strength"` default, preserving
  backward compatibility; `"mass"` new). Mass-based labels pick the
  segment member with the largest mobility volume (row + column margins
  of `mat.list[[1]]`) and are independent of `cut.off` and
  `small.cell.reduction`.

### Performance

- Vectorised the node-to-clique precomputation in
  `find.segments.fast()`. Replaces a nested R-level scatter-write loop
  (≈35% of non-GC self-time on the real 127x127 fixture per profiling
  sec. 10.3) with an `unlist`/`rep.int`/`split` idiom. No change to
  output. Measured ~23% wall-time reduction on
  `symmetric_method = "min"` and ~36% on `use_maximal_cliques = TRUE`.

### Internal

- Removed unused internal `weight_matrix_optimized()` helper.
- [`segment.membership.dataframe()`](https://gmontaletti.github.io/MONECA/reference/segment.membership.dataframe.md)
  now precomputes the representative-score vector once per call instead
  of recomputing
  [`weight.matrix()`](https://gmontaletti.github.io/MONECA/reference/weight.matrix.md)
  for every multi-member entity. This also removes a latent bug where an
  error inside the former `tryCatch` fallback silently left the
  representative index undefined or stale.

## moneca 1.3.0

### New Features

- Added `symmetric_method` parameter to
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md):
  supports `"min"` (min-reciprocity) as alternative to the default
  `"sum"`. The `"min"` method down-weights one-way bridges and produces
  tighter clusters on matrices with strong directional asymmetry.
- New exported functions
  [`compute_asymmetry_scores()`](https://gmontaletti.github.io/MONECA/reference/compute_asymmetry_scores.md)
  and
  [`flag_asymmetric_segments()`](https://gmontaletti.github.io/MONECA/reference/flag_asymmetric_segments.md)
  for diagnosing directional asymmetry within segments.

### Bug Fixes

- Fixed
  [`print.moneca_comparison()`](https://gmontaletti.github.io/MONECA/reference/print.moneca_comparison.md)
  registration as S3 method to ensure proper dispatch.
- Restored
  [`reduce_density()`](https://gmontaletti.github.io/MONECA/reference/reduce_density.md)
  default method to `"svd"` to maintain compatibility without requiring
  RcppML dependency.

### Documentation

- Clarified documentation for
  [`compute_asymmetry_scores()`](https://gmontaletti.github.io/MONECA/reference/compute_asymmetry_scores.md)
  regarding mean-pair weighting in asymmetry calculations.

## moneca 0.9.2

### Maintenance Release

#### Bug Fixes

- **Fixed
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  algorithmic correctness**: The function now produces identical results
  to
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  by implementing consistent clique progression logic. Previously,
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  would sometimes miss valid cliques that
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  would find, leading to different clustering outcomes.

- **Fixed
  [`print.moneca()`](https://gmontaletti.github.io/MONECA/reference/print.moneca.md)
  edge case**: The print method now correctly handles 1x1 matrices
  without errors. Previously, attempting to print a moneca object with a
  single-element matrix at any level would cause an indexing error.

#### Documentation

- **Added performance analyses**: Comprehensive benchmarking comparing
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md),
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md),
  and `moneca_parallel()` implementations. Results show all three now
  produce identical outputs while offering different performance
  characteristics for various dataset sizes.

#### Project Maintenance

- **Cleaned up repository structure**: Moved development scripts,
  benchmarks, and analysis files to reference directory to maintain
  clean R package structure.

## moneca 0.9.1

### Maintenance Release

- Version bump for maintenance and documentation updates
- All core functionality remains stable from v0.9.0

## moneca 0.9.0

### Breaking Changes

- **Removed `moneca_fast_fixed()` function**: This experimental function
  was outdated and inconsistent with the v0.9.0 fixes. Users should use
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  instead, which now includes all optimizations and the
  `use_maximal_cliques` parameter for explicit control.

- **Fixed clique detection inconsistencies across implementations**: All
  three implementations
  ([`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md),
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md),
  `moneca_parallel()`) now use **all cliques by default** for
  algorithmic correctness and reproducibility. Previously:

  - [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
    and `moneca_parallel()` were silently switching to maximal cliques
    for graphs with edge_density \> 0.6 && n_vertices \> 15
  - [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
    was always using maximal cliques
  - This caused the three implementations to produce different
    clustering results

- **New explicit user control**: Added `use_maximal_cliques` parameter
  to all three functions:

  - Default: `FALSE` (use all cliques - algorithmic fidelity)
  - Set to `TRUE` for performance optimization on very dense graphs
  - No more automatic switching - user makes explicit choice

- **Removed automatic fallback logic** from igraph compatibility layer
  to prevent unintended behavior changes

### Impact

- **Scientific correctness**: All implementations now produce identical
  results by default
- **Reproducibility**: Results are consistent across
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md),
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md),
  and `moneca_parallel()`
- **Performance**: Users with very dense graphs can explicitly enable
  `use_maximal_cliques=TRUE`
- **Migration**: If you were relying on the previous behavior, set
  `use_maximal_cliques=TRUE` explicitly

### New Features

- **Algorithm equivalence tests**: Added comprehensive test suite
  (`test-algorithm-equivalence.R`) validating that all implementations
  produce identical results

### Bug Fixes

- Fixed architectural issue where wrapper layer (igraph_compatibility.R)
  was overriding algorithm-level clique selection decisions
- Removed conflicting threshold checks (0.6/15 in wrapper vs 0.7/20 in
  algorithm layer)
- Changed
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  default for `min.density` from 0.01 to 0 (disabled) to ensure
  algorithmic fidelity. Users wanting early stopping optimization can
  explicitly set `min.density > 0`.

## moneca 0.8.1

### Bug Fixes

- **Fixed `calculate_gini()` Gini coefficient calculation**: The
  function now correctly includes zero values in the inequality
  calculation, aligning with the standard mathematical definition and
  documented behavior. Previously, the function incorrectly filtered out
  zeros before calculation, which led to underestimating inequality in
  distributions with isolates or highly centralized networks (e.g., star
  networks). This fix improves the accuracy of network structure metrics
  in cutoff sensitivity analysis.

## moneca 0.7.0

### Major New Features

#### **Temporal Analysis Framework**

- **Added comprehensive temporal clustering analysis**:
  - `moneca_temporal()`: Moving window clustering for time series of
    mobility matrices
  - Maintains stable segment labels across time periods using Hungarian
    algorithm
  - Tracks segment evolution and transitions over time
  - Supports multiple aggregation methods (mean, sum, weighted) for
    temporal windows
  - Parallel processing support for efficient temporal analysis
- **Temporal stability assessment**:
  - `temporal_stability_analysis()`: Comprehensive stability metrics
    over time
  - [`assess_clustering_stability_parallel()`](https://gmontaletti.github.io/MONECA/reference/assess_clustering_stability_parallel.md):
    Multi-core stability evaluation
  - Tracks clustering consistency across different time windows
  - Provides stability scores and temporal robustness metrics
- **Advanced temporal visualization**:
  - `plot_temporal_segments()`: Network evolution visualization across
    time
  - `plot_alluvial_diagram()`: Flow-based visualization of segment
    transitions
  - `plot_segment_timeline()`: Temporal progression of individual
    segments
  - `plot_transition_heatmap()`: Heatmap visualization of segment
    transitions
  - `plot_stability_metrics()`: Temporal stability trend visualization
- **Temporal data management**:
  - `aggregate_mobility_window()`: Efficient temporal window aggregation
  - `match_segments_across_time()`: Intelligent segment matching between
    time periods
  - `compute_transition_matrix()`: Segment-to-segment transition
    analysis
  - `export_node_trajectories()`: Node-level temporal trajectory
    extraction

#### **Enhanced Documentation**

- **Comprehensive temporal analysis examples**:
  - Added `example_temporal_analysis.R` with practical workflows
  - Complete documentation for all temporal functions with roxygen2
  - Integration examples showing temporal analysis with auto-tuning
  - Performance optimization guides for large temporal datasets
- **New temporal-specific test suite**:
  - `test-temporal-clustering.R`: Core temporal functionality validation
  - `test-temporal-stability.R`: Stability analysis testing
  - Comprehensive edge case handling and error validation

### Performance Improvements

#### **Temporal Processing Optimization**

- **Parallel temporal analysis**: Multi-core processing for temporal
  windows
- **Memory-efficient aggregation**: Optimized matrix operations for
  large time series
- **Progressive stability assessment**: Efficient bootstrap-based
  temporal stability
- **Caching system**: Avoid redundant computations across temporal
  windows

### API Enhancements

#### **Temporal Analysis Integration**

- All temporal functions integrate seamlessly with existing moneca
  workflow
- Temporal results maintain full compatibility with standard moneca
  objects
- Enhanced print methods for temporal analysis results
- Comprehensive progress reporting for long-running temporal analyses

#### **New S3 Classes**

- `moneca_temporal`: Primary temporal analysis results object
- `temporal_stability`: Stability analysis results with specialized
  methods
- Custom print methods for clear temporal result interpretation

### Breaking Changes

**None** - Full backward compatibility maintained. All temporal
functionality is additive.

## moneca 0.6.0

### Major New Features

#### **Comprehensive Auto-Tuning Framework**

- **Added advanced parameter optimization**:
  - Automatic selection of optimal `small.cell.reduction` parameter
    values
  - Six sophisticated optimization methods available
  - Eliminates manual parameter selection and improves clustering
    quality
  - Fully integrated into all main MONECA functions
- **Auto-tuning methods implemented**:
  - `stability`: Bootstrap-based stability assessment (recommended
    default)
  - `quality`: Clustering quality optimization using silhouette and
    modularity
  - `performance`: Balanced approach optimizing quality vs computational
    speed
  - `pareto`: Multi-objective optimization with Pareto frontier analysis
  - `cross_validation`: K-fold cross-validation for conservative
    parameter selection
  - `bayesian`: Gaussian Process optimization (requires GPfit package)
- **Enhanced main functions with auto-tuning**:
  - [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md):
    Core function with `auto_tune` and `auto_tune_method` parameters
  - [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md):
    Optimized version with auto-tuning capabilities
  - `moneca_fast_fixed()`: Fixed-algorithm version with auto-tuning
  - `moneca_parallel()`: Parallel processing version with auto-tuning
  - [`weight.matrix()`](https://gmontaletti.github.io/MONECA/reference/weight.matrix.md):
    Weight matrix computation with parameter optimization
  - `weight.matrix.parallel()`: Parallel weight matrix with auto-tuning

### New Functions

#### **Core Auto-Tuning Functions**

- [`auto_tune_small_cell_reduction()`](https://gmontaletti.github.io/MONECA/reference/auto_tune_small_cell_reduction.md):
  Main auto-tuning function with comprehensive optimization strategies
- `auto_tune_small_cell_reduction_enhanced()`: Enhanced version with
  advanced features and performance improvements
- [`generate_candidate_values()`](https://gmontaletti.github.io/MONECA/reference/generate_candidate_values.md):
  Intelligent candidate parameter generation using data-driven methods
- [`assess_clustering_stability()`](https://gmontaletti.github.io/MONECA/reference/assess_clustering_stability.md):
  Bootstrap-based stability assessment for parameter evaluation
- [`compute_tuning_metrics()`](https://gmontaletti.github.io/MONECA/reference/compute_tuning_metrics.md):
  Comprehensive clustering quality metrics computation
- `compute_extended_quality_metrics()`: Extended quality assessment with
  additional measures
- `select_optimal_parameter()`: Parameter selection with multiple
  optimization strategies

#### **Multi-Objective Optimization**

- `pareto_optimization()`: Multi-objective optimization with Pareto
  frontier analysis
- `compute_pareto_front()`: Pareto front computation for
  quality/performance trade-offs
- `bayesian_parameter_optimization()`: Bayesian optimization using
  Gaussian Processes
- `cross_validation_tuning()`: Cross-validation based parameter
  selection
- `adaptive_candidate_generation()`: Dynamic candidate generation based
  on search progress

#### **Performance Optimization**

- `parallel_stability_assessment()`: Multi-core stability assessment for
  faster tuning
- `cached_weight_matrix_computation()`: Caching system for repeated
  weight matrix calculations
- `performance_aware_tuning()`: Speed-optimized tuning for large
  datasets
- `early_stopping_optimization()`: Early termination for efficient
  candidate screening

#### **Visualization and Analysis**

- `plot_tuning_results()`: Comprehensive visualization of auto-tuning
  results
- `plot_pareto_front()`: Pareto frontier visualization for
  multi-objective results
- `parameter_sensitivity_plot()`: Sensitivity analysis visualization
- `tuning_convergence_plot()`: Convergence analysis for optimization
  methods

### Enhanced Documentation

#### **New Vignettes**

- **Auto-Tuning Guide**: Comprehensive 50+ page guide covering:
  - Detailed explanation of all auto-tuning methods
  - Performance comparison and benchmarking
  - Best practices and method selection guidelines
  - Advanced use cases and troubleshooting
  - Real-world examples with before/after comparisons
- **Updated Introduction Vignette**: Added extensive auto-tuning section
  with:
  - Practical examples showing manual vs auto-tuned results
  - Method comparison visualizations
  - Parameter selection guidelines
  - Performance optimization tips

#### **Enhanced Function Documentation**

- Complete roxygen2 documentation for all auto-tuning functions
- Comprehensive examples demonstrating all optimization methods
- Cross-references between related functions
- Parameter selection guidance and best practices

### API Enhancements

#### **Backward Compatibility**

- All existing functions maintain full backward compatibility
- Auto-tuning is opt-in (`auto_tune = FALSE` by default)
- Manual parameter specification continues to work unchanged
- No breaking changes to existing workflows

#### **New Parameters Across Main Functions**

- `auto_tune`: Enable/disable automatic parameter optimization
- `auto_tune_method`: Select optimization strategy
- `n_trials`: Number of trials for stability assessment
- `performance_weight`: Balance between quality and speed (0-1 scale)
- `candidate_values`: Custom parameter ranges for testing
- `seed`: Reproducibility control for optimization
- `verbose`: Progress reporting during auto-tuning
- `parallel_cores`: Multi-core processing for faster optimization

#### **Auto-Tuning Result Attributes**

- All auto-tuned results include comprehensive metadata:
  - `auto_tune_result`: Complete optimization results
  - `best_parameter`: Selected optimal parameter value
  - `best_score`: Optimization score achieved
  - `method`: Auto-tuning method used
  - `evaluation_time`: Time spent on optimization
  - `all_results`: Complete candidate evaluation results

### Performance Improvements

#### **Computational Efficiency**

- **Multi-core processing**: Parallel evaluation of parameter candidates
- **Caching system**: Avoid redundant weight matrix computations
- **Early stopping**: Intelligent termination for faster optimization
- **Memory optimization**: Efficient handling of large mobility matrices
- **Progress reporting**: Real-time feedback during long-running
  optimizations

#### **Speed Optimizations**

- Performance-aware tuning method for time-constrained scenarios
- Adaptive candidate generation reducing unnecessary evaluations
- Optimized stability assessment using efficient resampling strategies
- Parallel processing support across all auto-tuning methods

### Quality Improvements

#### **Enhanced Clustering Assessment**

- Multiple quality metrics: silhouette score, modularity, clustering
  coefficient
- Network density and connectivity analysis
- Stability assessment across data perturbations
- Cross-validation for robust parameter selection
- Extended quality metrics for comprehensive evaluation

#### **Robust Optimization**

- Multiple independent trials for stability assessment
- Bootstrap resampling for robust quality estimation
- Cross-validation to prevent overfitting
- Multi-objective optimization considering multiple criteria
  simultaneously

### Technical Infrastructure

#### **Dependencies and Compatibility**

- Added GPfit to Suggests for Bayesian optimization (optional)
- Enhanced parallel processing using the parallel package
- Maintained full igraph compatibility (\>= 1.3.0)
- All auto-tuning functions work with existing MONECA data structures

#### **Code Architecture**

- Modular auto-tuning framework with clean separation of concerns
- Consistent API across all optimization methods
- Comprehensive error handling and validation
- Extensive unit tests for all auto-tuning functionality

### Migration Guide

#### **For New Users**

``` r

# Recommended workflow with auto-tuning
library(moneca)
data <- generate_mobility_data(n_classes = 6, seed = 123)

# Use stability method for general analysis
result <- moneca(data, segment.levels = 2, 
                 auto_tune = TRUE, auto_tune_method = "stability")

# Check auto-tuning results
auto_info <- attr(result, "auto_tune_result")
print(paste("Optimal parameter:", auto_info$best_parameter))
```

#### **For Existing Users**

- Existing code continues to work unchanged
- Add `auto_tune = TRUE` to enable optimization
- Compare results: `moneca(data, auto_tune = TRUE)` vs manual parameters
- Gradual migration: test auto-tuning on subset of analyses first

### Breaking Changes

**None** - Full backward compatibility maintained

## moneca 0.5.9

### New Features

- **Added moneca_fast_fixed() function**:
  - New optimized implementation with adaptive clustering strategies
  - Automatic algorithm selection based on graph density
  - Hybrid approach combining maximal clique enumeration and greedy
    processing
  - Maintains full API compatibility with existing moneca functions
  - All three implementations (original, fast, fast_fixed) remain active
    and available
- **Enhanced clique detection algorithms**:
  - Implemented find.segments.greedy() for high-density graphs (density
    \> 0.8)
  - Optimized clique membership matrix processing for moderate-sized
    problems
  - Direct clique testing for large-scale problems to reduce memory
    usage
  - Early stopping conditions based on edge density thresholds

### Performance Improvements

- **Critical performance fixes for large-scale networks**:
  - Resolved exponential clique explosion issue that caused hanging on
    270x270+ matrices
  - Performance improvement: reduces computation time from hours to
    seconds for large matrices
  - Memory-efficient processing with sparse matrix support
  - Enhanced progress reporting and error handling for large-scale
    analyses
- **Adaptive algorithm selection**:
  - Density \> 0.8: Uses greedy edge processing (similar to original
    moneca approach)
  - Moderate density: Uses maximal clique enumeration with size limits
  - Sparse networks: Early termination with individual node segments
  - Automatic fallback mechanisms ensure robust performance across all
    network types

### Technical Improvements

- **Enhanced igraph compatibility**:
  - Robust version detection for igraph \>= 1.3.0
  - Automatic function mapping between old and new igraph APIs
  - Custom wrapper functions for consistent behavior across versions
- **Backward compatibility maintained**:
  - All existing functions continue to work unchanged
  - Identical output structure and format across all implementations
  - Parameter compatibility ensures seamless migration between
    implementations

## moneca 0.5.1

### Bug Fixes

- **Fixed vignette build error in plot_stair_ggraph()**:
  - Resolved parameter conflict where ‘show_segments’ was being passed
    multiple times to plot_moneca_ggraph()
  - Fixed duplicate parameter passing that caused vignette build
    failures
  - Improved parameter handling in stair plot visualization function

## moneca 0.5.0

### New Features

- **Enhanced segment naming in plotting functions**:
  - [`plot_moneca_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_ggraph.md),
    [`plot_ego_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_ego_ggraph.md),
    and
    [`plot_stair_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_stair_ggraph.md)
    now support advanced segment naming options
  - Added support for custom dataframe-based segment labeling via
    `segment_naming` parameter
  - Can now provide a dataframe with `segment` and `label` columns for
    custom segment names
  - Maintains full backward compatibility with existing boolean and
    string options
  - Enhanced documentation with comprehensive examples of all naming
    options

### Improvements

- **Flexible segment labeling system**:
  - Support for dataframe input:
    `data.frame(segment = c(1, 2), label = c("Group A", "Group B"))`
  - Automatic matching of segment numbers to custom labels
  - Robust error handling for invalid dataframe formats
  - Clear validation messages for proper dataframe structure
- **Updated vignettes and documentation**:
  - All plotting function examples now demonstrate the new segment
    naming capabilities
  - Enhanced vignette with practical examples of custom segment labeling
  - Improved function documentation with detailed parameter descriptions

### Technical Changes

- Enhanced parameter validation for segment naming options
- Improved error messages for invalid segment naming inputs
- Better integration of custom labels with existing plotting workflows

## moneca 0.4.0

### Major Changes

- **Package renamed to moneca** (lowercase):
  - All references updated throughout codebase
  - Installation command now: `install_github("gmontaletti/moneca")`
  - Load with:
    [`library(moneca)`](https://gmontaletti.github.io/MONECA/)
- **New maintainer**: Giampaolo Montaletti
  <giampaolo.montaletti@gmail.com>
  - This is now a maintained fork of the original MONECA package
  - Full attribution to original authors preserved
  - Active maintenance and development continues
- **Enhanced authorship attribution**:
  - **Jonas Touboel**: Original algorithm design and methodology
  - **Anton Grau Larsen**: Original package development and
    implementation  
  - **Giampaolo Montaletti**: Current maintainer, modernization, and new
    features

### Documentation Updates

- **README.md**: Added comprehensive “About this Fork” section with:

  - Clear explanation of fork relationship to original MONECA
  - Full credits to original authors
  - Summary of key improvements and modernizations
  - Updated installation instructions

- **DESCRIPTION**: Updated with proper <Authors@R> field and ORCID
  information

- **Package documentation**: Updated throughout to reflect new package
  name

### Technical Notes

- All existing functionality remains unchanged
- Backward compatibility maintained for all functions
- No breaking changes to user-facing APIs
- Package namespace updated to moneca throughout

## moneca 0.3.3 (former MONECA)

### Improvements

- **Enhanced network statistics with weighted degrees**:
  - [`print.moneca()`](https://gmontaletti.github.io/MONECA/reference/print.moneca.md)
    now uses strength (weighted degree) instead of simple degree counts
  - Statistics now represent mobility **volume** rather than just
    connection counts
  - More accurate representation of node importance in weighted mobility
    networks
  - Updated documentation explains difference between degree and
    strength
  - Section renamed to “Detailed Weighted Degree Distributions
    (Strength)”

### Technical Changes

- Replaced [`degree()`](https://r.igraph.org/reference/degree.html) with
  [`strength()`](https://r.igraph.org/reference/strength.html) in
  network statistics calculations
- Updated output labels to reflect weighted degree metrics:
  - “Total Weighted Connections (Strength In + Out)”
  - “Outward Mobility Strength (Weighted Out-Degree)”
  - “Inward Mobility Strength (Weighted In-Degree)”
- Enhanced technical documentation with strength vs degree definitions

## moneca 0.3.2

### Breaking Changes

- **Removed experimental analysis functions**:
  - Removed `moneca_comprehensive_analysis()` - functionality integrated
    into enhanced print method
  - Removed `segment_mobility_analysis()` - use standard analysis
    functions instead
  - These functions were experimental and better served by existing core
    functions

### Improvements

- **Enhanced print.moneca() method**:
  - Now displays all previously hidden statistics by default
  - Clearer labeling and organization of output
  - Shows level-specific mobility concentration (not just average)
  - Includes detailed degree distributions with
    `show.degree.stats = TRUE` (default)
  - Better formatted output with clear section headers
- **New vignette**: “moneca-statistics” explaining all statistics in
  detail

### Documentation

- Comprehensive guide to interpreting moneca statistics
- Clear explanations of each metric with examples
- Practical interpretation guidelines

## moneca 0.3.1

### New Features

- **Segment-level mobility analysis**: New `segment_mobility_analysis()`
  function
- **Enhanced dendrogram visualization**: Improved
  [`plot_moneca_dendrogram()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_dendrogram.md)
  with better styling

## moneca 0.3.0

### New Features

- **Perfect dendrogram visualization**: Zero crossing lines in
  hierarchical plots
- **Comprehensive analysis function**: New
  `moneca_comprehensive_analysis()`

## moneca 0.2.9

### Improvements

- Enhanced documentation and visualizations
- Better error handling in analysis functions

## moneca 0.2.8

### New Features

- **New algorithm comparison vignette**:
  - Comprehensive comparison of
    [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
    vs
    [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
    algorithms
  - Detailed step-by-step workflow explanations for both algorithms
  - Performance benchmarking and practical usage guidelines
  - Parameter tuning recommendations for
    [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  - Neutral analysis of pros and cons for each approach

### Bug Fixes

- **Fixed ggplot2 guide warnings**:
  - Removed inappropriate
    [`guide_colourbar()`](https://ggplot2.tidyverse.org/reference/guide_colourbar.html)
    warning for edge colors in
    [`plot_ego_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_ego_ggraph.md)
  - Added `guide = "none"` to
    [`scale_edge_color_viridis()`](https://ggraph.data-imaginist.com/reference/scale_edge_colour.html)
    to suppress unwanted legend
- **Fixed hull positioning in
  [`plot_moneca_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_ggraph.md)**:
  - Completely restructured hull rendering to place hulls in background
    layer
  - Fixed coordinate extraction to properly align hulls with node
    positions
  - Eliminated duplicate hull rendering code
  - Improved layer ordering: hulls → edges → nodes → labels

### Improvements

- Cleaner visualization output with proper layer ordering
- Better hull positioning that actually contains the nodes
- More robust coordinate handling for custom layouts
- Enhanced documentation with detailed algorithm internals

## moneca 0.2.7

### Bug Fixes

- **Fixed igraph clique warning**:
  - Added wrapper functions `moneca_cliques()` and
    `moneca_max_cliques()` that automatically convert directed graphs to
    undirected before clique calculations
  - Eliminated “Edge directions are ignored for maximal clique
    calculation” warning
  - Enhanced igraph compatibility layer with proper clique handling

### Improvements

- Cleaner console output with suppressed igraph warnings
- Better handling of directed vs undirected graphs in clique operations

## moneca 0.2.6

### Code Modernization

- **Complete Danish to English translation**:
  - Translated all Danish comments to English throughout the codebase
  - Renamed Danish variable names to English equivalents:
    - `gruppe` → `group`
    - `grupper` → `groups`
    - `niv.nu` → `level.current`
    - `niv.ned` → `level.below`
    - `bejler` → `candidate`
    - `klike` → `clique`
    - `potentiel.klike` → `potential.clique`
  - Updated function names: `bejler.test` → `clique.test`
  - Improved code readability and accessibility for international users

### Improvements

- Better code documentation with clear English comments
- More intuitive variable naming throughout the package
- Enhanced maintainability for future development

## moneca 0.2.5

### Major Fixes

- **Fixed hull positioning in
  [`plot_moneca_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_ggraph.md)**:
  - Hulls now properly contain vertices using actual ggraph layout
    coordinates
  - Improved coordinate extraction to match node positions exactly
  - Fixed layer ordering issues that caused hulls to appear disconnected
  - Each segment hull now renders individually for better visual
    accuracy

### New Features

- **Enhanced
  [`plot_stair_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_stair_ggraph.md)
  with first level visualization**:
  - Added `include_first_level = TRUE` parameter to show individual
    classes
  - Level 1 shows all individual classes without segmentation
  - Complete progression visualization from individual classes to final
    segments
  - Better understanding of segmentation evolution across hierarchical
    levels

### Improvements

- More robust hull rendering that works with both automatic and custom
  layouts
- Consistent visualization approach across all modern plotting functions
- Better documentation for stair plot parameters

## moneca 0.2.4

### Bug Fixes

- Fixed hull positioning in
  [`plot_moneca_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_ggraph.md):
  - Hulls now properly contain vertices instead of being plotted aside
  - Improved coordinate extraction to align with ggraph layout system
  - Better handling of both automatic layouts (“fr”, “stress”) and
    custom coordinate matrices
  - Fixed variable scope issues with hull label positioning

### Technical Improvements

- Enhanced layout coordinate handling for better hull-vertex alignment
- More robust segment boundary rendering across different layout types

## moneca 0.2.3

### Bug Fixes

- Fixed layer ordering in modern plotting functions:
  - Hulls now render as background layer instead of covering nodes
  - Proper rendering order: hulls → edges → nodes → labels
  - Applies to both
    [`plot_moneca_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_ggraph.md)
    and
    [`plot_stair_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_stair_ggraph.md)
- Updated ego plot labeling:
  - [`plot_ego_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_ego_ggraph.md)
    now uses individual profession names instead of segment names
  - Better interpretability for ego network analysis

### Improvements

- Cleaned up redundant hull rendering code in
  [`plot_stair_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_stair_ggraph.md)
- More consistent behavior across all modern plotting functions

## moneca 0.2.2

### Improvements

- Enhanced modern plotting functions
  ([`plot_moneca_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_ggraph.md),
  [`plot_ego_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_ego_ggraph.md),
  [`plot_stair_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_stair_ggraph.md)):
  - Removed arrow heads from edges for cleaner network visualization
  - Made edge alpha proportional to edge weight for better visual
    hierarchy
  - Implemented rounded convex hulls when ggforce package is available
  - Replaced individual node labels with segment labels when showing
    hulls
  - Removed legends to maximize plot space
  - Added segment labels connected to hull boundaries
  - Reduced title size and spacing for more compact plots

### Visual Enhancements

- Segment visualization now uses meaningful group names instead of
  concatenated profession names
- Hull labels are positioned above segment boundaries with bold text
- Edge transparency now reflects connection strength
- Cleaner, more professional network visualizations

## moneca 0.2.1

### New Features

- Added
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md) -
  an optimized version of the core MONECA algorithm with significant
  performance improvements:
  - Uses maximal cliques instead of all cliques for better performance
    on dense networks
  - Implements vectorized operations in the segmentation algorithm
  - Adds support for sparse matrices via the Matrix package
  - Includes early stopping conditions based on edge density
  - Adds option to limit maximum clique size
  - Maintains full compatibility with existing MONECA output structure

### Improvements

- Performance optimizations reduce computation time, especially for
  larger mobility tables
- New parameters in
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md):
  - `use.sparse`: Enable sparse matrix operations for large datasets
  - `min.density`: Set minimum edge density threshold for early stopping
  - `max.clique.size`: Limit clique sizes to improve performance on very
    dense networks
  - `progress`: Control progress bar display

### Documentation

- Added comprehensive tests for
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
- Added example demonstrating performance improvements in
  `inst/examples/moneca_fast_example.R`

## moneca 0.2.0

### Major Update - Comprehensive Modernization

This release represents a major stabilization and modernization of the
MONECA package, including modern visualization, synthetic data
generation, complete testing, and enhanced documentation.

### New Features

#### Modern Visualization System

- [`plot_moneca_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_ggraph.md) -
  Modern network visualization using ggraph
- [`plot_ego_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_ego_ggraph.md) -
  Ego network analysis plots with contemporary styling  
- [`plot_stair_ggraph()`](https://gmontaletti.github.io/MONECA/reference/plot_stair_ggraph.md) -
  Multi-level segmentation visualization
- Support for various layouts: Fruchterman-Reingold, Kamada-Kawai,
  stress-based
- Customizable node aesthetics (size, color, shape by segment/mobility)
- Advanced edge styling (width, color, transparency by weight)

#### Synthetic Data Generation

- [`generate_mobility_data()`](https://gmontaletti.github.io/MONECA/reference/generate_mobility_data.md) -
  Create realistic synthetic mobility matrices
- [`generate_example_datasets()`](https://gmontaletti.github.io/MONECA/reference/generate_example_datasets.md) -
  Pre-configured datasets for testing
- Customizable parameters: immobility strength, class clustering, noise
  levels
- Support for custom class names and reproducible generation with seeds

#### Testing Framework

- Comprehensive test suite with 30+ tests across all major functions
- Tests for core algorithms, plotting functions, data generation
- igraph compatibility testing across versions
- Edge case handling and error validation

### Improvements

#### igraph Compatibility

- Sophisticated compatibility layer for igraph \>= 1.3.0
- Automatic function mapping between old and new APIs
- Custom implementation of removed functions (e.g., norm_coords)
- Runtime version detection and adaptation

#### Code Quality

- Fixed critical bugs in matrix validation and edge calculations
- Improved error messages and input validation
- Better handling of edge cases and small datasets
- Memory usage optimizations

#### Documentation

- New comprehensive vignette with modern examples
- All examples now use synthetic data (no external dependencies)
- Updated README with modern workflow
- Complete roxygen2 documentation for all functions

### Bug Fixes

- Fixed viewport error in plotting functions
- Resolved matrix validation issues in moneca.plot()
- Fixed edge calculation bugs in find.segments()
- Corrected vignette build errors with tidygraph functions
- Fixed “closure” object subsetting error

### Backward Compatibility

- All existing functions remain fully functional
- Legacy plotting functions (gg.moneca, moneca.plot) preserved
- Original API unchanged while adding new features

### Dependencies

- Now requires: ggraph (\>= 2.0.0), tidygraph (\>= 1.2.0), dplyr (\>=
  1.0.0)
- Maintains compatibility with R \>= 3.5.0
- Full compatibility with latest igraph versions
