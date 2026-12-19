# Clique-Free moneca - Fast Mobility Network Clustering Analysis

Performs the hierarchical segmentation of
[`moneca`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
without enumerating the cliques of the mobility network. With default
arguments the result has the same `segment.list` and `mat.list` as
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md),
at a fraction of the run time and memory of
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
and
[`moneca_fast`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md).
The implementation is pure R and does not call igraph.

## Usage

``` r
moneca_fast2(
  mx,
  segment.levels = 3,
  cut.off = 1,
  mode = "symmetric",
  delete.upper.tri = TRUE,
  small.cell.reduction = 0,
  auto_tune = FALSE,
  tune_method = "stability",
  tune_verbose = FALSE,
  use_maximal_cliques = FALSE,
  has_margins = TRUE,
  reduce_density = FALSE,
  density_params = list(),
  symmetric_method = "sum"
)
```

## Arguments

- mx:

  A mobility table: a square numeric matrix or a square sparse matrix
  (`sparseMatrix` of the Matrix package, for example a `dgCMatrix`). By
  default the last row/column must hold the row and column totals, as in
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md);
  see `has_margins`. Row names should identify the categories. Data
  frames are converted with
  [`as.matrix()`](https://rdrr.io/r/base/matrix.html). Sparse input
  selects the sparse path described in Details.

- segment.levels:

  Integer specifying the number of hierarchical segmentation levels to
  compute. Default is 3. Fewer levels are returned when no further
  segmentation is possible.

- cut.off:

  Numeric threshold for the minimum relative risk to be considered a
  significant tie. Default is 1.

- mode:

  Character string specifying edge mode. Accepted for compatibility with
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md),
  where it has no effect: the symmetric mode is always used.

- delete.upper.tri:

  Logical. Accepted for compatibility with
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md),
  where it has no effect: only the lower triangle of the weight matrix
  is always used.

- small.cell.reduction:

  Numeric value to handle small cell counts. Cells with counts below
  this threshold are set to 0 before the relative risks are computed.
  Default is 0 (no reduction).

- auto_tune:

  Logical indicating whether to tune `small.cell.reduction`
  automatically at each level. When `TRUE` the weight matrix is computed
  by
  [`weight.matrix`](https://gmontaletti.github.io/MONECA/reference/weight.matrix.md),
  as in
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md);
  this path is not optimized. Auto-tuning draws random numbers, so the
  result depends on the state of the random number generator: parity
  with `moneca(auto_tune = TRUE)` holds only when both calls start from
  the same seed. Parity does not hold with `tune_method = "performance"`
  even from the same seed: that method selects the candidate from run
  times measured on the current machine, so the selection can differ
  between two calls of the same function. Default is `FALSE`.

- tune_method:

  Character string specifying the auto-tuning method when
  `auto_tune = TRUE`: `"stability"` (default), `"quality"` or
  `"performance"`. See
  [`auto_tune_small_cell_reduction`](https://gmontaletti.github.io/MONECA/reference/auto_tune_small_cell_reduction.md).

- tune_verbose:

  Logical indicating whether to print messages during auto-tuning.
  Default is `FALSE`.

- use_maximal_cliques:

  Accepted for compatibility with
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  and
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md);
  it has no effect. No cliques are enumerated, and the result is the one
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  returns with either setting.

- has_margins:

  Controls whether `mx` includes the totals row/column.

  - `TRUE` (default): the last row/column hold the totals, as
    [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
    assumes.

  - `FALSE`: `mx` is a core matrix; totals are appended.

  - `"auto"`: totals are appended unless the last row/column already
    match the row/column sums of the core matrix.

- reduce_density:

  Controls density reduction preprocessing with
  [`reduce_density`](https://gmontaletti.github.io/MONECA/reference/reduce_density.md).

  - `FALSE` (default): no density reduction.

  - `TRUE`: always apply density reduction.

  - `"auto"`: apply it when the matrix has 30 or more categories and
    more than 70% of the core cells are non-zero, as
    [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
    does by default.

- density_params:

  Named list of additional arguments passed to
  [`reduce_density`](https://gmontaletti.github.io/MONECA/reference/reduce_density.md),
  for example `list(method = "nmf", normalization = "ppmi", k = 20)`.
  `verbose` defaults to `FALSE`.

- symmetric_method:

  Character string controlling how the relative risk matrix is
  symmetrized.

  - `"sum"` (default): `w + t(w)`, as in
    [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md).

  - `"min"`: min-reciprocity, `pmin(w, t(w)) * 2`, as in
    `moneca_fast(symmetric_method = "min")`.

## Value

An object of class `"moneca"` containing:

- segment.list:

  A list of segment memberships for each hierarchical level. Each
  element is a list of vectors containing the original row indices.

- mat.list:

  A list of aggregated mobility matrices for each level. The first
  element is `mx` (with totals). With sparse input the elements are
  `dgCMatrix` objects.

- small.cell.reduction:

  The small cell reduction parameter used.

- margins_added:

  Logical indicating whether totals were appended.

- density_reduction:

  `NULL` if no density reduction was applied, otherwise a list with the
  metadata of the reduction.

- symmetric_method:

  The symmetrization method used.

Unlike
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md),
the object does not carry a `segment_metadata` element: downstream
functions compute it on demand with
[`moneca_segments`](https://gmontaletti.github.io/MONECA/reference/moneca_segments.md),
as they do for
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
objects.

## Details

**Algorithm.** At each level
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
builds an undirected graph from the relative risk matrix, enumerates its
cliques and merges two groups of categories when their union is
contained in a clique. A set of nodes is contained in a clique exactly
when it is a complete subgraph, and the groups built by the merge loop
are always complete subgraphs. The test therefore reduces to checking
that every pair made of one node from each group is adjacent.
`moneca_fast2()` applies this check directly on a logical adjacency
matrix, so the cost of clique enumeration, which grows exponentially on
dense graphs, disappears. Edges are processed in the same order and with
the same tie-breaking rules as in
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md).
The relative risks are computed with the same operations as
[`weight.matrix`](https://gmontaletti.github.io/MONECA/reference/weight.matrix.md),
without its forced garbage collection.

**Parity with
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md).**
With `has_margins = TRUE`, `reduce_density = FALSE` and
`symmetric_method = "sum"` (the defaults) the function returns the same
`segment.list` and `mat.list` as
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
called with the same `mx`, `segment.levels`, `cut.off` and
`small.cell.reduction`, whatever the value of `use_maximal_cliques`. The
number of levels and the stopping rule follow
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md):
when a single segment remains, `mat.list` has the same length as in
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md),
which is one element more than
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
returns when the single segment appears at the first level.

**Options that break parity.** `symmetric_method = "min"` and
`reduce_density = TRUE` or `"auto"` change the topology on purpose and
reproduce the corresponding options of
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md).
When density reduction is active the reduced matrix determines which
categories group together, while `mat.list` always aggregates the
original counts. `has_margins = FALSE` or `"auto"` changes the input
that is analysed, not the algorithm: the result equals
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
run on the matrix with totals appended.

**Sparse input.** When `mx` is a `sparseMatrix` the computation never
builds a dense matrix of the size of `mx`: the relative risks are
computed on the non-zero cells only, the weight matrix and the merge
loop are computed in compiled code (C++, via Rcpp) on the column
structure of the sparse matrices (the weights in one pass, the merge
loop testing adjacency directly on the structure of the weight matrix),
and the levels are aggregated with sparse products. Memory therefore
grows with the number of non-zero cells, not with the square of the
number of categories. The segments are the same as those returned for
`as.matrix(mx)`, and `mat.list` holds the same values as `dgCMatrix`
objects. The options that rely on dense computations are not available
with sparse input and raise an error: `cut.off < 0`, `auto_tune = TRUE`
and `reduce_density = TRUE` or `"auto"`. Convert `mx` with
[`as.matrix()`](https://rdrr.io/r/base/matrix.html) to use them.

**Unsupported options.** The
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
arguments `max.clique.size`, `use.sparse`, `min.density`, `isolates` and
`progress` are not available. Use
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
when these are needed.

## See also

[`moneca`](https://gmontaletti.github.io/MONECA/reference/moneca.md) for
the reference implementation,
[`moneca_fast`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
for the clique-based implementation,
[`weight.matrix`](https://gmontaletti.github.io/MONECA/reference/weight.matrix.md)
for the relative risks,
[`reduce_density`](https://gmontaletti.github.io/MONECA/reference/reduce_density.md)
for density reduction,
[`segment.membership`](https://gmontaletti.github.io/MONECA/reference/segment.membership.md)
and
[`plot_moneca_ggraph`](https://gmontaletti.github.io/MONECA/reference/plot_moneca_ggraph.md)
for working with the result.

## Examples

``` r
# Generate synthetic mobility data
mobility_data <- generate_mobility_data(n_classes = 8, seed = 42)

# Clique-free segmentation
seg <- moneca_fast2(mobility_data, segment.levels = 3)
print(seg)
#> 
#> ================================================================================
#>                         moneca MOBILITY ANALYSIS RESULTS                        
#> ================================================================================
#> 
#> OVERALL MOBILITY PATTERNS
#> -------------------------------------------------------------------------------
#> Overall Population Mobility Rate:                    41.3%
#> Average Mobility Concentration (all levels):         88.8%
#> 
#> HIERARCHICAL SEGMENTATION ANALYSIS
#> -------------------------------------------------------------------------------
#> 
#> Internal Mobility Within Segments (%):
#> Level 1 Level 2 Level 3 Level 4 
#>    58.7    82.9    90.2   100.0 
#> 
#> Mobility Concentration in Significant Pathways by Level (%):
#> Level 1 Level 2 Level 3 Level 4 
#>    82.0    82.9    90.2   100.0 
#> 
#> Network Structure by Level:
#>                                    Level 1      Level 2      Level 3      Level 4 
#> -------------------------------------------------------------------------------
#> Active Segments/Classes:                 8            3            2            1 
#> Significant Edges:                      13            0            0            0 
#> Network Density:                     0.232        0.000        0.000          NaN 
#> Isolated Segments:                       0            3            2            1 
#> 
#> DETAILED WEIGHTED DEGREE DISTRIBUTIONS (STRENGTH)
#> -------------------------------------------------------------------------------
#> 
#> Total Weighted Connections (Strength In + Out):
#>          Min   Q1 Median Mean   Q3  Max
#> Level 1 1.23 2.43   5.68  5.1 6.59 10.5
#> Level 2 0.00 0.00   0.00  0.0 0.00  0.0
#> Level 3 0.00 0.00   0.00  0.0 0.00  0.0
#> Level 4 0.00 0.00   0.00  0.0 0.00  0.0
#> 
#> Outward Mobility Strength (Weighted Out-Degree):
#>         Min   Q1 Median Mean   Q3  Max
#> Level 1   0 2.39   2.67 2.55 3.16 4.02
#> Level 2   0 0.00   0.00 0.00 0.00 0.00
#> Level 3   0 0.00   0.00 0.00 0.00 0.00
#> Level 4   0 0.00   0.00 0.00 0.00 0.00
#> 
#> Inward Mobility Strength (Weighted In-Degree):
#>         Min   Q1 Median Mean   Q3  Max
#> Level 1   0 0.92    2.7 2.55 3.11 7.51
#> Level 2   0 0.00    0.0 0.00 0.00 0.00
#> Level 3   0 0.00    0.0 0.00 0.00 0.00
#> Level 4   0 0.00    0.0 0.00 0.00 0.00
#> 
#> Edge Weight Distribution (Relative Risk Values):
#>          Min  Q1 Median Mean   Q3  Max
#> Level 1 1.21 1.3    1.4 1.57 1.78 2.56
#> Level 2   NA  NA     NA  NaN   NA   NA
#> Level 3   NA  NA     NA  NaN   NA   NA
#> Level 4   NA  NA     NA  NaN   NA   NA
#> 
#> ================================================================================

# Same segments as the reference implementation
seg_ref <- moneca(mobility_data, segment.levels = 3)
#> 
  |                                                                            
  |                                                                      |   0%
  |                                                                            
  |======                                                                |   8%
  |                                                                            
  |============                                                          |  17%
  |                                                                            
  |==================                                                    |  25%
#> 31% ready!
#> 
  |                                                                            
  |=======================                                               |  33%
  |                                                                            
  |=============================                                         |  42%
  |                                                                            
  |===================================                                   |  50%
#> 54% ready!
#> 
  |                                                                            
  |=========================================                             |  58%
  |                                                                            
  |===============================================                       |  67%
  |                                                                            
  |====================================================                  |  75%
#> 77% ready!
#> 
  |                                                                            
  |==========================================================            |  83%
  |                                                                            
  |================================================================      |  92%
  |                                                                            
  |======================================================================| 100%
#> 100% ready!
#> 
#> 
  |                                                                            
  |                                                                      |   0%
#> 100% ready!
#> 
identical(seg$segment.list, seg_ref$segment.list)
#> [1] TRUE

# Core matrix without totals, min-reciprocity symmetrization
core <- mobility_data[1:8, 1:8]
seg_min <- moneca_fast2(core, has_margins = FALSE, symmetric_method = "min")
segment.membership(seg_min)
#>      name membership
#> 1 Class 1        4.1
#> 2 Class 2        4.1
#> 3 Class 3        4.1
#> 4 Class 4        4.1
#> 5 Class 5        4.1
#> 6 Class 6        4.1
#> 7 Class 7        4.1
#> 8 Class 8        4.1

# Sparse input: same segments, memory proportional to the non-zero cells
if (requireNamespace("Matrix", quietly = TRUE)) {
  mx_sparse <- Matrix::Matrix(mobility_data, sparse = TRUE)
  seg_sparse <- moneca_fast2(mx_sparse, segment.levels = 3)
  identical(seg_sparse$segment.list, seg$segment.list)
}
#> [1] TRUE
```
