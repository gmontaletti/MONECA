# moneca: Mobility Network Clustering Analysis

[![R-CMD-check](https://github.com/gmontaletti/MONECA/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/gmontaletti/MONECA/actions/workflows/R-CMD-check.yaml)

**Author: Giampaolo Montaletti**  
ORCID: <https://orcid.org/0009-0002-5327-1122>  
Email: <giampaolo.montaletti@gmail.com>  
GitHub: <https://github.com/gmontaletti>

moneca (Mobility Network Clustering Analysis) is a comprehensive R
package for analyzing social mobility patterns through graph-theoretic
approaches. This package represents a complete rewrite and modernization
of the original MONECA package, featuring entirely new visualization
systems, synthetic data generation capabilities, comprehensive testing,
and modern R programming practices.

## Package History

**moneca** (lowercase, 2024-present) is the current package developed
and maintained by **Giampaolo Montaletti**. While it implements the core
clustering algorithm originally proposed by Touboel & Larsen, this
package features:

- **Entirely new codebase** for visualization using ggraph and tidygraph
- **Original synthetic data generation system** for reproducible
  research
- **Comprehensive test suite** written from scratch  
- **Modern documentation and vignettes** authored by Giampaolo
  Montaletti
- **Complete package infrastructure** redesign and modernization
- **New analysis functions** including enhanced membership analysis and
  quality metrics

**Original MONECA** (uppercase, 2017) by Jonas Touboel and Anton Grau
Larsen provided: - The core clustering algorithm and mathematical
methodology - Basic implementation of the segmentation approach -
Original research and theoretical foundation (Touboel & Larsen, 2017)

## Author and Maintainer

**Giampaolo Montaletti** - Package author, developer, and maintainer -
Complete package modernization and rewrite (2024) - Development of
modern visualization system - Creation of synthetic data generation
framework - Implementation of comprehensive testing suite - Authorship
of current documentation and vignettes

## Features

- **Network-based clustering** of mobility tables using graph theory
- **Hierarchical segmentation** at multiple analytical levels
- **Clique-free implementation** with moneca_fast2() for large and dense
  tables, with sparse `Matrix` input
- **Auto-tuning** capabilities for automatic parameter optimization
- **Modern visualization** with ggplot2 and ggraph
- **Synthetic data generation** for testing and demonstrations
- **Comprehensive testing suite** and documentation
- **igraph compatibility layer** supporting versions 1.3.0+

For scalable clustering backends (hierarchical DC-SBM, with bipartite /
flow / NMF / DuckDB directions planned), see the sister package
[`monecascale`](https://github.com/gmontaletti/monecascale).

## Installation

``` r

# Install development version from GitHub
install.packages("devtools")
library(devtools)
install_github("gmontaletti/moneca")

# Install dependencies
install.packages(c("ggplot2", "ggraph", "igraph", "dplyr", "tidygraph", 
                   "RColorBrewer", "scales", "toOrdinal"))
```

## Quick Start

``` r

library(moneca)

# Generate synthetic mobility data
mobility_data <- generate_mobility_data(
  n_classes = 6,
  n_total = 5000,
  immobility_strength = 0.7,
  class_clustering = 0.3,
  seed = 123
)

# Run MONECA analysis
seg <- moneca(mobility_data, segment.levels = 3)
print(seg)

# Modern network visualization
plot_moneca_ggraph(seg,
                  node_color = "segment",
                  title = "Social Mobility Network")

# Ego network analysis
plot_ego_ggraph(seg, mobility_data, ego_id = 3)

# Analyze segment membership
membership <- segment.membership(seg)
print(membership)
```

## Core Functions

The moneca API includes 37 exported functions organized into functional
groups:

### Core Analysis Functions

- **moneca()** - Main clustering algorithm with hierarchical
  segmentation (reference implementation)
- **moneca_fast()** - Optimized clique-based implementation with
  additional options; same results as
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  with default parameters and `reduce_density = FALSE`
- **moneca_fast2()** - Clique-free implementation of the
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  segmentation, for dense and large tables; accepts dense matrices and
  sparse `Matrix` input
- **weight.matrix()** - Convert mobility tables to relative risk
  matrices

### Data Generation

- **generate_mobility_data()** - Create synthetic mobility matrices for
  testing

### Modern Visualization (ggraph-based)

- **plot_moneca_ggraph()** - Network visualization with segment
  highlighting
- **plot_ego_ggraph()** - Ego network analysis and visualization
- **plot_stair_ggraph()** - Multi-level hierarchical segmentation plots
- **plot_moneca_dendrogram()** - Dendrogram visualization of
  hierarchical structure
- **plot_segment_quality()** - Quality assessment visualization

### Analysis Tools

- **segment.membership()** - Extract segment membership at each level
- **segment.membership.dataframe()** - Membership as data frame
- **segment.quality()** - Assess segmentation quality metrics
- **segment.edges()** - Extract edge weights between segments
- **segment.colors()** - Get color assignments for segments
- **vertex.mobility()** - Calculate vertex-level mobility metrics

### Auto-Tuning

- **auto_tune_small_cell_reduction()** - Automatic parameter
  optimization

### Legacy Visualization (backward compatibility)

- **moneca.plot()** - Base R network plotting
- **gg.moneca()** - Original ggplot2 visualization
- **ego.plot()** - Legacy ego network plot
- **stair.plot()** - Legacy stair plot
- **layout.matrix()** - Custom layout algorithm for network positioning

## Advanced Usage

### Fast Implementations

[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
is an optimized version of the clique-based algorithm, with additional
options (`max.clique.size`, `use_maximal_cliques`, `min.density`,
`isolates`, `reduce_density`):

``` r

# Clique-based implementation (same results as moneca() with
# default parameters and reduce_density = FALSE)
seg_fast <- moneca_fast(mobility_data, segment.levels = 3)

# Works with all visualization and analysis functions
plot_moneca_ggraph(seg_fast, node_color = "segment")
```

[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
reproduces the
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
segmentation without enumerating the cliques of the network. Its
defaults follow
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
(`has_margins = TRUE`, `reduce_density = FALSE`), while
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
uses `"auto"` for both. Use `has_margins = "auto"` for a table without a
totals row and column. Since version 1.9.0 it also accepts a sparse
`Matrix` (`dgCMatrix`) and keeps memory proportional to the number of
non-zero cells; on sparse input `cut.off < 0`, `auto_tune` and
`reduce_density` are not available. The options `max.clique.size`,
`use.sparse`, `min.density`, `isolates` and `progress` of
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
are not supported.

``` r

# Clique-free implementation (same segmentation as moneca())
seg_fast2 <- moneca_fast2(mobility_data, segment.levels = 3, has_margins = "auto")
```

#### Scalability on real mobility tables

[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
and
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
enumerate the cliques of the network of relative risks above `cut.off`
at each level. On real mobility tables this network is dense and the
number of cliques grows explosively, so both functions are practical
only on small tables. Measured on the tables shipped in `inst/extdata`
(default parameters, `segment.levels = 3`, `cut.off = 1`, memory capped
at 32 GB; memory is the peak footprint of the process): the
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
and
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
columns with moneca 1.9.0, the
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
column with moneca 1.9.2.

| Table | [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md) | [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md) | [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md) |
|----|----|----|----|
| 127 occupations (`profession_matrix_lombardia.rds`) | exceeds 32 GB after about 33 s | exceeds 32 GB after about 33 s | completes, about 0.26 GB |
| 286 ATECO groups (`sector_matrix_lombardia.rds`) | exceeds 32 GB after about 50 s | exceeds 32 GB after about 50 s | about 13 ms dense, 4 ms sparse, about 0.26 GB |
| ATECO division x occupation, 50 largest nodes | exceeds 32 GB after about 170 s | completes (0.35 s, sparse) | completes |
| ATECO division x occupation, 100 largest nodes | not run | exceeds 32 GB after about 30 s (sparse) | not measured (250 nodes: about 11 ms dense, 3.5 ms sparse) |
| ATECO division x occupation, 7,967 nodes (`sector_profession_matrix_lombardia.rds`) | not run | exceeds 32 GB after about 2.6 min (sparse) | 0.22 s and 0.32 GB sparse (0.12 s with `symmetric_method = "min"`); 2.6 s and 2.1 GB dense |

[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
produces the same `segment.list` as
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
in the package tests on synthetic matrices, and the same as
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
where the latter completes on the real tables. For real, dense tables
beyond a few dozen categories use
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md).
With moneca 1.9.2 the sparse path is faster than the dense one on every
measured table from 250 nodes up (submatrices of the largest nodes of
the 7,967-node table, and the 286 ATECO groups); on the 50-node
submatrix both take about 1 ms. On the full 7,967-node table the working
memory of the sparse path (peak minus the footprint after loading the
data) is about 0.05 GB, against 1.4 GB for the dense path.

``` r

# Sparse input (dgCMatrix) for a large classification table
mx <- readRDS(system.file("extdata", "sector_profession_matrix_lombardia.rds",
                          package = "moneca"))
seg_big <- moneca_fast2(mx, segment.levels = 3)  # last row/column are totals
```

### Auto-Tuning

Automatically optimize the small.cell.reduction parameter:

``` r

# Use auto-tuning for parameter optimization
seg_tuned <- moneca(mobility_data, segment.levels = 3, auto_tune = TRUE)

# Advanced: use auto_tune_small_cell_reduction() for more control
tuning_result <- auto_tune_small_cell_reduction(mobility_data, segment.levels = 3)
seg <- moneca(mobility_data,
              segment.levels = 3,
              small.cell.reduction = tuning_result$best_parameter)
```

### Enhanced Segment Naming

Improve visualization interpretability with custom labels:

``` r

# Create custom meaningful labels
custom_labels <- data.frame(
  name = c("Class 1", "Class 2", "Class 3"),
  segment_label = c("Executive", "Professional", "Technical"),
  stringsAsFactors = FALSE
)

# Use in plotting functions
plot_moneca_ggraph(seg,
                  segment_naming = custom_labels,
                  title = "Occupational Mobility Network")
```

## Documentation

- **Vignette**: See
  [`vignette("moneca-introduction")`](https://gmontaletti.github.io/MONECA/articles/moneca-introduction.md)
  for comprehensive examples
- **Function help**: Use `?function_name` for detailed documentation
- **Package overview**:
  [`?moneca`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  for general information

## Development and Testing

The package includes a comprehensive test suite and modern development
practices:

``` r

# Run tests
devtools::test()

# Check package
devtools::check()

# Build vignettes
devtools::build_vignettes()
```

## Methodology

MONECA implements a sophisticated algorithm for detecting mobility
patterns:

1.  **Mobility Matrix Processing**: Converts raw mobility data to
    relative risk matrices
2.  **Network Construction**: Creates weighted networks where edges
    represent mobility flows
3.  **Clique Detection**: Identifies groups with high internal
    connectivity using igraph
4.  **Hierarchical Clustering**: Iteratively aggregates positions into
    nested segments
5.  **Quality Assessment**: Provides metrics for evaluating segmentation
    quality

## Citation

If you use moneca in your research, please cite:

    # Current package:
    Montaletti, G. (2026). moneca: Mobility Network Clustering Analysis.
    R package version 1.9.2. https://github.com/gmontaletti/moneca

    # Original algorithm and methodology:
    Touboel, J., & Larsen, A. G. (2017). Mapping the Social Class Structure:
    From Occupational Mobility to Social Class Categories Using Network Analysis.
    Sociology, 51(6), 1257-1276.

## License

GPL-3

## Credits

**Current Package (moneca):** - **Giampaolo Montaletti** - Package
author, developer, and maintainer - Complete package rewrite and
modernization - All current documentation and vignettes  
- Modern visualization system (ggraph/tidygraph) - Synthetic data
generation framework - Comprehensive testing suite

**Original Algorithm (MONECA):** - **Jonas Touboel** - Original
clustering algorithm and mathematical methodology - **Anton Grau
Larsen** - Original MONECA package implementation

## Contributing

We welcome contributions! Please see our contributing guidelines and:

1.  Fork the repository
2.  Create a feature branch
3.  Make your changes with tests
4.  Submit a pull request

## Issues

Report bugs and feature requests at:
<https://github.com/gmontaletti/moneca/issues>
