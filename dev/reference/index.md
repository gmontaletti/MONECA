# Package index

## Core Clustering Functions

Main functions for MONECA clustering analysis

- [`moneca()`](https://gmontaletti.github.io/MONECA/dev/reference/moneca.md)
  : MONECA - Mobility Network Clustering Analysis
- [`moneca_fast()`](https://gmontaletti.github.io/MONECA/dev/reference/moneca_fast.md)
  : MONECA Fast - Memory-Optimized Mobility Network Clustering Analysis
- [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/dev/reference/moneca_fast2.md)
  : Clique-Free moneca - Fast Mobility Network Clustering Analysis
- [`weight.matrix()`](https://gmontaletti.github.io/MONECA/dev/reference/weight.matrix.md)
  : Calculate Relative Risk Weight Matrix

## Segment Metadata

Structured segment metadata extraction and labelling

- [`moneca_segments()`](https://gmontaletti.github.io/MONECA/dev/reference/moneca_segments.md)
  : Canonical Segment Metadata for MONECA Results
- [`get_segment_label()`](https://gmontaletti.github.io/MONECA/dev/reference/get_segment_label.md)
  : Get Segment Label
- [`get_segment_map()`](https://gmontaletti.github.io/MONECA/dev/reference/get_segment_map.md)
  : Get Segment Map at a Given Level
- [`get_segment_groups()`](https://gmontaletti.github.io/MONECA/dev/reference/get_segment_groups.md)
  : Get Segment Groups at a Given Level
- [`get_representative()`](https://gmontaletti.github.io/MONECA/dev/reference/get_representative.md)
  : Get Representative Node for a Segment
- [`level.matrix()`](https://gmontaletti.github.io/MONECA/dev/reference/level.matrix.md)
  : Extract and Label Hierarchical Mobility Matrix

## Segment Analysis

Functions for analyzing and extracting segment information

- [`segment.membership()`](https://gmontaletti.github.io/MONECA/dev/reference/segment.membership.md)
  : Extract Segment Membership Information
- [`segment.membership.dataframe()`](https://gmontaletti.github.io/MONECA/dev/reference/segment.membership.dataframe.md)
  : Generate Segment Membership Dataframe from MONECA Results
- [`segment.quality()`](https://gmontaletti.github.io/MONECA/dev/reference/segment.quality.md)
  : Evaluate Segment Quality Metrics
- [`segment.colors()`](https://gmontaletti.github.io/MONECA/dev/reference/segment.colors.md)
  : Generate Colors for Segments
- [`segment.edges()`](https://gmontaletti.github.io/MONECA/dev/reference/segment.edges.md)
  : Extract Segment Edge Matrix
- [`vertex.mobility()`](https://gmontaletti.github.io/MONECA/dev/reference/vertex.mobility.md)
  : Vertex mobility

## Log-Linear Models

Log-linear models for mobility table analysis

- [`fit_mobility_model()`](https://gmontaletti.github.io/MONECA/dev/reference/fit_mobility_model.md)
  : Fit Log-Linear Models to Mobility Tables
- [`compare_mobility_models()`](https://gmontaletti.github.io/MONECA/dev/reference/compare_mobility_models.md)
  : Compare Log-Linear Models for Mobility Tables

## Directed Analysis

Diagnostics for directional asymmetry within segments

- [`compute_asymmetry_scores()`](https://gmontaletti.github.io/MONECA/dev/reference/compute_asymmetry_scores.md)
  : Compute Asymmetry Scores for MONECA Segments
- [`flag_asymmetric_segments()`](https://gmontaletti.github.io/MONECA/dev/reference/flag_asymmetric_segments.md)
  : Flag Segments Exceeding an Asymmetry Threshold

## Label Mobility

Detect and merge label-equivalent code pairs (semantic-attribution
mobility)

- [`detect_label_twins()`](https://gmontaletti.github.io/MONECA/dev/reference/detect_label_twins.md)
  : Detect Candidate Label-Twin Code Pairs
- [`merge_label_twins()`](https://gmontaletti.github.io/MONECA/dev/reference/merge_label_twins.md)
  : Collapse Label-Twin Pairs into Super-Codes

## Auto-Tuning

Automatic parameter optimization

- [`auto_tune_small_cell_reduction()`](https://gmontaletti.github.io/MONECA/dev/reference/auto_tune_small_cell_reduction.md)
  : Enhanced Automatic Small Cell Reduction Parameter Tuning with
  Multi-Objective Optimization

## Modern Visualization

Plotting functions using ggraph

- [`plot_moneca_ggraph()`](https://gmontaletti.github.io/MONECA/dev/reference/plot_moneca_ggraph.md)
  : Modern Network Visualization for MONECA Results
- [`plot_moneca_hierarchical()`](https://gmontaletti.github.io/MONECA/dev/reference/plot_moneca_hierarchical.md)
  : Hierarchical Circular Layout for MONECA Segments
- [`plot_ego_ggraph()`](https://gmontaletti.github.io/MONECA/dev/reference/plot_ego_ggraph.md)
  : Ego Network Visualization with ggraph
- [`plot_stair_ggraph()`](https://gmontaletti.github.io/MONECA/dev/reference/plot_stair_ggraph.md)
  : Multi-Level Segmentation Visualization (Stair Plot)
- [`plot_moneca_dendrogram()`](https://gmontaletti.github.io/MONECA/dev/reference/plot_moneca_dendrogram.md)
  : Plot MONECA Results as a Dendrogram
- [`plot_segment_quality()`](https://gmontaletti.github.io/MONECA/dev/reference/plot_segment_quality.md)
  : Visualize Segment Quality Metrics

## Legacy Visualization

Original plotting functions (backward compatibility)

- [`moneca.plot()`](https://gmontaletti.github.io/MONECA/dev/reference/moneca.plot.md)
  : Legacy Network Plot for MONECA Results
- [`gg.moneca()`](https://gmontaletti.github.io/MONECA/dev/reference/gg.moneca.md)
  : Legacy ggplot2 Visualization for moneca Objects
- [`ego.plot()`](https://gmontaletti.github.io/MONECA/dev/reference/ego.plot.md)
  : Legacy Ego Network Visualization
- [`stair.plot()`](https://gmontaletti.github.io/MONECA/dev/reference/stair.plot.md)
  : Legacy Multi-Level Stair Plot
- [`layout.matrix()`](https://gmontaletti.github.io/MONECA/dev/reference/layout.matrix.md)
  : Layout matrix

## Data Generation

Functions for generating synthetic mobility data

- [`generate_mobility_data()`](https://gmontaletti.github.io/MONECA/dev/reference/generate_mobility_data.md)
  : Generate Realistic Synthetic Mobility Data

## Density Reduction

Functions for matrix density reduction analysis

- [`reduce_density()`](https://gmontaletti.github.io/MONECA/dev/reference/reduce_density.md)
  : Reduce Density of Large Mobility Matrices
- [`plot_scree()`](https://gmontaletti.github.io/MONECA/dev/reference/plot_scree.md)
  : Scree Plot for Component Selection
- [`print(`*`<density_reduced>`*`)`](https://gmontaletti.github.io/MONECA/dev/reference/print.density_reduced.md)
  : Print Method for density_reduced Objects

## Package Information

Package documentation and S3 methods

- [`moneca-package`](https://gmontaletti.github.io/MONECA/dev/reference/MONECA-package.md)
  : moneca: Mobility Network Clustering Analysis
- [`print(`*`<moneca>`*`)`](https://gmontaletti.github.io/MONECA/dev/reference/print.moneca.md)
  : Print Method for moneca Objects (Enhanced)
- [`print(`*`<moneca_segments>`*`)`](https://gmontaletti.github.io/MONECA/dev/reference/print.moneca_segments.md)
  : Print Method for moneca_segments Objects
- [`print(`*`<moneca_loglinear>`*`)`](https://gmontaletti.github.io/MONECA/dev/reference/print.moneca_loglinear.md)
  : Print Method for moneca_loglinear Objects
- [`print(`*`<moneca_model_comparison>`*`)`](https://gmontaletti.github.io/MONECA/dev/reference/print.moneca_model_comparison.md)
  : Print Method for moneca_model_comparison Objects
- [`print(`*`<first_level_summary>`*`)`](https://gmontaletti.github.io/MONECA/dev/reference/print.first_level_summary.md)
  : Print first level summary
- [`print(`*`<moneca_tuning>`*`)`](https://gmontaletti.github.io/MONECA/dev/reference/print.moneca_tuning.md)
  : Print Method for MONECA Tuning Results
