# Generate Realistic Synthetic Mobility Data

Creates synthetic social mobility tables with configurable patterns that
mimic real-world mobility structures. This function is essential for
testing moneca algorithms, creating examples, and understanding how
different mobility patterns affect segmentation results.

## Usage

``` r
generate_mobility_data(
  n_classes = 10,
  n_total = 10000,
  immobility_strength = 0.6,
  class_clustering = 0.3,
  noise_level = 0.1,
  class_names = NULL,
  seed = NULL,
  emission_noise = NULL
)
```

## Arguments

- n_classes:

  Integer specifying the number of social classes or occupational
  categories. Must be at least 2. Default is 10.

- n_total:

  Integer specifying the total sample size (number of individuals). Must
  be at least as large as n_classes. Default is 10000.

- immobility_strength:

  Numeric value (0-1) controlling the strength of diagonal immobility
  (tendency to remain in origin class). Higher values create more rigid
  class structures. Default is 0.6.

- class_clustering:

  Numeric value (0-1) controlling the tendency for mobility between
  adjacent classes in the social hierarchy. Higher values create more
  gradual, short-distance mobility. Default is 0.3.

- noise_level:

  Numeric value (0-1) controlling the amount of random mobility between
  non-adjacent classes. Higher values create more chaotic mobility
  patterns. Default is 0.1.

- class_names:

  Character vector of names for the social classes. If NULL, classes are
  named "Class 1", "Class 2", etc. Length must equal n_classes.

- seed:

  Integer for random seed to ensure reproducible results. Default is
  NULL (no seed set).

- emission_noise:

  Optional list controlling injection of label-mobility noise. When
  \`NULL\` (default) the function is byte-identical to the no-noise
  version. When supplied, must be a list with optional elements: \*
  \`n_labels_per_class\`: integer scalar or integer vector of length
  \`n_classes\` giving the number of additional twin codes per latent
  class (default 1). \* \`emission_strength\`: numeric scalar in \`\[0,
  1)\` giving the probability that an individual is observed under a
  twin code rather than the primary code of its latent class (default
  0.3). \* \`twin_naming\`: character, one of \`"suffix"\` (default;
  produces e.g. \`"Class 1.a"\`, \`"Class 1.b"\`) or \`"numeric"\` (e.g.
  \`"Class 1_1"\`). See Details for the conceptual model.

## Value

A square matrix in moneca format with:

- Core matrix:

  Upper-left (n_classes x n_classes) contains mobility flows

- Row margins:

  Last column contains origin class totals

- Column margins:

  Last row contains destination class totals

- Grand total:

  Bottom-right cell contains total sample size

The matrix includes row and column names for easy interpretation. When
\`emission_noise\` is supplied, the matrix is expanded to the full set
of observed codes and carries two attributes: \* \`true_class_map\`: a
\`data.frame\` with columns \`observed_code\` (matching row/colnames),
\`true_class\` (the latent class name), and \`is_primary\` (\`TRUE\` for
the primary code of each latent class). \* \`emission_specification\`:
the (defaulted) \`emission_noise\` list, for auditability.

## Details

This function generates mobility data using a hierarchical model that
reflects common patterns in social mobility research:

1.  **Diagonal Dominance**: Most people remain in their origin class

2.  **Distance Effects**: Mobility is more likely between adjacent
    classes

3.  **Marginal Heterogeneity**: Class sizes vary realistically

4.  **Random Component**: Some unpredictable mobility occurs

The generated data can be used to test how different mobility regimes
affect moneca segmentation and to create realistic examples for
demonstrations.

Parameter combinations:

- High immobility + low clustering = rigid class boundaries

- Low immobility + high clustering = fluid but structured mobility

- High noise = chaotic mobility patterns

- Balanced parameters = realistic social mobility

\*\*Label-mobility model.\*\* When \`emission_noise\` is supplied, the
matrix is first computed on \`n_classes\` latent (true) classes exactly
as in the no-noise case, and only the final step is augmented: each
latent class \\k\\ is expanded into \`1 + n_labels_per_class\[k\]\`
observed codes (one primary and one or more "twins"). For every
individual whose latent origin is \\k\\, the observed origin code is
drawn independently as \\P(\text{primary}\_k) = 1 -
\text{emission\\strength}\\ and \\P(\text{twin}\_{k,t}) =
\text{emission\\strength} / \text{n\\twins}\_k\\; the observed
destination code is drawn analogously from the destination latent class.
The resulting matrix on observed codes therefore contains both genuine
inter-class transitions (smeared across each latent class's emission
cluster) and spurious within-latent-class transitions, the latter being
the "label-mobility" signal that downstream detectors such as
\[detect_label_twins()\] aim to recover.

## See also

[`moneca`](https://gmontaletti.github.io/MONECA/dev/reference/moneca.md)
for analyzing the generated data,
[`generate_example_datasets`](https://gmontaletti.github.io/MONECA/dev/reference/generate_example_datasets.md)
for predefined examples,
[`plot_moneca_ggraph`](https://gmontaletti.github.io/MONECA/dev/reference/plot_moneca_ggraph.md)
for visualizing results,
[`detect_label_twins`](https://gmontaletti.github.io/MONECA/dev/reference/detect_label_twins.md)
for recovering planted label-twin pairs

## Examples

``` r
# Basic synthetic data with default parameters
basic_data <- generate_mobility_data()
print(basic_data[1:6, 1:6])  # Show first 5 classes plus totals
#>         Class 1 Class 2 Class 3 Class 4 Class 5 Class 6
#> Class 1     416     107      81      12       6       7
#> Class 2      60     224      51      29       4       1
#> Class 3      89     182     651     170      90       9
#> Class 4      11     138     288    1024     278     146
#> Class 5       4       1      17      38     155      52
#> Class 6       3       8       1      21      53     226

# Small example for quick testing
test_data <- generate_mobility_data(
  n_classes = 5,
  n_total = 1000,
  immobility_strength = 0.7,
  class_clustering = 0.2,
  seed = 42
)

# Professional class structure with custom names
professional_data <- generate_mobility_data(
  n_classes = 6,
  n_total = 5000,
  class_names = c("Upper", "Upper-Middle", "Middle",
                  "Lower-Middle", "Working", "Lower"),
  immobility_strength = 0.5,
  class_clustering = 0.4,
  seed = 123
)

# Highly fluid mobility regime
fluid_data <- generate_mobility_data(
  n_classes = 8,
  immobility_strength = 0.3,
  class_clustering = 0.1,
  noise_level = 0.3
)

# With label-mobility noise: each true class spawns 2 twin codes
noisy_data <- generate_mobility_data(
  n_classes = 4,
  n_total = 2000,
  seed = 42,
  emission_noise = list(
    n_labels_per_class = 2,
    emission_strength = 0.25,
    twin_naming = "suffix"
  )
)
true_map <- attr(noisy_data, "true_class_map")
head(true_map)
#>   observed_code true_class is_primary
#> 1       Class 1    Class 1       TRUE
#> 2     Class 1.a    Class 1      FALSE
#> 3     Class 1.b    Class 1      FALSE
#> 4       Class 2    Class 2       TRUE
#> 5     Class 2.a    Class 2      FALSE
#> 6     Class 2.b    Class 2      FALSE

# Use in moneca analysis
seg <- moneca(test_data, segment.levels = 3)
#> 
  |                                                                            
  |                                                                      |   0%
#> 33% ready!
#> 
  |                                                                            
  |===================================                                   |  50%
#> 67% ready!
#> 
  |                                                                            
  |======================================================================| 100%
#> 100% ready!
#> 
if (FALSE) { # \dontrun{
plot_moneca_ggraph(seg, title = "Synthetic Mobility Analysis")
} # }
```
