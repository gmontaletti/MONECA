# Expand a Latent-Class Mobility Matrix into Observed Codes

Internal helper that injects label-mobility noise into a finished
latent-class mobility matrix (with margins) by expanding each latent
class into a primary code and one or more twin codes, then re-drawing
the observed origin and destination codes for every transition.

## Usage

``` r
.apply_emission_noise(final_matrix, class_names, n_classes, emission_noise)
```

## Arguments

- final_matrix:

  Square mobility matrix with margins on the latent classes (as produced
  by \[generate_mobility_data()\] without \`emission_noise\`).

- class_names:

  Character vector of latent class names (length \`n_classes\`).

- n_classes:

  Integer number of latent classes.

- emission_noise:

  List as documented in \[generate_mobility_data()\].

## Value

The expanded mobility matrix on observed codes (with margins), carrying
\`true_class_map\` and \`emission_specification\` attributes.
