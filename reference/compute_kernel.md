# Create a 2D dispersal kernel as a matrix

Builds a square kernel matrix, centred on its middle cell, to be used by
\[compute_dispersal()\] or \[deposition()\]. By default the kernel is a
Gaussian of standard deviation \`radius\`, truncated at \`size_std \*
radius\` on each side, as in the previous versions of the package. Other
isotropic kernel families are available with \`family\` (see Details).

## Usage

``` r
compute_kernel(
  radius,
  GSD,
  size_std = 1.5,
  family = "gaussian",
  options = list(),
  discretisation = c("point", "cell"),
  subcells = 9
)
```

## Arguments

- radius:

  Numeric. Scale of the kernel in metres: the window extends \`size_std
  \* radius\` on each side of the centre. For the Gaussian family it is
  also the standard deviation (unless \`options\$sd\` is given).

- GSD:

  Numeric. Ground sampling distance (cell size) in metres.

- size_std:

  Numeric. Half-size of the window, in number of \`radius\`.

- family:

  Character (one of the families in Details) or a function \`function(r,
  options)\`.

- options:

  List. Parameters of the kernel family.

- discretisation:

  Character. \`"point"\` or \`"cell"\` (see Details).

- subcells:

  Integer. Number of points per cell side used by \`discretisation =
  "cell"\`.

## Value

A square matrix with an odd number of rows, summing to 1.

## Details

A kernel family is a density \\k(r)\\ of the distance \\r\\ (m) to the
source, whose integral over the plane is 1. The families and their
parameters (in \`options\`) are:

- \`"gaussian"\`:

  \`sd\`: \\k(r) = \exp(-r^2 / 2 sd^2) / (2 \pi sd^2)\\. \`sd\` defaults
  to \`radius\`.

- \`"negExponential"\`:

  \`a\`: \\k(r) = \exp(-r / a) / (2 \pi a^2)\\.

- \`"geometric"\`:

  \`a \< -2\`: \\k(r) = (a + 1)(a + 2) / (2 \pi) (1 + r)^a\\.

- \`"k2Dt"\`:

  \`a \> 0\`, \`b \> 1\` (2D Student): \\k(r) = (b - 1) / (\pi a^2) (1 +
  r^2 / a^2)^{-b}\\.

- \`"invPowerLaw"\`:

  \`a \> 0\`, \`b \> 2\`: \\k(r) = (b - 1)(b - 2) / (2 \pi a^2) (1 + r /
  a)^{-b}\\.

- \`"weibull"\`:

  \`a \> 0\`, \`b \> 0\`: \\k(r) = b / (2 \pi a^2) r^{b - 2} \exp(-(r /
  a)^b)\\.

\`family\` can also be a function \`function(r, options)\` returning
such a density.

Two ways of putting the kernel on the grid are available:

- \`"point"\`:

  (default) the density is evaluated at the cell centres and the matrix
  is rescaled to sum to 1. Fine when the kernel is wider than a cell.

- \`"cell"\`:

  each cell gets the mass of the kernel over the cell (mean of
  \`subcells^2\` points per cell times the cell area), and the mass that
  is not resolved (below the cell size, or beyond the window) stays in
  the central cell. Use it when the kernel is narrower than a cell, e.g.
  a spray-drift kernel fitted with \[fit_kernel()\].

## See also

\[compute_dispersal()\], \[deposition()\], \[fit_kernel()\]

## Examples

``` r
k <- compute_kernel(radius = 50, GSD = 25)
sum(k)
#> [1] 1
# a long-tailed spray-drift kernel, over a window of 500 m
k <- compute_kernel(radius = 500, GSD = 20, size_std = 1,
                    family = "k2Dt", options = list(a = 0.08, b = 1.49),
                    discretisation = "cell")
k[26, 26]   # mass that stays in the cell of the source
#> [1] 0.9922592
```
