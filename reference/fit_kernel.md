# Fit a dispersal kernel to a drift curve

Finds the parameters of an isotropic kernel whose field-edge deposit
(\[kernel_edge()\]) best matches a target drift curve, by default the
Rautmann curve for arable crops (\[rautmann()\]). The criterion is the
sum of squared differences of the log10 deposits at the distances \`d\`.

## Usage

``` r
fit_kernel(
  family,
  d = c(1, 2, 3, 5, 7.5, 10, 15, 20, 30, 50),
  target = rautmann(d),
  start = NULL,
  lower = NULL,
  upper = NULL
)
```

## Arguments

- family:

  Kernel family, as in \[compute_kernel()\].

- d:

  Numeric. Distances to the field edge (m) where curves are compared.

- target:

  Numeric. Target deposit (fraction of the dose) at \`d\`.

- start, lower, upper:

  Named numeric vectors. Start values and bounds of the parameters.

## Value

A list of class \`kernel_fit\` with \`family\`, \`options\` (the fitted
parameters, to pass to \[compute_kernel()\]), \`rmse_log10\` (root mean
square error of the log10 deposits), \`convergence\` (from \`optim\`)
and \`fit\`, a data frame of \`d\`, \`target\` and \`fitted\`.

## Details

Each parameter is optimised on an unconstrained scale (logit or log of
the distance to its bounds) with \[stats::optim()\], so the bounds are
never reached. Start values and bounds are provided for the families of
\[compute_kernel()\]; for a function, give \`start\`, \`lower\` and
\`upper\`.

A kernel fitted to spray drift is usually much narrower than a cell (a
few centimetres): use it in \[compute_kernel()\] with \`discretisation =
"cell"\`.

## Examples

``` r
# \donttest{
fit <- fit_kernel("k2Dt")
fit
#> Kernel k2Dt fitted on 10 distances
#> Parameters: a = 0.08162, b = 1.489 
#> RMSE of log10 deposit: 0.000188 (factor 1 )
# }
```
