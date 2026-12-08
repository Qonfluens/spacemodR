# Deposit of an emitted substance over time

Computes the deposit of a substance (e.g. a pesticide spray) emitted by
source polygons on given dates, dispersed by a kernel and degraded over
time. The result has one layer per date of \`dates\`.

## Usage

``` r
deposition(
  sources,
  emission,
  template,
  kernel,
  id = "id",
  dates = NULL,
  dt50 = NULL,
  loss = 0,
  beta = 1,
  method = "fft"
)
```

## Arguments

- sources:

  An \`sf\` object of polygons, with a column \`id\`.

- emission:

  A \`data.frame\` with one row per emission: a column \`id\` (the
  source), \`date\` (a \`Date\` or a number, one of \`dates\`) and
  \`emission\` (amount per unit area, e.g. kg/ha).

- template:

  A \`SpatRaster\` defining the grid (e.g. from \[soil_grid()\]).

- kernel:

  A kernel matrix built for the resolution of \`template\` (see
  \[compute_kernel()\]). \`matrix(1)\` means no dispersal.

- id:

  Character. Name of the column identifying the sources in \`sources\`
  and \`emission\`.

- dates:

  Vector of \`Date\` (or numbers, in days): the dates of the output
  layers. Default: every day from the first to the last emission.

- dt50:

  \`NULL\` (no degradation), a number, or the name of a numeric column
  of \`sources\`: half-life of the deposit, in days. \`NA\` or \`Inf\`
  mean no degradation.

- loss:

  Numeric. Fraction of the deposit lost at each step of \`dates\` (e.g.
  wash-off), of length 1 or \`length(dates)\`; applied with the
  degradation, from the second date on.

- beta:

  Numeric. Fraction of the emission that is deposited.

- method:

  Character. Dispersal method passed to \[compute_dispersal()\]:
  \`"fft"\` (default) or \`"convolution"\`.

## Value

A \`SpatRaster\` with one layer per date (names: the dates; for
\`Date\`, also set with \[terra::time()\]).

## Details

For each emission date, the emissions of the sources are rasterised on
\`template\` (a cell takes the emission of the source covering its
centre), multiplied by \`beta\` and dispersed with \`kernel\` by
\[compute_dispersal()\]. The deposits are then accumulated along
\`dates\`: between two dates separated by \\\Delta t\\, a deposit is
multiplied by \\2^{-\Delta t / DT50} (1 - loss)\\. The degradation of a
deposit starts on its own emission date. Sources with different \`dt50\`
decay at their own rate (one pool per value of \`dt50\`).

Because the kernel sums to 1, the deposit is in the unit of the
emission: an emission in kg/ha gives a deposit in kg/ha. The mass
dispersed out of \`template\` is lost.

## See also

\[compute_kernel()\], \[compute_dispersal()\]

## Examples

``` r
# two sources in a 2 x 2 grid of 10 m cells, no dispersal
grid <- terra::rast(terra::ext(0, 20, 0, 20), resolution = 10)
cell <- function(x, y) sf::st_polygon(list(rbind(c(x, y), c(x + 10, y),
  c(x + 10, y + 10), c(x, y + 10), c(x, y))))
sources <- sf::st_sf(id = c("A", "B"), geometry = sf::st_sfc(cell(0, 10), cell(10, 0)))
emission <- data.frame(id = c("A", "B"), date = c(1, 4), emission = 10)
dep <- deposition(sources, emission, grid, kernel = matrix(1),
                  dates = 1:10, dt50 = 2)
terra::values(dep)[c(1, 4), ]
#>       1        2 3         4        5        6        7         8        9
#> [1,] 10 7.071068 5  3.535534 2.500000 1.767767 1.250000 0.8838835 0.625000
#> [2,]  0 0.000000 0 10.000000 7.071068 5.000000 3.535534 2.5000000 1.767767
#>             10
#> [1,] 0.4419417
#> [2,] 1.2500000
```
