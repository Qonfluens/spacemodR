# Compute dispersal or spread map (Generic Engine)

Low-level function to apply spatial processing (Convolution or External
algorithms) to a raster. It handles NA masking and method dispatch to
Julia if necessary.

## Usage

``` r
compute_dispersal(x, method = "convolution", options = list(), mask = NULL)
```

## Arguments

- x:

  SpatRaster. Source layer(s) to disperse.

- method:

  Character. "convolution", "fft" or "omniscape".

- options:

  List. Parameters (e.g., \`kernel\` for convolution and fft).

- mask:

  SpatRaster (optional). A mask to apply after dispersion (e.g.,
  maintain original NA structure).

## Value

A
[`SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
object containing the dispersed values.

## Details

\`"convolution"\` and \`"fft"\` compute the same convolution of each
layer of \`x\` with \`options\$kernel\` (a matrix with an odd number of
rows and columns, laid out like a raster). Cells outside the raster
count as 0, so the mass dispersed beyond the edges is lost. \`NA\` cells
of \`x\` count as 0 and stay \`NA\` in the output. \`"convolution"\`
uses \[terra::focal()\], whose cost grows with the size of the kernel;
\`"fft"\` uses \[stats::fft()\] on a zero-padded grid, whose cost does
not depend on the kernel size: use it for kernels larger than about 20 x
20 cells.
