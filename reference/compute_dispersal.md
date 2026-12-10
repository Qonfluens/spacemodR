# Compute dispersal or spread map (Generic Engine)

Low-level function to apply spatial processing (Convolution or External
algorithms) to a raster. It handles NA masking and method dispatch to
Julia if necessary.

## Usage

``` r
compute_dispersal(
  x,
  method = "convolution",
  options = list(),
  mask = NULL,
  na_rule = c("zero", "window", "renormalize")
)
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

- na_rule:

  Character. \`"zero"\` (default), \`"renormalize"\` or \`"window"\`:
  how \`NA\` cells inside the kernel window count (see Details). Not
  used by \`"omniscape"\`.

## Value

A
[`SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
object containing the dispersed values.

## Details

\`"convolution"\` and \`"fft"\` compute the same convolution of each
layer of \`x\` with \`options\$kernel\` (a matrix with an odd number of
rows and columns, laid out like a raster). Cells outside the raster
count as 0, so the mass dispersed beyond the edges is lost. \`NA\` cells
of \`x\` stay \`NA\` in the output. \`"convolution"\` uses
\[terra::focal()\], whose cost grows with the size of the kernel;
\`"fft"\` uses \[stats::fft()\] on a zero-padded grid, whose cost does
not depend on the kernel size: use it for kernels larger than about 20 x
20 cells. Both give the same result for each \`na_rule\`.

\`na_rule\` says how \`NA\` cells inside the kernel window count:

- \`"zero"\` (default): they count as 0, like the cells outside the
  raster. A cell next to a non-habitat cell keeps a value, but the part
  of the kernel on \`NA\` cells is lost. Use it to spread a habitat or a
  quantity (dispersal): what falls on \`NA\` cells is lost.

- \`"renormalize"\`: the sum is divided by the weight of the kernel on
  the cells that are not \`NA\` and inside the raster, so the result is
  the kernel-weighted mean of the valid cells. Use it for an average
  over a home range (exposure): an animal only feeds where it can go.
  With a kernel that sums to 1, it equals \`"zero"\` wherever the whole
  window is valid.

- \`"window"\`: a window that holds an \`NA\` cell gives \`NA\`
  (\[terra::focal()\] default). This was the rule of \`"convolution"\`
  before spacemodR 0.4.0; it removes every cell closer than half a
  kernel to an \`NA\` cell.
