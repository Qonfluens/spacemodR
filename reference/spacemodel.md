# Create a spacemodel object

Constructor for the \`spacemodel\` class. This function combines spatial
data (a raster stack) and ecological data (a trophic table) into a
single object used for modelling.

## Usage

``` r
spacemodel(raster_stack, trophic_tbl)

# S4 method for class 'spacemodel'
show(object)

# S4 method for class 'spacemodel,missing'
plot(x, y, graph = FALSE, ...)
```

## Arguments

- raster_stack:

  A
  [`SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
  object (multi-layer stack) representing the spatial distribution of
  the species or groups.

- trophic_tbl:

  An object of class `trophic_tbl` containing the ecological parameters
  and properties of the species.

- object:

  A `spacemodel`.

- x:

  A `spacemodel`.

- y:

  Missing: all layers are plotted, as for a `SpatRaster`.

- graph:

  Logical. `TRUE` to draw the food web instead of the layers.

- ...:

  Passed to
  [`plot()`](https://rspatial.github.io/terra/reference/plot.html) of
  the food web or of the raster.

## Value

An object of class `spacemodel`: a
[`SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
(every terra function works on it) with the following additional
attributes:

- `trophic_tbl`: The `trophic_tbl` object passed as input.

- `spacemodel`: A logical flag set to `TRUE`, kept for compatibility
  with code written for earlier versions.

Printing it shows the layers with their trophic level, then the raster.
`plot(x, graph = TRUE)` draws the food web; `plot(x)` and `plot(x, y)`
plot the layers as for any `SpatRaster`.

## Details

The function performs several checks to ensure data consistency:

- Verifies that `raster_stack` is a `SpatRaster`.

- Verifies that `trophic_tbl` is a `trophic_tbl` object.

- Ensures the number of raster layers matches the number of levels in
  the trophic table.

- Ensures that the names of the raster layers match the names in the
  trophic table.

## See also

[`rast`](https://rspatial.github.io/terra/reference/rast.html),
`trophic_tbl`

## Examples

``` r
library(terra)
r <- rast(nrows = 10, ncols = 10, nlyrs = 2, vals = runif(200))
names(r) <- c("soil", "plant")
web <- trophic() |> add_link("soil", "plant", 1)
model <- spacemodel(r, web)
model
#> spacemodel: 2 layers, trophic level in brackets
#>   soil (1), plant (2)
#> 
#> class       : SpatRaster
#> size        : 10, 10, 2  (nrow, ncol, nlyr)
#> resolution  : 36, 18  (x, y)
#> extent      : -180, 180, -90, 90  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (CRS84) (OGC:CRS84)
#> source(s)   : memory
#> names       :     soil,    plant
#> min values  : 0.001315, 0.005728
#> max values  :  0.99066, 0.999931
plot(model, graph = TRUE)
```
