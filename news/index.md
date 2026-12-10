# Changelog

## spacemodR 0.4.0

### Breaking changes

- **Missing cells in the kernel window:**
  [`compute_dispersal()`](https://qonfluens.github.io/spacemodR/reference/compute_dispersal.md),
  [`dispersal()`](https://qonfluens.github.io/spacemodR/reference/dispersal.md)
  and
  [`transfer()`](https://qonfluens.github.io/spacemodR/reference/transfer.md)
  gain `na_rule`, which says how missing cells (`NA`, e.g. non-habitat)
  inside the kernel window count. Before, `method = "convolution"` gave
  `NA` to every cell whose window held an `NA` cell (the
  [`terra::focal()`](https://rspatial.github.io/terra/reference/focal.html)
  default), which removed every cell closer than half a kernel to a
  non-habitat cell (52% of the habitat of `sp22` in the Tutorial with a
  3 x 3 kernel), while `method = "fft"` counted them as 0. The defaults
  are now:
  - `"zero"` in
    [`compute_dispersal()`](https://qonfluens.github.io/spacemodR/reference/compute_dispersal.md)
    and
    [`dispersal()`](https://qonfluens.github.io/spacemodR/reference/dispersal.md):
    `NA` cells count as 0, like the cells outside the raster, and stay
    `NA` in the output. `"convolution"` and `"fft"` now give the same
    result.
  - `"renormalize"` in
    [`transfer()`](https://qonfluens.github.io/spacemodR/reference/transfer.md):
    when a consumer looks for food, the sum is divided by the weight of
    its kernel on the cells it can reach (not `NA`, inside the raster),
    so its exposure is the kernel-weighted mean of the food on its
    reachable range. The habitat spread by
    `exposure_weighting = "diffuse"` uses `"zero"`.
  - `na_rule = "window"` gives back the former results of
    `"convolution"`.

  Results change near non-habitat cells and near the edges of the raster
  (for
  [`transfer()`](https://qonfluens.github.io/spacemodR/reference/transfer.md)):
  cells that were `NA` now have a value.

### New Features & Improvements

- **Species occurrences from GBIF:** new function
  [`get_gbif_data()`](https://qonfluens.github.io/spacemodR/reference/get_gbif_data.md),
  which downloads the occurrence records of a species for a region of
  interest with the public GBIF search API (no account needed) and
  returns them as `sf` points.
- New article “Species Occurrences (GBIF)”, which compares the records
  of the wood mouse (*Apodemus sylvaticus*) with its habitat scores from
  EUNIS and OCS-GE.
- **Pesticides in the air (PhytAtmo):** new functions
  [`get_phytatmo()`](https://qonfluens.github.io/spacemodR/reference/phytatmo.md),
  [`get_phytatmo_sites()`](https://qonfluens.github.io/spacemodR/reference/phytatmo.md)
  and
  [`get_phytatmo_substances()`](https://qonfluens.github.io/spacemodR/reference/phytatmo.md),
  which read the national database of the measures of pesticides in the
  air made by the AASQA since 2002 (Atmo France, ODbL) for a region of
  interest, chosen substances and years. Atmo France has no API and
  publishes the data as large Excel files, so the package reads a
  cleaned copy hosted on Scaleway (one small file per site, cached
  locally). The conversion scripts are in `raw_data/build_phytatmo.sh`.
- **Dispersal kernels:**
  [`compute_kernel()`](https://qonfluens.github.io/spacemodR/reference/compute_kernel.md)
  gains `family` and `options` (Gaussian, negative exponential,
  geometric, 2D Student `k2Dt`, inverse power law, Weibull, or any
  function of the distance) and `discretisation`: `"point"` (default, as
  before) or `"cell"` (mass of the kernel per cell, for kernels narrower
  than a cell). The default Gaussian kernel is unchanged.
- **FFT dispersal:**
  [`compute_dispersal()`](https://qonfluens.github.io/spacemodR/reference/compute_dispersal.md)
  and
  [`dispersal()`](https://qonfluens.github.io/spacemodR/reference/dispersal.md)
  gain `method = "fft"`, the same convolution computed by fast Fourier
  transform, much faster for large kernels. `method = "convolution"` now
  flips the kernel, so that both methods compute a true convolution (no
  change for symmetric kernels).
- **Deposition over time:** new function
  [`deposition()`](https://qonfluens.github.io/spacemodR/reference/deposition.md),
  which computes the daily deposit of a substance emitted by source
  polygons (one row per emission in a table), dispersed by a kernel and
  degraded with a DT50 (one pool per DT50 value), with optional `loss`
  and `beta`. It returns a `SpatRaster` with one layer per date.
- **Spray drift:** new functions
  [`rautmann()`](https://qonfluens.github.io/spacemodR/reference/rautmann.md)
  (Rautmann / FOCUS drift curve),
  [`kernel_edge()`](https://qonfluens.github.io/spacemodR/reference/kernel_edge.md)
  (deposit of a kernel at a distance from a field edge) and
  [`fit_kernel()`](https://qonfluens.github.io/spacemodR/reference/fit_kernel.md)
  (fit of a kernel to a drift curve).
- New article “Spray Deposition over Time”, which rebuilds the briskaR
  vignette *Herbicide deposition* (diflufenican on RPG plots,
  autumn 2015) with these tools. Its data are in
  `inst/extdata/rescape_*`.

### Bug fixes

- **`spacemodel` is now a class:**
  [`spacemodel()`](https://qonfluens.github.io/spacemodR/reference/spacemodel.md)
  returns an object of the S4 class `spacemodel`, which extends
  `SpatRaster`, so every terra function still works on it. Printing it
  lists the layers with their trophic level, and
  `plot(model, graph = TRUE)` draws the food web (the former `print` and
  `plot` methods were never called). The check of the layer names now
  also rejects duplicated names and names missing from the food web.
- [`get_departements_for_roi()`](https://qonfluens.github.io/spacemodR/reference/get_departements_for_roi.md)
  accepts an `sfc` (as in its example) and uses all the geometries of
  the region of interest, not only the first one.
- Trophic Stan model: the posterior predictive check of herbivores
  (`ypl_`, `yh_ppc`) used the earthworm regression instead of the plant
  regression. The fit itself was not affected.

## spacemodR 0.3.5

CRAN release: 2026-10-12

### New Features & Improvements

- **Stacking order of habitat layers:**
  [`habitat()`](https://qonfluens.github.io/spacemodR/reference/habitat.md),
  [`add_habitat()`](https://qonfluens.github.io/spacemodR/reference/add_habitat.md)
  and
  [`add_nohabitat()`](https://qonfluens.github.io/spacemodR/reference/add_nohabitat.md)
  gain a `priority` argument, stored in a new `priority` column of the
  `habitat` object. In
  [`habitat_raster()`](https://qonfluens.github.io/spacemodR/reference/habitat_raster.md),
  overlapping features are stacked by priority and the pixel takes the
  value of the top one, so the result no longer depends on the order of
  the `add_*()` calls. By default each new layer goes on top of the
  previous ones, as before.
- **Continuity of thin structures:**
  [`habitat()`](https://qonfluens.github.io/spacemodR/reference/habitat.md),
  [`add_habitat()`](https://qonfluens.github.io/spacemodR/reference/add_habitat.md)
  and
  [`add_nohabitat()`](https://qonfluens.github.io/spacemodR/reference/add_nohabitat.md)
  gain a `touches` argument, stored in a new `touches` column. With
  `touches = TRUE`, lines and polygons fill every pixel they touch in
  [`habitat_raster()`](https://qonfluens.github.io/spacemodR/reference/habitat_raster.md),
  which keeps hedgerows, rivers or roads continuous; with
  `touches = FALSE`, polygons fill the pixels whose centre they cover.
- **Mixed geometries:**
  [`habitat_raster()`](https://qonfluens.github.io/spacemodR/reference/habitat_raster.md)
  now accepts points, lines and polygons in the same `habitat` object.
- The “Habitat Layer” article explains `priority` and `touches` on a
  watercourse of the Metaleurop landscape.
- **OCS-GE from IGN:** new function
  [`get_ocsge()`](https://qonfluens.github.io/spacemodR/reference/get_ocsge.md),
  a single entry point to get the OCS-GE of a region of interest, with a
  `source` argument. `source = "ign"` calls the new
  [`get_ocsge_data_ign()`](https://qonfluens.github.io/spacemodR/reference/get_ocsge_data_ign.md),
  which downloads the per-department GeoPackages of the IGN
  Géoplateforme (no API key), keeps them in a cache directory and lets
  you choose the vintage with `year`. `source = "fgb"` calls
  [`get_ocsge_data_fgb()`](https://qonfluens.github.io/spacemodR/reference/get_ocsge_data_fgb.md),
  unchanged. Extracting the IGN archives needs the `archive` package or
  the `7z` command line tool.
- **OCS-GE / EUNIS crosswalk:** new dataset `ref_ocsge_eunis`, a ranked
  correspondence between the 14 OCS-GE cover classes (`CS`), optionally
  refined by land use (`US`), and the 45 EUNIS Level 2 classes, with the
  share of each match measured on the Metaleurop site.
- **Land use in OCS-GE habitats:** `ocsge_species_dict` now has rows for
  47 (cover, use) pairs (`code_us`) in addition to the 14 covers,
  derived from `eunis_species_dict` through `ref_ocsge_eunis`.
  [`join_ocsge_species()`](https://qonfluens.github.io/spacemodR/reference/join_ocsge_species.md)
  gains a `us_col` argument: when the polygons carry the land use, they
  take the scores of their (cover, use) pair, and of their cover
  otherwise. New dataset `ocsge_us_metaleurop`, the OCS-GE of the
  Metaleurop site with cover and use.
- **Habitat data sources guide:** the article “Habitat Layer from EUNIS”
  becomes “Habitat Data Sources”. It compares OCS-GE cover, OCS-GE cover
  and use, and EUNIS, shows how to move between them, and lists the
  other sources that could refine them.

### Behaviour changes

- `touches` defaults to `TRUE`, whereas
  [`habitat_raster()`](https://qonfluens.github.io/spacemodR/reference/habitat_raster.md)
  used to fill the pixels whose centre is covered by a polygon, and the
  pixels of a thin line. Existing rasters therefore change: features are
  drawn larger. Set `touches = FALSE` to get the previous result, in
  particular for layers of contiguous polygons such as a land cover map.
- **`ocsge_species_dict` rebuilt with the columns of
  `eunis_species_dict`:** `weight_global` becomes `suitability`,
  `weight_movement` becomes `permeability`, `weight_breeding` and the
  species-level columns (`sppID`, `taxon_group`, `habitat_breadth`,
  `specialization`, `confidence`, `in_france`) are added, and cover
  codes are written without space (`"CS2.2.1"`). The scores themselves
  changed: they follow an anchored scale, are lower on classes that are
  not habitat, and movement accounts for flight. `resistance` is now on
  a 1-100 logarithmic scale derived from `permeability` (it was a 1-10
  score): code that rescaled it, or tested `resistance == 10`, must be
  updated (use `permeability == 0` for impassable classes).
- **`nom_espece` renamed `species_name`** in `ocsge_species_dict` and
  `eunis_species_dict`.
- [`plot_species_habitat()`](https://qonfluens.github.io/spacemodR/reference/plot_species_habitat.md)
  now expects `suitability` instead of `weight_global`, and draws
  resistance on a log scale.

### Bug fixes

- [`habitat_raster()`](https://qonfluens.github.io/spacemodR/reference/habitat_raster.md)
  no longer fails on an empty `habitat` object.
- [`get_eunis_data()`](https://qonfluens.github.io/spacemodR/reference/get_eunis_data.md)
  returned the raster upside down (north and south swapped), because the
  image exported by the EEA service carries no georeferencing. The image
  is now georeferenced before being read. The Metaleurop layer shipped
  in `inst/extdata/eunis_metaleurop_L2.tif` was rebuilt; rasters
  obtained with earlier versions must be downloaded again.

### Packaging

- Preparation of the CRAN submission: shorter package title,
  [`get_eunis_data()`](https://qonfluens.github.io/spacemodR/reference/get_eunis_data.md)
  now takes `service_url = NULL` by default (the EEA service, as
  before), the examples of
  [`habitat_raster()`](https://qonfluens.github.io/spacemodR/reference/habitat_raster.md)
  and [`plot()`](https://rspatial.github.io/terra/reference/plot.html)
  for habitat objects are run, and the vignette figures are lighter.
- [`calibrate_simple()`](https://qonfluens.github.io/spacemodR/reference/calibrate_simple.md)
  checked for the wrong compiled model before sampling.
- `dispersal(method = "omniscape")` reports its progress with
  [`message()`](https://rdrr.io/r/base/message.html) instead of
  [`cat()`](https://rdrr.io/r/base/cat.html).

## spacemodR 0.3.0

### New Features & Improvements

- **Soil interpolation (kriging):** new functions to build soil
  contamination rasters from sampling points, without additional
  dependency:
  [`soil_variogram()`](https://qonfluens.github.io/spacemodR/reference/soil_variogram.md),
  [`fit_soil_variogram()`](https://qonfluens.github.io/spacemodR/reference/fit_soil_variogram.md),
  [`soil_vgm()`](https://qonfluens.github.io/spacemodR/reference/soil_vgm.md),
  [`krige_soil()`](https://qonfluens.github.io/spacemodR/reference/krige_soil.md)
  (ordinary kriging or kriging with external drift),
  [`cv_soil()`](https://qonfluens.github.io/spacemodR/reference/cv_soil.md)
  (random or spatial-block cross-validation),
  [`kernel_smooth_soil()`](https://qonfluens.github.io/spacemodR/reference/kernel_smooth_soil.md)
  (Gaussian smoothing reusing
  [`compute_kernel()`](https://qonfluens.github.io/spacemodR/reference/compute_kernel.md)),
  [`soil_grid()`](https://qonfluens.github.io/spacemodR/reference/soil_grid.md)
  and
  [`source_covariates()`](https://qonfluens.github.io/spacemodR/reference/source_covariates.md)
  (distance / wind covariates around a point source). New dataset
  `soil_metaleurop` (595 soil Cd, Pb, Zn samples) and new article “Soil
  contamination maps by kriging”.
- **EUNIS land cover:** new function
  [`get_eunis_data()`](https://qonfluens.github.io/spacemodR/reference/get_eunis_data.md)
  to download EUNIS Level 1 / Level 2 land cover rasters for a region of
  interest from the EEA Ecosystem Type Map v3.1 service, and new lookup
  dataset `ref_eunis`.
- **Trophic graph plots:**
  [`plot()`](https://rspatial.github.io/terra/reference/plot.html) for
  trophic objects gains link weights and custom colors.
- **Dispersal:** cleaned up the kernel dispersal code.

### Packaging

- Installable directly from GitHub with
  `remotes::install_github("Qonfluens/spacemodR")`.
- Source and binary packages are attached to each GitHub release.

## spacemodR 0.2.0

### Breaking Changes

- **Refactored trophic fluxes interface:** The `intake()` function has
  been completely redesigned and renamed to
  [`flux()`](https://qonfluens.github.io/spacemodR/reference/flux.md) to
  better reflect the mathematical and ecological concept of transfer
  rates.
- **New pipe-friendly syntax:** The definition of transfer parameters no
  longer uses multiple named arguments. Users must now initialize the
  table with
  [`flux()`](https://qonfluens.github.io/spacemodR/reference/flux.md)
  and chain specific rules using the new
  [`add_flux()`](https://qonfluens.github.io/spacemodR/reference/add_flux.md)
  function.
- **Namespace conflict resolution:** The internal utility function
  previously named
  [`flux()`](https://qonfluens.github.io/spacemodR/reference/flux.md)
  (used within the
  [`transfer()`](https://qonfluens.github.io/spacemodR/reference/transfer.md)
  function) has been renamed to avoid conflicts with the new main API.

### New Features & Improvements

- **New
  [`add_flux()`](https://qonfluens.github.io/spacemodR/reference/add_flux.md)
  function:** Allows for adding transfer rules in a readable, sequential
  manner (e.g.,
  `add_flux(from = "soil", to = "plant", value = ~ 10^x / 32)`).
- **Global target rules:** In
  [`add_flux()`](https://qonfluens.github.io/spacemodR/reference/add_flux.md),
  if the source compartment (`from`) is not specified, the rule
  (`value`) is automatically applied to all links pointing to the target
  compartment (`to`).
- **Safe default values:** The
  [`flux()`](https://qonfluens.github.io/spacemodR/reference/flux.md)
  function now features an explicit `default` parameter. It is highly
  recommended to use `1` (full transfer) or `0` (no transfer) instead of
  `NA` to prevent the propagation of missing values during subsequent
  model calculations.

## spacemodR 0.1.3

CRAN release: 2026-02-20

- **Bug Fixes:**
  - Fixed an `rlang_error` (replacement has length zero) in `spacemodel`
    raster layer sub-assignment within the Tutorial vignette.
  - Removed non-ASCII characters (smart quotes) from the
    `DBFunc_BirdFuncDat` dataset to pass CRAN checks.
  - Resolved R CMD Check notes regarding
    `no visible binding for global variable` (`weight_global`,
    `weight_foraging`, `resistance`).
- **Documentation & Data:**
  - Added complete `roxygen2` documentation for internal datasets:
    `FmrBT`, `DBFunc_MamFuncDat`, and `DBFunc_BirdFuncDat`.
  - Translated and enhanced the `Food_Intake` vignette into professional
    scientific English.
  - Updated the `pkgdown` website structure to use a clean 3-tier
    navigation system (Quick Start, Core Guides, Example Zoo).

## spacemodR 0.1.2

- **New Features:**
  - Added the `Food_Intake` module and dataset integration (FmrBT,
    EltonTraits) to compute Daily Food Intake (DFI).
  - Included the Eco-SSL (Ecological Soil Screening Levels) risk index
    assessment example.
- **Enhancements:**
  - Improved the `Omniscape_Connectivity` tutorial with real-world
    spatial data for the Wood Mouse (*Apodemus sylvaticus*).

## spacemodR 0.1.0

- **Initial Release:**
  - Introduced the core `spacemodel` class for merging raster stacks and
    trophic networks.
  - Added `transfer` and `dispersal` modeling functions.
  - Integrated external Julia Omniscape connectivity algorithms.
