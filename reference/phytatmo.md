# Measures of pesticides in the air (PhytAtmo)

These functions give access to PhytAtmo, the national database of the
measures of pesticides in the air made by the French air quality
monitoring networks (AASQA) since 2002, published by Atmo France
(<https://www.atmo-france.org/article/phytatmo>).

- `get_phytatmo()` returns the measures (one row per sample and
  substance) of the sites in a region of interest, for chosen substances
  and years.

- `get_phytatmo_sites()` returns the measurement sites, with the years
  and the number of samples of each.

- `get_phytatmo_substances()` returns the substances, with the number of
  measures, of quantified measures and of sites of each.

Atmo France publishes PhytAtmo as three Excel files on data.gouv.fr
(<https://www.data.gouv.fr/datasets/5dfa4d268b4c416bb6270186>), and has
no API. Reading these files in R needs several GB of memory. The package
therefore reads a converted copy, hosted on a public S3 bucket
(Scaleway), with one small compressed file per site (a few KB to 200
KB). The conversion scripts are in the `raw_data` directory of the
package sources (`build_phytatmo.sh`).

## Usage

``` r
get_phytatmo(
  roi = NULL,
  substances = NULL,
  years = NULL,
  buffer = 0,
  version = .phytatmo_version,
  cache_dir = tools::R_user_dir("spacemodR", "cache"),
  quiet = FALSE,
  base_url = .phytatmo_url
)

get_phytatmo_sites(
  roi = NULL,
  buffer = 0,
  version = .phytatmo_version,
  cache_dir = tools::R_user_dir("spacemodR", "cache"),
  base_url = .phytatmo_url
)

get_phytatmo_substances(
  pattern = NULL,
  use = NULL,
  metabolites = TRUE,
  version = .phytatmo_version,
  cache_dir = tools::R_user_dir("spacemodR", "cache"),
  base_url = .phytatmo_url
)
```

## Arguments

- roi:

  An [`sf`](https://r-spatial.github.io/sf/reference/sf.html) (or `sfc`)
  object defining the Region Of Interest, in any projection. With `NULL`
  (default), the whole of France.

- substances:

  Character vector. Names of the active substances, as given by
  `get_phytatmo_substances()`, for instance `c("Folpel", "Glyphosate")`.
  Case is ignored. With `NULL` (default), all substances.

- years:

  Integer vector. Years of sampling, for instance `2019:2024`. With
  `NULL` (default), all years (2002 to 2024 in the current version).

- buffer:

  Numeric. Distance in meters added around `roi`. The sites are points,
  a few per department, so a field-scale `roi` usually holds none; a
  buffer of 10 to 50 km finds the nearest ones. Default is 0.

- version:

  Character. Version of the database, after the name of the files
  published by Atmo France. Default is the latest one converted,
  `"v_06_2026"`.

- cache_dir:

  Character. Directory where the downloaded files are kept, so that
  later calls read them from the disk. Defaults to the user cache
  directory of the package. The whole database takes 6 MB. Set to `NULL`
  to keep nothing.

- quiet:

  Logical. If `FALSE` (default), reports the number of sites read.

- base_url:

  Character. URL of the hosted files. Exposed mainly for testing against
  a copy.

- pattern:

  Character. Regular expression to filter the substance names (case is
  ignored). With `NULL` (default), all substances.

- use:

  Character vector. Uses to keep, among `"herbicide"`, `"fungicide"`,
  `"insecticide"`, `"acaricide"`, `"nematicide"`, `"molluscicide"`,
  `"rodenticide"`, `"growth regulator"` and `"other"`. With `NULL`
  (default), all uses.

- metabolites:

  Logical. If `FALSE`, leaves out the degradation products
  (`metabolite = TRUE`). Default is `TRUE`.

## Value

`get_phytatmo()` returns an
[`sf`](https://r-spatial.github.io/sf/reference/sf.html) object of
points in Lambert-93 (EPSG:2154), one row per sample and substance,
sorted by site, substance and date, with the columns:

- site_id:

  Identifier of the site (one per AASQA, commune and position), shared
  with `get_phytatmo_sites()`.

- aasqa, commune, insee:

  Network in charge, commune and its INSEE code.

- x_l93, y_l93:

  Coordinates of the site in Lambert-93.

- coord_source:

  `"aasqa"`: position given by the network; `"aasqa_corrected"`:
  position corrected (see Details); `"commune_centre"`: position missing
  in the source, set to the centre of the commune.

- date_start, date_end:

  Start and end of the sampling. They are the clock times given by the
  network (local time of the site), stored with the time zone `"UTC"` so
  that R does not shift them.

- year, week:

  Year and week number of the sampling.

- n_days:

  Duration of the sampling, in days.

- pm_cut:

  Size of the particles sampled: `"PM10"` or `"TSP"` (total suspended
  particles).

- flow_m3h:

  Flow of the sampler, in m3/h.

- substance:

  Name of the active substance.

- concentration:

  Concentration in the air, in ng/m3, gas and particles together. It is
  0 when the substance was not detected.

- flag:

  `"quantified"`, `"<LQ"` (detected but below the limit of
  quantification) or `"<LD"` (below the limit of detection).

- ld, lq:

  Limits of detection and of quantification, in ng/m3. They depend on
  the laboratory and the year, and are sometimes missing.

`get_phytatmo_sites()` returns an `sf` object of points in Lambert-93,
one row per site, with the columns `site_id`, `aasqa`, `commune`,
`insee`, `x_l93`, `y_l93`, `coord_source`, `first_year`, `last_year`,
`n_samples` (number of sampling periods), `n_substances` and
`n_measures`.

`get_phytatmo_substances()` returns a data frame, one row per substance,
with the columns `substance`, `n_measures`, `n_quantified`, `n_sites`,
`first_year`, `last_year`, and:

- use:

  Use of the substance (`"herbicide"`, `"fungicide"`, `"insecticide"`,
  ...). For a metabolite, the use of its parent substance.

- metabolite:

  `TRUE` for a degradation product (for instance AMPA, from glyphosate,
  or desethylatrazine, from atrazine).

- use_source:

  `"E-Phy"`: most frequent function of the products holding the
  substance in the E-Phy catalogue of ANSES
  (<https://www.data.gouv.fr/datasets/575e9fac88ee38072a640390>),
  withdrawn products included; `"manual"`: substance not found in E-Phy
  (old banned substances, metabolites, other spellings), classified by
  hand.

PhytAtmo itself has no category of use. A safener such as benoxacor,
sold only in herbicide products, is classified as a herbicide.

## Details

`get_phytatmo()` first selects the sites in `roi` from the table of
sites, then downloads the file of each site (or, with `roi = NULL`, one
file of 6 MB for the whole of France), and keeps the rows of
`substances` and `years`.

**Censored values.** Most measures are below the limits of detection or
quantification (`flag`). The source gives them a concentration of 0.
Before computing means or fitting a model, choose how to treat them, for
instance replace them by `ld / 2` or `lq / 2`, or use a method for
censored data.

**Corrections made to the source** (version `"v_06_2026"`):

- INSEE codes get back their leading zero (`"8218"` becomes `"08218"`).

- Sainte-Pazanne (44186): the x coordinate, 10 times too large, is
  divided by 10.

- Eight sites of ATMO GRAND EST (2021-2022) have no coordinates. They
  are placed at the centre of their commune (<https://geo.api.gouv.fr>).

- Eight sites of QUALITAIR CORSE have no INSEE code. It is taken from
  the commune that holds the site.

**Overseas.** The networks give the positions in Lambert-93 even in the
overseas departments (Guadeloupe, Martinique, Guyane, La Réunion,
Mayotte). These coordinates are far outside the usual extent of
Lambert-93, but they fall at the right place once projected, for
instance with `sf::st_transform(x, 4326)`.

**GIS.** The bucket also holds the whole database as one FlatGeobuf file
with a spatial index (about 400 MB), for QGIS or GDAL:
<https://spacemod-phytatmo.s3.fr-par.scw.cloud/phytatmo_v_06_2026.fgb>.

**Terms of use.** The data are under the Open Database License (ODbL),
and so is the converted copy read here: a database derived from it and
shared must stay under the ODbL. Cite them as: "Atmo France et
Associations agréées de surveillance de la qualité de l'air". They
describe the air compartment; there is no health reference value for
pesticides in ambient air.

## Note

These functions require a working internet connection, unless the files
are already in `cache_dir`.

## Examples

``` r
if (FALSE) { # \dontrun{
  data(roi_metaleurop)

  # sites within 30 km of the Metaleurop site
  sites <- get_phytatmo_sites(roi_metaleurop, buffer = 30000)
  sites

  # substances
  subs <- get_phytatmo_substances("chlor")
  head(subs[order(-subs$n_quantified), ])
  herbicides <- get_phytatmo_substances(use = "herbicide", metabolites = FALSE)

  # time series of two substances at these sites
  x <- get_phytatmo(roi_metaleurop, buffer = 30000,
                    substances = c("Folpel", "Prosulfocarbe"),
                    years = 2019:2024)
  table(x$substance, x$flag)

  library(ggplot2)
  ggplot(x, aes(date_start, concentration, colour = commune)) +
    geom_point(aes(shape = flag)) +
    facet_wrap(~substance, scales = "free_y")
} # }
```
