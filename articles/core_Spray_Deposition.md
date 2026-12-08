# Spray Deposition on a Real Landscape

This article computes the deposit of a **herbicide sprayed on real
fields**, day by day, with its degradation in soil. It follows the
vignette *Herbicide deposition* of the package briskaR, rebuilt with the
tools of spacemodR: the output is a `SpatRaster` with one map per day,
which can then be used as a contamination layer in the rest of the
workflow.

|  | This article |
|----|----|
| Landscape | RPG 2016 plots, 5 x 5 km, Deux-Sèvres (France), 858 plots |
| Sources | 133 winter-cereal plots treated with diflufenican |
| Emission | one spray per plot, 19/10 - 27/12/2015 |
| Grid | 20 m cells, 200 m margin ([`soil_grid()`](https://qonfluens.github.io/spacemodR/reference/soil_grid.md)) |
| Kernel | 2D Student `k2Dt` fitted to the Rautmann drift curve, put on the grid by cell ([`fit_kernel()`](https://qonfluens.github.io/spacemodR/reference/fit_kernel.md), [`compute_kernel()`](https://qonfluens.github.io/spacemodR/reference/compute_kernel.md)) |
| Dispersal | convolution by FFT (`compute_dispersal(method = "fft")`) |
| Degradation | first order in soil from the spray day, `dt50 = 92` days ([`deposition()`](https://qonfluens.github.io/spacemodR/reference/deposition.md)) |

The steps and the functions used:

| Step | What | Function |
|----|----|----|
| 1 | Grid around the landscape | [`soil_grid()`](https://qonfluens.github.io/spacemodR/reference/soil_grid.md) |
| 2 | Dispersal kernel fitted to a drift curve | [`rautmann()`](https://qonfluens.github.io/spacemodR/reference/rautmann.md), [`fit_kernel()`](https://qonfluens.github.io/spacemodR/reference/fit_kernel.md), [`compute_kernel()`](https://qonfluens.github.io/spacemodR/reference/compute_kernel.md) |
| 3 | Emissions, dispersal and degradation over time | [`deposition()`](https://qonfluens.github.io/spacemodR/reference/deposition.md) |
| 4 | Compare the deposit around the plots with the drift curve | [`compute_dispersal()`](https://qonfluens.github.io/spacemodR/reference/compute_dispersal.md), [`deposition()`](https://qonfluens.github.io/spacemodR/reference/deposition.md) |
| 5 | Zoom on a small area with 1 m cells | [`compute_kernel()`](https://qonfluens.github.io/spacemodR/reference/compute_kernel.md), [`deposition()`](https://qonfluens.github.io/spacemodR/reference/deposition.md) |

``` r

library(spacemodR)
library(ggplot2)
library(sf)
library(terra)
```

## Data

The two input files are in `inst/extdata/` of the source repository
(they are written by `raw_data/rescape_diflufenican.R`).

- `rescape_landscape.gpkg`: the plots of the French Land Parcel
  Identification System (RPG 2016, IGN / ASP) in a 5 x 5 km square of
  the RESCAPE study area (south of Niort, Deux-Sèvres). Each plot has
  its main crop (`crop`) and an organic flag (`organic_2019`, Agence
  Bio).
- `rescape_diflufenican.csv`: one row per sprayed plot, with the dose
  and the spray date. This is the emission table.

``` r

plots <- st_read(extdata_repo("rescape_landscape.gpkg"), layer = "plots", quiet = TRUE)
spray <- read.csv(extdata_repo("rescape_diflufenican.csv"))
spray$date_spray <- as.Date(spray$date_spray)
head(spray)
#>   plot_id crop    substance dose_annual_kg_ha share_autumn dose_kg_ha
#> 1   12809  BLE diflufenican          0.096113        0.633   0.060839
#> 2   12925  BLE diflufenican          0.096113        0.633   0.060839
#> 3   15390 ORGE diflufenican          0.051663        0.633   0.032703
#> 4   25873  BLE diflufenican          0.175910        0.633   0.111350
#> 5   16459  BLE diflufenican          0.099193        0.633   0.062789
#> 6   22242  BLE diflufenican          0.128920        0.633   0.081604
#>   date_spray dt50_soil_days
#> 1 2015-10-19             92
#> 2 2015-10-19             92
#> 3 2015-10-19             92
#> 4 2015-10-19             92
#> 5 2015-10-21             92
#> 6 2015-10-21             92
```

Diflufenican is a herbicide of winter cereals, used before or just after
emergence. It is sprayed mostly in **autumn**, just after sowing. Using
a real substance gives every input a documented source:

- **Dose per plot.** The 2015 sales of the French BNVD (*Banque
  Nationale des Ventes des Distributeurs*, OFB) are allocated to
  communes x crop groups by the INRAE oBNVDs product, then spread over
  the conventional RPG plots of each crop (organic plots get 0).
  `dose_annual_kg_ha` is the mass of a plot divided by its area. In this
  square, 99.96 % of the diflufenican mass is on wheat (`BLE`), barley
  (`ORGE`) and other cereals (`CEREALES`), and only these plots are kept
  as sources.
- **Spray window.** The PhytAtmo air measurements (Atmo
  Nouvelle-Aquitaine) place 63.3 % of the annual use between 19 October
  and 27 December 2015 (`share_autumn`). The sprayed dose is
  `dose_kg_ha = share_autumn x dose_annual_kg_ha`: 12 to 111 g/ha, the
  order of magnitude of the label rates on cereals. The spray day is
  drawn at random in the window, one per plot.
- **Persistence.** The typical soil DT50 is 92 days (PPDB, Lewis et
  al. 2016).

``` r

summary(spray$dose_kg_ha * 1000)          # sprayed dose, g/ha
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>   12.01   54.77   60.84   67.47   81.60  111.35
table(spray$crop)
#> 
#>      BLE CEREALES     ORGE 
#>      109        3       21
```

## Landscape and grid

Sources are the plots of the spray table. Organic plots are never
sources: their BNVD mass is 0, so they are not in the spray table.
[`soil_grid()`](https://qonfluens.github.io/spacemodR/reference/soil_grid.md)
builds the grid where the deposit is computed: the bounding box of the
plots plus a margin of 200 m, with 20 m cells.

``` r

plots$sprayed <- plots$plot_id %in% spray$plot_id
sources <- merge(plots[plots$sprayed, c("plot_id", "crop")],
                 spray[, c("plot_id", "dose_kg_ha", "date_spray", "dt50_soil_days")],
                 by = "plot_id")
grid <- soil_grid(plots, res = 20, margin = 200)
grid
#> class       : SpatRaster
#> size        : 271, 271, 1  (nrow, ncol, nlyr)
#> resolution  : 20, 20  (x, y)
#> extent      : 423360, 428780, 6572560, 6577980  (xmin, xmax, ymin, ymax)
#> coord. ref. : RGF93 v1 / Lambert-93 (EPSG:2154)

ggplot() + theme_minimal() +
  geom_sf(data = plots, aes(fill = sprayed), colour = "grey40", linewidth = 0.1) +
  geom_sf(data = st_as_sfc(st_bbox(grid)), fill = NA) +
  scale_fill_manual(values = c("grey90", "darkorange"), name = "Diflufenican\nautumn 2015")
```

![](core_Spray_Deposition_files/figure-html/landscape-1.png)

## Dispersal kernel

### The drift curve

The drift of a spray boom is usually described by the Rautmann et
al. (2001) basic drift curves, used by the FOCUS surface-water scenarios
(FOCUS 2001, Appendix B). They give the deposit of one application, **in
% of the applied dose**, at a distance `d` from the field edge: a power
law `A x d^B`. For arable crops (1 application, 90th percentile),
`A = 2.7593` and `B = -0.9778`, i.e. 2.76 % at 1 m, 0.29 % at 10 m and
0.06 % at 50 m.
[`rautmann()`](https://qonfluens.github.io/spacemodR/reference/rautmann.md)
returns it **as a fraction** of the dose, with `d` set to 1 m below 1 m,
as in FOCUS. The curve is fitted on 1 to 50 m.

``` r

rautmann(c(1, 10, 50)) * 100     # % of the dose: 2.76, 0.29, 0.06
#> [1] 2.75930000 0.29040154 0.06019301
```

Two points to keep in mind. The curve is measured **downwind** of the
field, and it is a **90th percentile** of the measured deposits, i.e. a
high value. A kernel that spreads the drift equally in all directions,
fitted to this curve, puts the downwind deposit on every side of the
field: the drift it gives around a field is an upper estimate, not a
mean.

### From the drift curve to a kernel

A kernel `k(r)` gives the deposit at a distance `r` (m) from a source
**point**. A sprayed field is a surface: the deposit at a distance `d`
from the edge of a large field is the sum of the kernel over all the
points of the field.
[`kernel_edge()`](https://qonfluens.github.io/spacemodR/reference/kernel_edge.md)
computes it, and this is the quantity to compare with the Rautmann
curve.

The `geometric` kernel, `k(r) = (a + 1)(a + 2) / (2 pi) (1 + r)^a`, used
in the briskaR vignette, gives a deposit that decreases as `d^(a + 2)`.
With `a = B - 2 = -2.98` it has the slope of the Rautmann curve. But it
has no distance scale (the `1 +` fixes it at 1 m), so its level cannot
be adjusted: its deposit is about 20 times the Rautmann curve (Annex B).

The 2D Student kernel `k2Dt`,
`k(r) = (b - 1) / (pi a^2) x (1 + r^2 / a^2)^(-b)`, has two parameters:
its tail decreases as `r^(-2b)`, so the deposit decreases as
`d^(2 - 2b)`, which sets the slope (`b = 1 - B/2`), and the scale `a`
sets the level.
[`fit_kernel()`](https://qonfluens.github.io/spacemodR/reference/fit_kernel.md)
finds both by least squares on the log10 deposits between 1 and 50 m.

``` r

fit_drift <- fit_kernel("k2Dt")
fit_drift
#> Kernel k2Dt fitted on 10 distances
#> Parameters: a = 0.08162, b = 1.489 
#> RMSE of log10 deposit: 0.000188 (factor 1 )
```

The fitted kernel follows the Rautmann curve almost exactly (Annex B
compares it with other kernels). Its scale `a` is about 8 cm: nearly all
the dose lands where it is sprayed and only the tail drifts. The kernel
is therefore **much narrower than a cell**.

### On the grid

[`compute_kernel()`](https://qonfluens.github.io/spacemodR/reference/compute_kernel.md)
puts the kernel on the grid. With `discretisation = "cell"`, each cell
receives the mass of the kernel over the cell, and the part of the
kernel that is not resolved (below the cell size, or beyond the window)
stays in the cell of the source. `radius` and `size_std` set the size of
the window: here 2700 m on each side, about the half width of the grid.

``` r

k_drift <- compute_kernel(radius = 2700, GSD = 20, size_std = 1,
                          family = "k2Dt", options = fit_drift$options,
                          discretisation = "cell")
dim(k_drift)
#> [1] 271 271
mid <- (nrow(k_drift) + 1) / 2
k_drift[mid, mid + 0:3]        # fraction of the dose in the source cell and its neighbours
#> [1] 9.918961e-01 1.017798e-03 9.947350e-05 2.829131e-05
```

99.2 % of the dose stays in the cell where it is sprayed. The default
`discretisation = "point"` would be wrong here: it evaluates the kernel
at the cell centres, so it takes the peak of an 8 cm wide kernel as the
value of the whole source cell, and almost no drift is left (Annex B).

## Emission and deposition

The emission table has one row per spray: the plot (`plot_id`), the date
and the dose in kg/ha. The timeline runs from 1 October 2015 to 30 April
2016.

``` r

emission <- data.frame(plot_id = sources$plot_id,
                       date = sources$date_spray,
                       emission = sources$dose_kg_ha)
dates <- seq(as.Date("2015-10-01"), as.Date("2016-04-30"), by = "days")

area_ha <- as.numeric(st_area(sources)) / 1e4
emitted <- aggregate(list(kg = area_ha * sources$dose_kg_ha), list(Date = sources$date_spray), sum)
range(emitted$Date)
#> [1] "2015-10-19" "2015-12-26"
```

### What the air measurements say

When are the sprays made? The PhytAtmo database of Atmo France gives the
measures of pesticides in the air made by the air quality networks since
2002.
[`get_phytatmo_sites()`](https://qonfluens.github.io/spacemodR/reference/phytatmo.md)
lists its sites, and
[`get_phytatmo()`](https://qonfluens.github.io/spacemodR/reference/phytatmo.md)
reads their measures. This step needs an Internet connection.

We take three sites of Atmo Nouvelle-Aquitaine:

- **Niort**, the closest site to the landscape, measured in 2013 only;
- **Poitiers** and **Saint-Saturnin** (10 km west of Angoulême), the
  closest sites measured in 2015, the year of the simulation. The city
  of Angoulême itself was measured in 2004 and 2011 only.

``` r

centre <- st_centroid(st_union(plots))
sites <- get_phytatmo_sites()
sites$dist_km <- round(as.numeric(st_distance(sites, centre)) / 1000)

niort <- sites[st_nearest_feature(centre, sites), ]
in_2015 <- sites[sites$commune %in% c("Poitiers", "Saint Saturnin") &
                   sites$first_year <= 2015 & sites$last_year >= 2015, ]
stations <- rbind(niort, in_2015)
stations$year <- c(niort$last_year, 2015, 2015)
stations$label <- paste0(stations$commune, " (", stations$dist_km, " km), ", stations$year)
st_drop_geometry(stations)[, c("site_id", "commune", "first_year", "last_year", "dist_km", "year")]
#>     site_id        commune first_year last_year dist_km year
#> 143     143          Niort       2013      2013      11 2013
#> 18       18       Poitiers       2003      2024      81 2015
#> 174     174 Saint Saturnin       2015      2024      78 2015
```

PhytAtmo has no category of use, but
[`get_phytatmo_substances()`](https://qonfluens.github.io/spacemodR/reference/phytatmo.md)
adds one, taken from the E-Phy catalogue of ANSES. We read all the
herbicides, without their metabolites. Diflufenican is one of them,
named `"Diflufenicanil"` in the database.

``` r

herbicides <- get_phytatmo_substances(use = "herbicide", metabolites = FALSE)$substance
"Diflufenicanil" %in% herbicides
#> [1] TRUE

air <- do.call(rbind, lapply(seq_len(nrow(stations)), function(i) {
  x <- get_phytatmo(stations[i, ], substances = herbicides, years = stations$year[i],
                    quiet = TRUE)
  x$label <- stations$label[i]
  st_drop_geometry(x)
}))
air$label <- factor(air$label, stations$label)
air$mid <- air$date_start + (air$date_end - air$date_start) / 2

# spray window of the emission table, put on the calendar of each station
windows <- data.frame(label = factor(stations$label, stations$label),
                      start = as.POSIXct(paste0(stations$year, format(min(sources$date_spray), "-%m-%d")), tz = "UTC"),
                      end = as.POSIXct(paste0(stations$year, format(max(sources$date_spray), "-%m-%d")), tz = "UTC"))
# x axis: January to December of the year of each station
x_months <- function(lims) {
  y <- format(lims[1] + 86400 * 180, "%Y")
  as.POSIXct(paste0(y, c("-01-01", "-12-31")), tz = "UTC")
}
```

``` r

dff <- air[air$substance == "Diflufenicanil", ]
table(dff$label, dff$flag)
#>                               
#>                                <LD quantified
#>   Niort (11 km), 2013           19         10
#>   Poitiers (81 km), 2015        27          2
#>   Saint Saturnin (78 km), 2015  26          3

ggplot(dff) + theme_minimal() +
  geom_rect(data = windows, aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
            fill = "darkorange", alpha = 0.15) +
  geom_hline(aes(yintercept = lq), data = aggregate(lq ~ label, dff, median),
             linetype = "dashed", colour = "grey50") +
  geom_segment(aes(x = date_start, xend = date_end, y = concentration, yend = concentration,
                   colour = flag), linewidth = 1) +
  geom_point(aes(mid, concentration, colour = flag)) +
  facet_wrap(~label, ncol = 1, scales = "free_x") +
  scale_colour_manual(values = c("<LD" = "grey60", "<LQ" = "steelblue", quantified = "darkorange")) +
  scale_x_datetime(limits = x_months, date_labels = "%b", date_breaks = "1 month") +
  labs(x = NULL, y = "Diflufenican in air (ng/m3)", colour = NULL,
       title = "Diflufenican, PhytAtmo",
       subtitle = "shaded: spray window of the emission table (19/10 - 27/12)")
```

![](core_Spray_Deposition_files/figure-html/phytatmoDiflufenican-1.png)

Each segment is one weekly sample (its start and end dates). Samples
below the limit of detection (`<LD`) are drawn at 0, and the dashed line
is the limit of quantification (median over the year). Diflufenican is
quantified in only 15 samples out of 87, at low concentrations (at most
0.385 ng/m3), and only twice in the autumn spray window (December at
Niort and at Saint-Saturnin). Most quantifications are in spring and
summer. Diflufenican is not very volatile, and the autumn sprays are
made in cool weather on bare soil or young crops, where little of it
gets into the air: the air measures of this substance alone say little
about when it is sprayed.

The other herbicides of the same samples give a clearer picture.

``` r

q <- air[air$flag == "quantified", ]
top <- names(sort(tapply(q$concentration, q$substance, sum), decreasing = TRUE))[1:5]
q$herbicide <- factor(ifelse(q$substance %in% top, q$substance, "other herbicides"),
                      c(top, "other herbicides"))
total <- aggregate(list(concentration = q$concentration),
                   list(label = q$label, mid = q$mid, herbicide = q$herbicide), sum)

ggplot(total) + theme_minimal() +
  geom_rect(data = windows, aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
            fill = "darkorange", alpha = 0.15) +
  geom_col(aes(mid, concentration, fill = herbicide), width = 6 * 86400) +
  facet_wrap(~label, ncol = 1, scales = "free_x") +
  scale_fill_brewer(palette = "Set2", name = NULL) +
  scale_x_datetime(limits = x_months, date_labels = "%b", date_breaks = "1 month") +
  labs(x = NULL, y = "Herbicides in air (ng/m3)",
       title = paste0("All herbicides (", length(unique(air$substance)),
                      " measured), quantified values"),
       subtitle = "shaded: spray window of the emission table (19/10 - 27/12)")
```

![](core_Spray_Deposition_files/figure-html/phytatmoHerbicides-1.png)

Each bar is one weekly sample: the sum of the quantified herbicides,
split between the five that weigh most and the others. Values below the
limits are left out.

At the three sites, the highest herbicide concentrations are in November
and December, inside the spray window of the emission table. They are
mostly prosulfocarbe, with pendimethalin and triallate: herbicides of
winter cereals sprayed in autumn, after sowing, like diflufenican, and
often in the same programmes. A smaller, more diverse signal comes in
spring (S-metolachlor of maize, mecoprop of cereals). The air
measurements thus support an autumn spray window for the herbicides of
winter cereals, the window used in the emission table. They do not give
the share of the annual dose sprayed in autumn: the regional data of
Atmo Nouvelle-Aquitaine, used to build the emission table, put 63.3 % of
the annual use of diflufenican in autumn.

Only the autumn sprays are simulated here. The other 36.7 % of the
annual dose is sprayed from late March onwards, which matches the spring
quantifications above. To add it, add rows to the emission table: a plot
can emit on several dates.

[`deposition()`](https://qonfluens.github.io/spacemodR/reference/deposition.md)
does three things:

1.  for each spray date, it puts the doses of the plots sprayed that day
    on the grid, and disperses them with the kernel
    ([`compute_dispersal()`](https://qonfluens.github.io/spacemodR/reference/compute_dispersal.md),
    method `"fft"`);
2.  it adds the deposits day by day;
3.  it degrades each deposit from its own spray day: a deposit made on
    day `t0` remains `2^(-(t - t0) / DT50)` on day `t`. `dt50` is a
    number, or, as here, the name of a column of `sources`. Sources with
    different DT50 decay at their own rate (see Annex A).

Because the kernel sums to 1, the deposit is in the unit of the
emission, here kg/ha.

``` r

unique(sources$dt50_soil_days)          # days
#> [1] 92

time_deposition <- system.time(
  dep <- deposition(sources, emission, grid, kernel = k_drift, id = "plot_id",
                    dates = dates, dt50 = "dt50_soil_days")
)
dep
#> class       : SpatRaster
#> size        : 271, 271, 213  (nrow, ncol, nlyr)
#> resolution  : 20, 20  (x, y)
#> extent      : 423360, 428780, 6572560, 6577980  (xmin, xmax, ymin, ymax)
#> coord. ref. : RGF93 v1 / Lambert-93 (EPSG:2154)
#> source(s)   : memory
#> names       : 2015-10-01, 2015-10-02, 2015-10-03, 2015-10-04, 2015-10-05, 2015-10-06, ...
#> min values  :          0,          0,          0,          0,          0,          0, ...
#> max values  :          0,          0,          0,          0,          0,          0, ...
#> time (days) : 2015-10-01 to 2016-04-30 (213 steps)
time_deposition[["elapsed"]]           # seconds
#> [1] 4.885
```

`loss` (a fraction lost at each step, e.g. wash-off by rain) and `beta`
(the fraction of the dose that is deposited) are also available. They
are not used here.

``` r

dep_g_ha <- dep * 1000                  # g/ha
show <- as.Date(c("2015-10-31", "2015-11-30", "2015-12-31",
                  "2016-01-31", "2016-02-29", "2016-04-30"))
maps <- dep_g_ha[[as.character(show)]]
panel(log10(clamp(maps, lower = 1e-4, upper = 10^2.1)), range = c(-4, 2.1), nc = 3)
```

![](core_Spray_Deposition_files/figure-html/plotDeposit-1.png)

The maps are in log10(g/ha) and share the same colour scale. `terra`
leaves blank the cells outside `range`, and `log10(0)` is `-Inf`:
[`clamp()`](https://rspatial.github.io/terra/reference/clamp.html) sets
the deposits below 10^-4 g/ha (including zero) to this value, so they
get the lowest colour. The treated plots receive 12 to 111 g/ha and lose
half of it in 92 days. Around the plots the deposit drops by one to two
orders of magnitude within a few cells.

### Mass balance

We compare the mass computed by
[`deposition()`](https://qonfluens.github.io/spacemodR/reference/deposition.md)
with the expected mass: every spray (dose x plot area) decays from its
own spray day with its own DT50. The mass of the grid is the sum of the
deposit (kg/ha) times the cell area (ha), split between the cells of the
sprayed plots and the other cells.

``` r

in_sources <- !is.na(values(rasterize(vect(sources), grid, field = 1), mat = FALSE))
ha_cell <- prod(res(grid)) / 1e4
v <- values(dep)
mass <- data.frame(
  Date = dates,
  sprayed = cumsum(sapply(dates, function(d) sum(emitted$kg[emitted$Date == d]))),
  on_sprayed_plots = colSums(v[in_sources, ]) * ha_cell,
  outside = colSums(v[!in_sources, ]) * ha_cell)
mass$expected <- sapply(dates, function(d) {
  age <- as.numeric(d - sources$date_spray)
  sum(ifelse(age >= 0, area_ha * sources$dose_kg_ha * 2^(-age / sources$dt50_soil_days), 0))
})

ggplot(mass, aes(Date)) + theme_minimal() +
  geom_line(aes(y = sprayed, colour = "sprayed (cumulated)")) +
  geom_line(aes(y = expected, colour = "expected: sprayed x degradation (DT50)"), linewidth = 1.5) +
  geom_line(aes(y = on_sprayed_plots + outside, colour = "deposition(), whole grid")) +
  geom_line(aes(y = on_sprayed_plots, colour = "deposition(), on the sprayed plots")) +
  scale_colour_manual(NULL, values = c("grey75", "black", "darkorange", "steelblue")) +
  labs(y = "Diflufenican (kg)", x = NULL) +
  theme(legend.position = "bottom", legend.direction = "vertical")
```

![](core_Spray_Deposition_files/figure-html/massBalance-1.png)

``` r

last <- tail(mass, 1)
share_outside <- last$outside / (last$on_sprayed_plots + last$outside)
c(sprayed_kg = last$sprayed, expected_kg = last$expected,
  computed_kg = last$on_sprayed_plots + last$outside,
  share_outside_sprayed_plots = share_outside)
#>                  sprayed_kg                 expected_kg 
#>                40.934101514                12.318718375 
#>                 computed_kg share_outside_sprayed_plots 
#>                12.314133879                 0.001333916
```

[`deposition()`](https://qonfluens.github.io/spacemodR/reference/deposition.md)
keeps the mass: the deposit of the whole grid follows the sprayed mass
times the DT50 decay. The small gap comes from the rasterisation of the
plots: a cell belongs to a plot when its centre is in the plot, so the
rasterised area of a plot is not exactly its area, and two very small
plots (49 and 587 m², smaller than a cell) get no cell and emit nothing.
Only 0.13 % of the mass ends up outside the sprayed plots.

## Is the Rautmann curve a 90 % bound on this landscape?

The kernel is fitted so that a **single large field** gives the Rautmann
curve. On a real landscape, plots are finite, they have irregular
shapes, they are put on 20 m cells, and the drift of several plots adds
up in the cells between them. Since the Rautmann curve is a 90th
percentile, a simple check is to look at the deposit of every cell
around the sprayed plots, as a fraction of the applied dose, against its
distance to the closest sprayed plot: about 90 % of the cells or more
should be below the curve.

This is a check of the model against the curve it was fitted to, not a
validation against field measurements.

### Dispersal of a unit dose, with and without the timeframe

We use a dose of 1 on every sprayed plot, so the deposit is a fraction
of the applied dose. Two cases:

- **without the timeframe**: all the plots are sprayed at once. This is
  a worst case, where the drift of neighbouring plots always adds up. It
  is one call to
  [`compute_dispersal()`](https://qonfluens.github.io/spacemodR/reference/compute_dispersal.md);
- **with the timeframe**: each plot is sprayed on its own spray day.
  Only the plots sprayed on the same day add up.
  [`deposition()`](https://qonfluens.github.io/spacemodR/reference/deposition.md)
  without degradation gives the cumulated deposit; its increase from one
  spray day to the next is the deposit of that day.

``` r

unit <- rasterize(vect(sources), grid, field = 1, background = 0)
frac_once <- compute_dispersal(unit, method = "fft", options = list(kernel = k_drift))

spray_days <- sort(unique(emission$date))
cum_unit <- deposition(sources, transform(emission, emission = 1), grid, k_drift,
                       id = "plot_id", dates = spray_days)
frac_day <- c(cum_unit[[1]], cum_unit[[-1]] - cum_unit[[-nlyr(cum_unit)]])
names(frac_day) <- as.character(spray_days)
length(spray_days)
#> [1] 58
```

``` r

busy_day <- names(which.max(table(emission$date)))       # the day with most sprays
unit_maps <- c(frac_once, frac_day[[busy_day]])
names(unit_maps) <- c("all plots at once", paste("sprayed on", busy_day))
panel(log10(clamp(unit_maps, lower = 1e-5)), range = c(-5, 0), nc = 2)
```

![](core_Spray_Deposition_files/figure-html/unitDoseMaps-1.png)

The maps are in log10(fraction of the applied dose). The sprayed cells
keep nearly all their dose (0 in log10), and the deposit drops quickly
away from the plots.

### Deposit against the distance to the closest sprayed plot

The model releases the drift from the **rasterised** plots, so the
distance is measured from the edge of the rasterised plots, from the
centre of each cell. The first cell outside a plot is then 10 m from its
edge, but its deposit is an average over 0 to 20 m, where the curve is
steep. So we compare each cell with the Rautmann curve **averaged over
the cell width**. We keep the cells that are not sprayed (on that day)
and within 100 m of a sprayed plot; the curve is fitted on 1 to 50 m
only.

``` r

# distance (m) from each cell centre to the edge of the rasterised sprayed plots
edge_distance <- function(sprayed) {
  plots_r <- as.polygons(classify(sprayed, cbind(0, NA)))
  values(distance(rast(sprayed), plots_r), mat = FALSE)
}
# Rautmann curve averaged over a cell of width w centred at d
rautmann_cell <- function(d, w = 20) {
  du <- unique(d)
  avg <- sapply(du, function(x) integrate(rautmann, max(x - w / 2, 0), x + w / 2)$value / w)
  avg[match(d, du)]
}
cells_around <- function(deposit, sprayed) {
  d <- edge_distance(sprayed)
  keep <- values(sprayed, mat = FALSE) == 0 & d <= 100
  data.frame(d = d[keep], deposit = values(deposit, mat = FALSE)[keep])
}

check_once <- cbind(case = "all plots at once", cells_around(frac_once, unit))
check_day <- do.call(rbind, lapply(seq_along(spray_days), function(i) {
  sprayed <- rasterize(vect(sources[sources$date_spray == spray_days[i], ]), grid,
                       field = 1, background = 0)
  if (global(sprayed, "max")[1, 1] == 0) return(NULL)      # plots smaller than a cell
  cbind(case = "each spray day", cells_around(frac_day[[i]], sprayed))
}))
check <- rbind(check_once, check_day)
check$rautmann <- rautmann_cell(check$d)
check$below <- check$deposit <= check$rautmann
check$distance <- cut(check$d, c(0, 10, 20, 30, 50, 100),
                      labels = c("10", "10-20", "20-30", "30-50", "50-100"))

below <- do.call(rbind, lapply(split(check, list(check$distance, check$case), drop = TRUE),
  function(z) data.frame(case = z$case[1], distance = z$distance[1], cells = nrow(z),
                         share_below = round(mean(z$below), 3))))
rownames(below) <- NULL
below
#>                 case distance cells share_below
#> 1  all plots at once       10  3379       0.965
#> 2  all plots at once    10-20  1021       1.000
#> 3  all plots at once    20-30  2159       0.910
#> 4  all plots at once    30-50  3653       0.955
#> 5  all plots at once   50-100  9003       0.976
#> 6     each spray day       10  4764       0.998
#> 7     each spray day    10-20  1635       0.999
#> 8     each spray day    20-30  3518       0.990
#> 9     each spray day    30-50  6605       0.999
#> 10    each spray day   50-100 19723       1.000
up_to_50 <- tapply(check$below[check$d <= 50], check$case[check$d <= 50], mean)
round(up_to_50, 3)
#> all plots at once    each spray day 
#>             0.953             0.997
```

``` r

q90 <- aggregate(deposit ~ case + d, check[check$d <= 100, ],
                 function(x) quantile(x, 0.9))
curve_d <- seq(10, 100, by = 1)
ggplot(check, aes(d, deposit)) + theme_minimal() +
  geom_jitter(width = 0.8, height = 0, alpha = 0.08, size = 0.4, colour = "grey40") +
  geom_line(data = data.frame(d = curve_d, deposit = rautmann_cell(curve_d)),
            colour = "steelblue", linewidth = 1.5, alpha = 0.7) +
  geom_point(data = q90, colour = "firebrick", size = 1.2) +
  facet_wrap(~ case) +
  scale_y_log10(limits = c(1e-6, 1e-1)) +
  labs(x = "Distance from the cell centre to the closest sprayed plot (m)",
       y = "Fraction of the applied dose",
       caption = "grey: cells; red: 90th percentile of the cells at each distance; blue: Rautmann curve averaged over a 20 m cell")
```

![](core_Spray_Deposition_files/figure-html/distancePlot-1.png)

Within 50 m, 99.7 % of the cells are below the Rautmann curve when each
plot is sprayed on its own day, and 95.3 % when all the plots are
sprayed at once. What we see:

- **Each spray day.** Nearly all the cells are below the curve. The 90th
  percentile of the cells (red) is close to the curve in the first cells
  (10 to 30 m) and drops below it further away: plots are finite, so far
  from a plot a cell receives less than at the edge of a large field. On
  this landscape the curve is therefore a bound for nearly all cells,
  not only for 90 % of them.
- **All plots at once.** Cells between several sprayed plots receive the
  drift of all of them, and about 5 % of the cells are above the curve,
  mostly between 20 and 50 m. A curve for one application is no longer a
  bound when several applications add up. On real fields this happens
  when neighbouring plots are sprayed on the same day or close in time;
  [`deposition()`](https://qonfluens.github.io/spacemodR/reference/deposition.md)
  takes it into account through the spray dates.

Why “nearly all” and not “90 %”? In the field, the 90th percentile
describes the spread of the measured drift between applications (wind
speed, boom height, nozzles). The model has no such spread: every
application drifts like the fitted curve, i.e. like a 90th percentile
application. The spread of the cells above only comes from the shape,
the size and the position of the plots. So the model gives a high
estimate of the drift of every application, which is what a regulatory
curve is meant for.

The comparison depends on how the curve is read on the grid. With the
curve at the distance of the cell centre (`rautmann(d)` instead of
`rautmann_cell(d)`), the first cell (10 m) is above the curve much more
often, because a 20 m cell averages the deposit over 0 to 20 m, where
the curve is steep.

## Zoom at 1 m

The 20 m cells move the plot edges by up to 10 m and average the deposit
over the steep part of the drift curve. 1 m cells remove both effects,
but the whole landscape would have 29 million cells: too much for a
daily output (about 50 GB). For an illustration, we take a 300 m x 300 m
square with several sprayed plots, sprayed on different days. The
deposit is computed on this square plus a 50 m margin (160 000 cells,
about twice the 20 m grid), so that the drift of the plots just outside
the square is included.

``` r

zoom <- ext(427700, 428000, 6576780, 6577080)      # 300 m x 300 m, on the 20 m grid
zoom_calc <- zoom + 50                              # 50 m margin
grid_1m <- rast(zoom_calc, resolution = 1, crs = crs(grid))
zoom_sf <- st_as_sf(as.polygons(zoom_calc, crs = crs(grid)))
sources_zoom <- sources[lengths(st_intersects(sources, zoom_sf)) > 0, ]
emission_zoom <- emission[emission$plot_id %in% sources_zoom$plot_id, ]
emission_zoom
#>    plot_id       date emission
#> 23   14723 2015-11-18 0.054771
#> 26   14803 2015-12-21 0.054771
#> 33   14920 2015-11-21 0.054771
#> 34   14922 2015-11-10 0.032703
#> 35   14923 2015-11-04 0.054771
#> 47   15206 2015-10-25 0.054771
#> 59   15390 2015-10-19 0.032703
```

The kernel window does not need to cover the whole square: beyond 200 m,
the fitted `k2Dt` holds a fraction `(1 + r^2 / a^2)^(1 - b)` = 0.00048
of the dose, and `"cell"` keeps it in the source cell. The output dates
are the spray days and the dates of the maps above:
[`deposition()`](https://qonfluens.github.io/spacemodR/reference/deposition.md)
degrades the deposits by the time between two dates, so the dates do not
need to be daily.

``` r

k_1m <- compute_kernel(radius = 200, GSD = 1, size_std = 1, family = "k2Dt",
                       options = fit_drift$options, discretisation = "cell")
dates_zoom <- sort(unique(c(emission_zoom$date, show)))
time_zoom <- system.time(
  dep_1m <- deposition(sources_zoom, emission_zoom, grid_1m, kernel = k_1m, id = "plot_id",
                       dates = dates_zoom, dt50 = "dt50_soil_days")
)
time_zoom[["elapsed"]]                  # seconds
#> [1] 0.588
```

The same square on 31 December 2015, with 20 m and 1 m cells, in
log10(g/ha):

``` r

day_map <- "2015-12-31"
zoom_maps <- c(disagg(crop(dep[[day_map]], zoom), 20),     # 20 m cells, shown on the 1 m grid
               crop(dep_1m[[day_map]], zoom))
time(zoom_maps) <- NULL                 # panel() shows the names, not the dates
names(zoom_maps) <- c("20 m cells", "1 m cells")
plots_zoom <- vect(st_crop(st_geometry(plots), st_bbox(zoom_sf)))
panel(log10(clamp(zoom_maps * 1000, lower = 1e-4, upper = 10^2.1)), range = c(-4, 2.1),
      nc = 2, fun = function() lines(plots_zoom, col = "white", lwd = 0.5))
```

![](core_Spray_Deposition_files/figure-html/zoomMaps-1.png)

With 1 m cells the sprayed area follows the plot edges, and the drift
forms a thin band along the edges of the plots, a few metres wide. With
20 m cells the same drift is spread over the first 20 m cell around each
plot, and the edges are stairs.

The deposit of each spray day, with a unit dose, against the distance to
the closest plot sprayed that day, as in the previous section. Cells are
now 1 m, so the curve is compared at the distance of the cell centre. We
keep the cells of the 300 m square between 1 and 100 m from a plot: the
curve is not defined below 1 m.

``` r

zoom_days <- sort(unique(emission_zoom$date))
cum_1m <- deposition(sources_zoom, transform(emission_zoom, emission = 1), grid_1m, k_1m,
                     id = "plot_id", dates = zoom_days)
frac_1m <- c(cum_1m[[1]], cum_1m[[-1]] - cum_1m[[-nlyr(cum_1m)]])
in_zoom <- values(rasterize(as.polygons(zoom, crs = crs(grid)), grid_1m, background = 0),
                  mat = FALSE) == 1
check_1m <- do.call(rbind, lapply(seq_along(zoom_days), function(i) {
  sprayed <- rasterize(vect(sources_zoom[sources_zoom$date_spray == zoom_days[i], ]), grid_1m,
                       field = 1, background = 0)
  d <- edge_distance(sprayed)
  keep <- in_zoom & values(sprayed, mat = FALSE) == 0 & d >= 1 & d <= 100
  data.frame(d = d[keep], deposit = values(frac_1m[[i]], mat = FALSE)[keep])
}))
check_1m$below <- check_1m$deposit <= rautmann_cell(check_1m$d, w = 1)
round(mean(check_1m$below[check_1m$d <= 50]), 3)       # share below the curve, 1 to 50 m
#> [1] 0.995

q90_1m <- aggregate(deposit ~ d, transform(check_1m, d = round(d)), function(x) quantile(x, 0.9))
ggplot(check_1m, aes(d, deposit)) + theme_minimal() +
  geom_point(alpha = 0.05, size = 0.3, colour = "grey40") +
  geom_line(data = data.frame(d = 1:100, deposit = rautmann(1:100)),
            colour = "steelblue", linewidth = 1.5, alpha = 0.7) +
  geom_point(data = q90_1m, colour = "firebrick", size = 0.8) +
  scale_x_log10() + scale_y_log10(limits = c(1e-6, 1e-1)) +
  labs(x = "Distance from the cell centre to the closest sprayed plot (m)",
       y = "Fraction of the applied dose",
       caption = "1 m cells. grey: cells; red: 90th percentile at each distance; blue: Rautmann curve")
```

![](core_Spray_Deposition_files/figure-html/zoomCheck-1.png)

At 1 m, 99.5 % of the cells within 50 m are below the Rautmann curve,
and the 90th percentile of the cells follows the curve near the plots.
The conclusion of the previous section holds without the averaging over
20 m cells. Use 1 m cells to study the drift along the edges of a few
plots, and 20 m (or 5 m) cells for a whole landscape.

## Annex A: how `dt50` works, on a simple example

To see what `dt50` does without the landscape, we use a grid of `2 x 2`
cells of 10 m and two sources, each covering one cell: source A the
top-left cell, source B the bottom-right cell. With `kernel = matrix(1)`
there is no dispersal: the deposit of a cell is the emission of its
source.

Over ten days, source A emits 10 kg/ha on day 1 and source B 10 kg/ha on
day 4. A degrades with a DT50 of 2 days; B is not degraded (`NA`, same
as `Inf`).

``` r

toy_grid <- rast(ext(0, 20, 0, 20), resolution = 10)
cell_poly <- function(x, y) st_polygon(list(rbind(c(x, y), c(x + 10, y),
  c(x + 10, y + 10), c(x, y + 10), c(x, y))))
toy <- st_sf(source = c("A", "B"), dt50 = c(2, NA),
             geometry = st_sfc(cell_poly(0, 10), cell_poly(10, 0)))
toy_days <- seq(as.Date("2020-01-01"), by = "days", length.out = 10)
toy_emission <- data.frame(source = c("A", "B"), date = toy_days[c(1, 4)], emission = 10)
toy_emission
#>   source       date emission
#> 1      A 2020-01-01       10
#> 2      B 2020-01-04       10
```

We run
[`deposition()`](https://qonfluens.github.io/spacemodR/reference/deposition.md)
three times: without `dt50`, with one DT50 of 2 days for both sources,
and with the column `dt50` (one value per source). We read the top-left
cell (A) and the bottom-right cell (B).

``` r

toy_run <- function(dt50) {
  out <- deposition(toy, toy_emission, toy_grid, kernel = matrix(1), id = "source",
                    dates = toy_days, dt50 = dt50)
  v <- values(out)
  data.frame(Date = toy_days, A = v[1, ], B = v[4, ], row.names = NULL)
}
toy_res <- rbind(cbind(dt50 = "NULL (no degradation)", toy_run(NULL)),
                 cbind(dt50 = "2 (both sources)",     toy_run(2)),
                 cbind(dt50 = '"dt50" (A: 2, B: NA)',  toy_run("dt50")))
toy_res[toy_res$dt50 == '"dt50" (A: 2, B: NA)', ]
#>                    dt50       Date          A  B
#> 21 "dt50" (A: 2, B: NA) 2020-01-01 10.0000000  0
#> 22 "dt50" (A: 2, B: NA) 2020-01-02  7.0710678  0
#> 23 "dt50" (A: 2, B: NA) 2020-01-03  5.0000000  0
#> 24 "dt50" (A: 2, B: NA) 2020-01-04  3.5355339 10
#> 25 "dt50" (A: 2, B: NA) 2020-01-05  2.5000000 10
#> 26 "dt50" (A: 2, B: NA) 2020-01-06  1.7677670 10
#> 27 "dt50" (A: 2, B: NA) 2020-01-07  1.2500000 10
#> 28 "dt50" (A: 2, B: NA) 2020-01-08  0.8838835 10
#> 29 "dt50" (A: 2, B: NA) 2020-01-09  0.6250000 10
#> 30 "dt50" (A: 2, B: NA) 2020-01-10  0.4419417 10
```

``` r

toy_dep <- deposition(toy, toy_emission, toy_grid, kernel = matrix(1), id = "source",
                      dates = toy_days, dt50 = "dt50")
toy_sel <- c(1, 3, 4, 5, 7, 10)
toy_maps <- toy_dep[[toy_sel]]
names(toy_maps) <- paste("day", toy_sel, "-", format(toy_days[toy_sel], "%d %b"))
panel(toy_maps, range = c(0, 10), nc = 3)
```

![](core_Spray_Deposition_files/figure-html/toyMaps-1.png)

With the column `dt50`, the deposit of A is 10 kg/ha on its spray day
and halves every 2 days (5 on day 3, 2.5 on day 5, …), i.e.
`10 x 2^(-(t - t0) / 2)`. B stays at 0 until its spray day and then
keeps its 10 kg/ha. With `dt50 = 2` for both sources, B also halves
every 2 days, but only from day 4: the degradation of each deposit
starts on its own deposition day, not at the start of the timeline.

``` r

toy_long <- rbind(data.frame(toy_res[, c("dt50", "Date")], source = "A", deposit = toy_res$A),
                  data.frame(toy_res[, c("dt50", "Date")], source = "B", deposit = toy_res$B))
ggplot(toy_long, aes(Date, deposit, colour = source)) + theme_minimal() +
  geom_line() + geom_point() +
  facet_wrap(~ dt50) +
  labs(y = "Deposit (kg/ha)", x = NULL)
```

![](core_Spray_Deposition_files/figure-html/toyPlot-1.png)

## Annex B: comparing dispersal kernels

### Field-edge deposit of a kernel

For a kernel `k(r)` whose integral over the plane is 1, the deposit at a
distance `d` from the edge of a large field (a half-plane) is the mass
of the kernel beyond a line at distance `d`,

`D(d) = integral of k(r) 2 r arccos(d / r) dr`, for `r` from `d` to
infinity,

computed by
[`kernel_edge()`](https://qonfluens.github.io/spacemodR/reference/kernel_edge.md).

### The geometric kernel

Far from the edge, the `D(d)` of the `geometric` kernel decreases as
`d^(a + 2)`, so `a = -2.98` gives the Rautmann slope.

``` r

a_kernel <- -2.98
d <- 10^seq(0, log10(50), length.out = 40)                  # 1 to 50 m
d_tab <- c(1, 3, 5, 10, 20, 50)
data.frame(d_m = d_tab,
           geometric = kernel_edge(d_tab, "geometric", list(a = a_kernel)),
           rautmann  = rautmann(d_tab),
           ratio     = kernel_edge(d_tab, "geometric", list(a = a_kernel)) / rautmann(d_tab))
#>   d_m  geometric     rautmann    ratio
#> 1   1 0.29109701 0.0275930000 10.54967
#> 2   3 0.15558586 0.0094247482 16.50822
#> 3   5 0.10626770 0.0057193418 18.58041
#> 4  10 0.05950474 0.0029040154 20.49050
#> 5  20 0.03182353 0.0014745238 21.58224
#> 6  50 0.01340523 0.0006019301 22.27041
```

The slope is right but the level is not: from about 10 m on, the
field-edge deposit of the `geometric` kernel is about 20 times the
Rautmann deposit.

### Which kernel mimics the Rautmann curve best?

We fit the kernel families of
[`compute_kernel()`](https://qonfluens.github.io/spacemodR/reference/compute_kernel.md)
with
[`fit_kernel()`](https://qonfluens.github.io/spacemodR/reference/fit_kernel.md).
`rmse_log10` is the typical error in log10: 0.1 is a factor 1.26, 0.3 a
factor 2.

``` r

candidates <- c("geometric", "negExponential", "gaussian", "weibull", "invPowerLaw", "k2Dt")
fits <- lapply(candidates, fit_kernel)
names(fits) <- candidates
data.frame(kernel     = candidates,
           parameters = sapply(fits, function(f) paste(names(f$options),
                                 signif(unlist(f$options), 3), sep = " = ", collapse = ", ")),
           rmse_log10 = signif(sapply(fits, `[[`, "rmse_log10"), 2),
           error_factor = signif(10^sapply(fits, `[[`, "rmse_log10"), 3),
           row.names = NULL)
#>           kernel           parameters rmse_log10 error_factor
#> 1      geometric            a = -4.15    0.45000         2.84
#> 2 negExponential             a = 4.46    1.30000        20.50
#> 3       gaussian            sd = 12.7    1.60000        36.90
#> 4        weibull    a = 11, b = 0.618    0.20000         1.59
#> 5    invPowerLaw a = 0.0433, b = 2.99    0.00300         1.01
#> 6           k2Dt a = 0.0816, b = 1.49    0.00019         1.00
```

``` r

fit_curves <- rbind(
  do.call(rbind, lapply(candidates, function(k)
    data.frame(d = d, value = kernel_edge(d, k, fits[[k]]$options), kernel = k))),
  data.frame(d = d, value = kernel_edge(d, "geometric", list(a = a_kernel)),
             kernel = "geometric, a = -2.98"))
ggplot(fit_curves, aes(d, value)) + theme_minimal() +
  geom_line(data = data.frame(d = d, value = rautmann(d)), colour = "steelblue",
            linewidth = 2.5, alpha = 0.5) +
  geom_line(aes(colour = kernel), linewidth = 0.8) +
  scale_x_log10() + scale_y_log10() +
  labs(x = "Distance to the field edge (m)", y = "Fraction of the applied dose",
       colour = "fitted kernel",
       caption = "thick blue line: Rautmann curve (arable, 1 application, 90th percentile)")
```

![](core_Spray_Deposition_files/figure-html/kernelFitPlot-1.png)

Kernels with a light tail (`negExponential`, `gaussian`) cannot follow a
power law over 1 to 50 m. The two power-law kernels with a distance
scale fit it almost exactly: `invPowerLaw` (`(1 + r/a)^(-b)`) and, best,
`k2Dt`, the kernel used in this article.

### On a simple raster

We use a single 250 m x 250 m field in the middle of a 1 km square, with
15.6 m cells (close to the 20 m of this article) and 3.9 m cells. The
field edges fall on cell edges for both cell sizes, so the rasterised
field is exactly the field. The field is rasterised with value 1 and
dispersed with
[`compute_dispersal()`](https://qonfluens.github.io/spacemodR/reference/compute_dispersal.md):
each cell gets the deposit as a fraction of the applied dose. We compare
three kernels: `geometric` and `k2Dt` with `discretisation = "point"`
(the kernel is evaluated at the cell centres and rescaled to sum to 1),
and `k2Dt` with `discretisation = "cell"`.

``` r

toy_frame <- st_sf(geometry = st_sfc(st_polygon(list(rbind(
  c(0, 0), c(1000, 0), c(1000, 1000), c(0, 1000), c(0, 0))))), crs = 2154)
toy_field <- st_sf(id = 1, geometry = st_sfc(st_polygon(list(rbind(
  c(375, 375), c(625, 375), c(625, 625), c(375, 625), c(375, 375))))), crs = 2154)

runs <- expand.grid(res = c(1000 / 2^6, 1000 / 2^8),
                    model = c("geometric, point", "k2Dt, point", "k2Dt, cell"),
                    stringsAsFactors = FALSE)
toy_kernel <- lapply(seq_len(nrow(runs)), function(i) {
  g <- soil_grid(toy_frame, res = runs$res[i], margin = 0)
  field <- rasterize(vect(toy_field), g, field = 1, background = 0)
  geometric <- runs$model[i] == "geometric, point"
  k <- compute_kernel(radius = 500, GSD = runs$res[i], size_std = 1,
                      family = if (geometric) "geometric" else "k2Dt",
                      options = if (geometric) list(a = a_kernel) else fits$k2Dt$options,
                      discretisation = if (runs$model[i] == "k2Dt, cell") "cell" else "point")
  compute_dispersal(field, method = "fft", options = list(kernel = k))
})
runs$cells <- paste0(signif(runs$res, 2), " m cells")

coarse <- which(runs$res == 1000 / 2^6)
kernel_maps <- rast(toy_kernel[coarse])
names(kernel_maps) <- runs$model[coarse]
panel(log10(clamp(kernel_maps, lower = 1e-4)), range = c(-4, 0.1), nc = 3,
      fun = function() lines(vect(toy_field)))
```

![](core_Spray_Deposition_files/figure-html/kernel2D-1.png)

The maps (15.6 m cells) are in log10(fraction of the applied dose), cut
at -4. The share of the deposit that stays in the field, and a transect
from the east edge of the field:

``` r

runs$share_in_field <- sapply(toy_kernel, function(r) {
  xy <- xyFromCell(r, 1:ncell(r))
  inside <- xy[, 1] > 375 & xy[, 1] < 625 & xy[, 2] > 375 & xy[, 2] < 625
  round(sum(values(r)[inside]) / sum(values(r)), 4)
})
runs[, c("model", "cells", "share_in_field")]
#>              model       cells share_in_field
#> 1 geometric, point  16 m cells         0.9996
#> 2 geometric, point 3.9 m cells         0.9921
#> 3      k2Dt, point  16 m cells         1.0000
#> 4      k2Dt, point 3.9 m cells         1.0000
#> 5       k2Dt, cell  16 m cells         0.9983
#> 6       k2Dt, cell 3.9 m cells         0.9977

transect <- do.call(rbind, lapply(seq_len(nrow(runs)), function(i) {
  r <- toy_kernel[[i]]
  xy <- xyFromCell(r, 1:ncell(r))
  row <- abs(xy[, 2] - (500 + res(r)[2] / 2)) < 1e-6 & xy[, 1] > 625
  data.frame(d = xy[row, 1] - 625, value = values(r)[row],
             model = runs$model[i], cells = runs$cells[i])
}))
transect <- transect[transect$d <= 50 & transect$value > 0, ]
ggplot(transect, aes(d, value, colour = model)) + theme_minimal() +
  geom_line(data = data.frame(d = d, value = rautmann(d)), aes(d, value), inherit.aes = FALSE,
            colour = "steelblue", linewidth = 2.5, alpha = 0.5) +
  geom_line(linewidth = 0.8) + geom_point(size = 1) +
  facet_wrap(~ cells) +
  scale_x_log10() + scale_y_log10() +
  scale_colour_manual(NULL, values = c("geometric, point" = "darkorange",
                                       "k2Dt, point" = "grey50",
                                       "k2Dt, cell" = "firebrick")) +
  labs(x = "Distance to the field edge (m)", y = "Fraction of the applied dose",
       caption = "thick blue line: Rautmann curve") +
  theme(legend.position = "bottom")
```

![](core_Spray_Deposition_files/figure-html/kernelTransect-1.png)

With the `"point"` discretisation, the kernel is sampled at its peak in
the cell of the source, and the result depends on how sharp this peak
is. The fitted `k2Dt` (8 cm wide) keeps all the dose in the field, and
its transect is two to three orders of magnitude below the Rautmann
curve. The `geometric` kernel is below the curve near the edge with 15.6
m cells, and 2 to 4 times above it with 3.9 m cells. In both cases the
result depends on the cell size.

With `"cell"`, `k2Dt` keeps more than 99.7 % of the dose in the field,
and its transect follows the Rautmann curve for both cell sizes. It is
only a little below the curve far from the edge, because the field is
finite (250 m, while Rautmann and `D(d)` assume a large field).

This works because the field edges fall on cell edges. On a real
landscape they do not: a cell belongs to a plot when its centre is in
the plot, so the edge of the rasterised plot moves by up to half a cell
(10 m with 20 m cells), inwards or outwards. Smaller cells (e.g. 5 m)
reduce this error, at about 16 times the computing time and memory.

Unlike briskaR, the window of
[`compute_kernel()`](https://qonfluens.github.io/spacemodR/reference/compute_kernel.md)
is centred on the source (it has a node at the zero distance). The
`"cell"` results are close to the briskaR vignette, but the `"point"`
results are very different: the briskaR grid misses the peak and puts
too much mass in the tail, the spacemodR grid samples the peak and puts
too little.

### The geometric kernel on the landscape

For comparison with the briskaR vignette, the deposition on the
landscape with the `geometric` kernel and `discretisation = "point"`:

``` r

k_geom <- compute_kernel(radius = 2700, GSD = 20, size_std = 1,
                         family = "geometric", options = list(a = a_kernel))
dep_geom <- deposition(sources, emission, grid, kernel = k_geom, id = "plot_id",
                       dates = dates, dt50 = "dt50_soil_days")
v_end <- values(dep_geom[[nlyr(dep_geom)]], mat = FALSE)
c(share_outside_k2Dt_cell = share_outside,
  share_outside_geometric_point = sum(v_end[!in_sources]) / sum(v_end))
#>       share_outside_k2Dt_cell share_outside_geometric_point 
#>                  0.0013339156                  0.0002060938
```

With this kernel, about six times less mass leaves the sprayed plots
than with the fitted `k2Dt`, because the source cell takes the peak of
the kernel.

## References

- FOCUS (2001). FOCUS Surface Water Scenarios in the EU Evaluation
  Process under 91/414/EEC. SANCO/4802/2001-rev.2, Appendix B.
- Lewis KA, Tzilivakis J, Warner DJ, Green A (2016). An international
  database for pesticide risk assessment and management. Human and
  Ecological Risk Assessment 22(4), 1050-1064.
- Rautmann D, Streloke M, Winkler R (2001). New basic drift values in
  the authorisation procedure for plant protection products.
  Mitteilungen aus der Biologischen Bundesanstalt für Land- und
  Forstwirtschaft 383, 133-141.
