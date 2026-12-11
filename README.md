
[![Project Status:
Active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![R-CMD-check](https://github.com/denabel/gxc/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/denabel/gxc/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/denabel/gxc/graph/badge.svg)](https://app.codecov.io/gh/denabel/gxc)
[![License](https://img.shields.io/github/license/denabel/gxc)](https://github.com/denabel/gxc/blob/main/LICENSE.md)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.15041278.svg)](https://doi.org/10.5281/zenodo.15041278)

# gxc: Easy access to Earth observation data 🌍

<img src="man/figures/logo.png" align="right" height="160" alt="gxc logo"/>

> **This is a major new version of `gxc`.** The linking interface has
> been substantially redesigned: output columns are renamed (`.linked` →
> `.study`, `.deviation` → `.result`), DWD data is now supported without
> an API key, and a new set of arguments (`baseline_fun`, `study_fun`,
> `stat_wrangling`, `prefix`, `months`) gives fine-grained control over
> how indicators are summarised and compared. Daily ERA5 files cached by
> earlier versions are not reused and will be downloaded again. See
> [NEWS.md](NEWS.md) for the full changelog.

> **⚡ Faster ERA5-Land downloads (experimental).** Requests to the
> Copernicus Climate Data Store (CDS) pass through a shared queue, where
> a single request can wait up to an hour or more before it is
> processed. Long baselines can therefore take hours. For daily
> ERA5-Land data, the new experimental catalogue
> `"arco-era5-land-daily"` reads directly from ECMWF’s Analysis Ready
> Cloud Optimised (ARCO) store and computes the daily statistics
> locally, **without any queue**. In our tests, linking 100 points with
> a 30-day window and a two-year baseline took 1.6 minutes instead of
> almost an hour, with values identical to the CDS catalogue. If you
> work with ERA5-Land daily data, we recommend giving it a try:
>
> ``` r
> install.packages(c("curl", "blosc", "jsonlite"))
>
> gxc::link_daily(
>   survey,
>   indicator = "2m_temperature",
>   catalogue = "arco-era5-land-daily",
>   time_span = 30,
>   baseline  = c("1991", "2020")
> )
> ```
>
> Currently available: `2m_temperature` and `total_precipitation` (use
> `statistic = "daily_sum"` for daily totals). The catalogue uses your
> regular CDS API key. As an experimental feature, its interface and
> caching may still change, and the most recent few days are not yet
> available. See `vignette("arco", package = "gxc")`.

`gxc` links social science data, such as geocoded survey responses, to
weather and climate data. For each observation, it extracts the value of
an indicator at the observation’s location and date, optionally averaged
over an area around it and compared with a historical baseline.

- Data from Copernicus **ERA5** and **ERA5-Land** (worldwide) and the
  **German Weather Service (DWD)** (Germany, 1 km)
- Daily and monthly indicators, e.g. temperature, precipitation, wind,
  snow, soil moisture and radiation
- Flexible time windows and baselines: anomalies, z-scores, counts of
  hot or dry days
- Works with points, polygons and rasters (`sf` and `terra`)

## Installation

``` r
# install.packages("pak")
pak::pak("denabel/gxc")
```

## Data access

- **DWD** data need no registration.
- **ERA5** data need a free account at the [Copernicus Climate Data
  Store](https://cds.climate.copernicus.eu/). Store your API key once
  with `set_api_key("ecmwfr")`.

## Example

Imagine a survey with interviews across Germany in July and August 2019.
How warm was it at each respondent’s location on the day of the
interview?

``` r
library(gxc)
library(sf)

survey <- 
  data.frame(
    id   = 1:200,
    lon  = runif(200, 6.5, 14.5),
    lat  = runif(200, 47.8, 54.5),
    date = as.Date("2019-07-01") + sample(0:61, 200, replace = TRUE)
  ) |> 
  sf::st_as_sf(coords = c("lon", "lat"), crs = 4326)

survey
#> Simple feature collection with 200 features and 2 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: 6.512952 ymin: 47.90115 xmax: 14.49276 ymax: 54.46202
#> Geodetic CRS:  WGS 84
#> First 10 features:
#>    id       date                  geometry
#> 1   1 2019-08-20 POINT (14.00455 52.33371)
#> 2   2 2019-08-03 POINT (14.22813 48.21127)
#> 3   3 2019-08-07 POINT (8.630247 53.22258)
#> 4   4 2019-08-26  POINT (14.34768 47.9424)
#> 5   5 2019-07-01 POINT (9.468912 50.27793)
#> 6   6 2019-07-14 POINT (10.05314 53.39417)
#> 7   7 2019-08-15 POINT (14.08121 48.60492)
#> 8   8 2019-07-27  POINT (7.165226 52.4587)
#> 9   9 2019-08-24 POINT (10.97426 48.81143)
#> 10 10 2019-07-19 POINT (10.55385 53.74303)

result <- 
  gxc::link_daily(
    survey,
    indicator = "air_temperature_mean",
    catalogue = "dwd-hyras-daily"
  )

result
#> Simple feature collection with 200 features and 18 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: 6.512952 ymin: 47.90115 xmax: 14.49276 ymax: 54.46202
#> Geodetic CRS:  WGS 84
#> # A tibble: 200 × 19
#>       id date       .study .baseline .result .indicator        .unit .resolution
#>    <int> <date>      <dbl>     <dbl>   <dbl> <chr>             <chr> <chr>      
#>  1     1 2019-08-20   19          NA      NA air_temperature_… degC  1 km x 1 km
#>  2     2 2019-08-03   NA          NA      NA air_temperature_… degC  1 km x 1 km
#>  3     3 2019-08-07   17.8        NA      NA air_temperature_… degC  1 km x 1 km
#>  4     4 2019-08-26   NA          NA      NA air_temperature_… degC  1 km x 1 km
#>  5     5 2019-07-01   21.3        NA      NA air_temperature_… degC  1 km x 1 km
#>  6     6 2019-07-14   14.6        NA      NA air_temperature_… degC  1 km x 1 km
#>  7     7 2019-08-15   NA          NA      NA air_temperature_… degC  1 km x 1 km
#>  8     8 2019-07-27   25.5        NA      NA air_temperature_… degC  1 km x 1 km
#>  9     9 2019-08-24   19.8        NA      NA air_temperature_… degC  1 km x 1 km
#> 10    10 2019-07-19   18.6        NA      NA air_temperature_… degC  1 km x 1 km
#> # ℹ 190 more rows
#> # ℹ 11 more variables: .time_unit <chr>, .result_unit <chr>, .study_fun <chr>,
#> #   .baseline_fun <chr>, .baseline_years <chr>, .time_span <dbl>,
#> #   .time_lag <dbl>, .buffer <dbl>, .downsample_factor <dbl>, .source <chr>,
#> #   geometry <POINT [°]>
```

`.study` holds the linked value, `.unit` its unit. Locations outside
Germany get no value, as the DWD data cover Germany only. Further
columns document the settings and the data source.

``` r
library(ggplot2)

ggplot(result[!is.na(result$.study), ]) +
  geom_sf(aes(colour = .study)) +
  scale_colour_viridis_c() +
  theme_void() +
  labs(
    colour = "Mean temperature (°C)",
    title  = "Daily mean temperature on the interview day"
  )
```

<img src="man/figures/README-example-map-1.png" alt="Map of survey locations in Germany coloured by daily mean temperature on the interview day" width="100%" />

The same call works worldwide with ERA5-Land, for example comparing the
30 days before each interview with the same days in 1961 to 1990:

``` r
gxc::link_daily(
  survey,
  indicator = "2m_temperature",
  catalogue = "arco-era5-land-daily",
  time_span = 30,
  baseline  = c("1991", "2020")
)
```

## Learn more

| Vignette | Content |
|----|----|
| `vignette("gxc")` | Getting started |
| `vignette("choosing-data")` | Which indicator and catalogue to use |
| `vignette("time-windows-and-baselines")` | Time windows, baselines, anomalies and counts |
| `vignette("era5")` | ERA5 and ERA5-Land via the Climate Data Store |
| `vignette("arco")` | Fast ERA5-Land access without queue (experimental) |
| `vignette("dwd")` | Data of the German Weather Service |
| `vignette("large-datasets")` | Caching, parallel processing and speed |

Tutorials and case studies are available in our [online
compendium](https://denabel.github.io/gxc_pages/).

## Citation

    Abel D, Jünger S, Lieth J (2026). _gxc: Easy Access to Earth
    Observation Data_. R package version 1.0.0,
    <https://github.com/denabel/gxc>.

## Contributing and contact

Contributions are welcome; please see the [contribution
guide](CONTRIBUTING.md) and the [code of conduct](CODE_OF_CONDUCT.md).
For bugs and questions, open an
[issue](https://github.com/denabel/gxc/issues) or contact Dennis Abel
(<dennis.abel@gesis.org>), Stefan Jünger (<stefan.juenger@gesis.org>) or
Jonas Lieth (<jonas.lieth@gesis.org>).

## Data and licences

Use of ERA5 data requires an account with the [European Centre for
Medium-Range Weather Forecasts](https://www.ecmwf.int/) and is subject
to the terms of use of the [Copernicus Climate Data
Store](https://cds.climate.copernicus.eu/). DWD data are provided under
the
[GeoNutzV](https://www.dwd.de/DE/service/copyright/copyright_node.html)
open data licence. Each result contains a `.source` column with the
citation of the dataset used.
