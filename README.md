
<!-- README.md is generated from README.Rmd. Please edit that file -->

# duckspatial <a href="https://cidree.github.io/duckspatial/"><img src="man/figures/logo.png" alt="duckspatial website" align="right" height="138"/></a>

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/duckspatial)](https://CRAN.R-project.org/package=duckspatial)
[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![Codecov test
coverage](https://codecov.io/gh/Cidree/duckspatial/graph/badge.svg)](https://app.codecov.io/gh/Cidree/duckspatial)
[![License: GPL
v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](https://cran.r-project.org/web/licenses/GPL-3)
[![Project Status: Active – The project has reached a stable, usable
state and is being actively
developed.](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![Last Month
Downloads](https://cranlogs.r-pkg.org/badges/last-month/duckspatial?color=green)](https://CRAN.R-project.org/package=duckspatial)
[![Total
Downloads](https://cranlogs.r-pkg.org/badges/grand-total/duckspatial?color=green)](https://CRAN.R-project.org/package=duckspatial)
[![check](https://github.com/Cidree/duckspatial/workflows/check/badge.svg)](https://github.com/Cidree/duckspatial/actions)

<!-- badges: end -->

**{duckspatial}** provides fast, memory-efficient functions for
analysing and manipulating large spatial vector datasets in R. It
bridges [DuckDB’s spatial
extension](https://duckdb.org/docs/stable/core_extensions/spatial/functions)
with R’s spatial ecosystem — in particular **{sf}** — so you can
leverage DuckDB’s analytical power without leaving your familiar R
workflow.

### How it works

{duckspatial} works with `duckspatial_df` objects: lazy spatial tables
that behave like a `tibble` with a geometry column, but whose data stays
**outside R’s memory**, in DuckDB.

- `ddbs_open_dataset()` opens a file without loading it into R, and
  `as_duckspatial_df()` converts an `sf` object.
- `ddbs_*()` functions run in DuckDB and store their result there as a
  temporary table. `dplyr` verbs are translated to SQL and run only when
  the result is needed.
- `ddbs_collect()` brings the result into R as an `sf` object.

All this happens in a default DuckDB connection that {duckspatial}
creates for you. You can also use your own connection, for example to
work with a persistent database. The coordinate reference system is
stored with the geometry and carried through every operation.

### Naming conventions

Spatial functions start with `ddbs_` (*DuckDB Spatial*). Where an
**{sf}** equivalent exists, the name mirrors it: `sf::st_buffer()` is
`ddbs_buffer()`.

## Installation

Install the stable release from CRAN:

``` r
# install.packages("pak")
pak::pak("duckspatial")
```

Install the development version from GitHub:

``` r
pak::pak("Cidree/duckspatial")
```

## Example

``` r
library(duckspatial)
library(dplyr)

# Open a file without loading it into R
countries <- ddbs_open_dataset(
  system.file("spatial/countries.geojson", package = "duckspatial")
)

# Filter and measure inside DuckDB, then collect the result as sf
countries |>
  filter(CNTR_ID %in% c("PT", "ES", "FR", "IT")) |>
  ddbs_area() |>
  mutate(area_km2 = area / 1e6) |>
  select(NAME_ENGL, area_km2) |>
  ddbs_collect()
#> Simple feature collection with 4 features and 2 fields
#> Geometry type: POLYGON
#> Dimension:     XY
#> Bounding box:  xmin: -9.48699 ymin: 36.0227 xmax: 18.49693 ymax: 51.08938
#> Geodetic CRS:  WGS 84
#> # A tibble: 4 × 3
#>   NAME_ENGL area_km2                                                        geom
#> * <chr>        <dbl>                                               <POLYGON [°]>
#> 1 Spain      493513. ((-1.78598 43.35048, -1.7289 43.29609, -1.38927 43.25812, …
#> 2 France     540321. ((2.54601 51.08938, 2.57769 51.00052, 2.60704 50.91269, 2.…
#> 3 Italy      251664. ((13.71419 46.5227, 13.68403 46.43747, 13.40087 46.31373, …
#> 4 Portugal    89260. ((-7.40192 37.17483, -7.8877 36.97288, -8.17413 37.07981, …
```

## Main features

- **Read and write** GeoParquet, GeoPackage, GeoJSON, Shapefile and
  other GDAL formats, with spatial filters applied while reading:
  `ddbs_open_dataset()`, `ddbs_write_dataset()`
- **Join and filter** by spatial relationship: `ddbs_join()`,
  `ddbs_filter()`, `ddbs_intersects()`
- **Process geometries**: `ddbs_buffer()`, `ddbs_union()`,
  `ddbs_simplify()`, `ddbs_make_valid()`
- **Measure**: `ddbs_area()`, `ddbs_length()`, `ddbs_distance()`
- **Analyse**: clustering with `ddbs_cluster_dbscan()` and
  `ddbs_cluster_kmeans()`, grids with `ddbs_make_grid()`, areal
  interpolation with `ddbs_interpolate_aw()`
- **Speed up repeated queries** on large tables with R-tree indexes and
  Hilbert sorting: `ddbs_create_index()`, `ddbs_write_table()`
- **Create vector tiles** for web maps: `ddbs_write_mbtiles()`

See the [function
reference](https://cidree.github.io/duckspatial/reference/index.html)
for the full list.

## Core idea: flexible spatial workflows

A central design principle of {duckspatial} is that the same spatial
operation can be used in different ways depending on how your data is
stored and how you want to manage memory and performance.

Most functions support four complementary input/output combinations:

| Input                   | Output                  |
|-------------------------|-------------------------|
| `duckspatial_df` / `sf` | `duckspatial_df` / `sf` |
| `duckspatial_df` / `sf` | DuckDB table            |
| DuckDB table            | `duckspatial_df` / `sf` |
| DuckDB table            | DuckDB table            |

This means you can keep data inside DuckDB for as long as possible,
pulling results into R only when you need them. See the [Get Started
vignette](https://Cidree.github.io/duckspatial/articles/duckspatial.html)
for worked examples of each workflow.

Functions return a `duckspatial_df` by default. Use `mode = "sf"` in a
call, or `ddbs_options(mode = "sf")` for the whole session, to get `sf`
objects, and `name` to write the result to a DuckDB table.

## Performance

| Operation           | duckspatial (s) | sf (s) | Speed-up |
|:--------------------|----------------:|-------:|---------:|
| `ddbs_join()`       |             2.1 |   74.7 |      36x |
| `ddbs_filter()`     |             4.6 |   94.6 |      20x |
| `ddbs_union_agg()`  |            15.8 |   81.6 |       5x |
| `ddbs_intersects()` |             4.4 |   98.5 |      22x |

Median times for 3 million points, starting from `sf` objects. The
{duckspatial} times include moving the data into DuckDB, but not
converting the result back to `sf`. See the [benchmark
article](https://cidree.github.io/duckspatial/articles/benchmark.html)
for the method and more operations.

## Learn more

- [Getting
  started](https://cidree.github.io/duckspatial/articles/duckspatial.html)
- [Reading and writing large
  data](https://cidree.github.io/duckspatial/articles/io_large_data.html)
- [Using duckspatial with
  dplyr](https://cidree.github.io/duckspatial/articles/dplyr_integration.html)
- [Geometry processing and
  measurements](https://cidree.github.io/duckspatial/articles/geometry_ops.html)
- [Spatial joins, filters and
  predicates](https://cidree.github.io/duckspatial/articles/spatial_joins.html)
- [Areal
  interpolation](https://cidree.github.io/duckspatial/articles/aw_interpolation.html)
- [Spatial
  clustering](https://cidree.github.io/duckspatial/articles/clustering.html)

## Extending duckspatial

Other packages can build on {duckspatial} through its documented
developer API. See [Extending
duckspatial](https://cidree.github.io/duckspatial/articles/extending-duckspatial.html).

## Contributing

Bug reports, feature requests, and pull requests are very welcome!

- [Raise an issue](https://github.com/Cidree/duckspatial/issues)
- [Open a pull request](https://github.com/Cidree/duckspatial/pulls)
