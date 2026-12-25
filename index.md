# duckspatial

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

- [`ddbs_open_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_open_dataset.md)
  opens a file without loading it into R, and
  [`as_duckspatial_df()`](https://cidree.github.io/duckspatial/reference/as_duckspatial_df.md)
  converts an `sf` object.
- `ddbs_*()` functions run in DuckDB and store their result there as a
  temporary table. `dplyr` verbs are translated to SQL and run only when
  the result is needed.
- [`ddbs_collect()`](https://cidree.github.io/duckspatial/reference/ddbs_collect.md)
  brings the result into R as an `sf` object.

All this happens in a default DuckDB connection that {duckspatial}
creates for you. You can also use your own connection, for example to
work with a persistent database. The coordinate reference system is
stored with the geometry and carried through every operation.

### Naming conventions

Spatial functions start with `ddbs_` (*DuckDB Spatial*). Where an
**{sf}** equivalent exists, the name mirrors it:
[`sf::st_buffer()`](https://r-spatial.github.io/sf/reference/geos_unary.html)
is
[`ddbs_buffer()`](https://cidree.github.io/duckspatial/reference/ddbs_buffer.md).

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
  [`ddbs_open_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_open_dataset.md),
  [`ddbs_write_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_write_dataset.md)
- **Join and filter** by spatial relationship:
  [`ddbs_join()`](https://cidree.github.io/duckspatial/reference/ddbs_join.md),
  [`ddbs_filter()`](https://cidree.github.io/duckspatial/reference/ddbs_filter.md),
  [`ddbs_intersects()`](https://cidree.github.io/duckspatial/reference/ddbs_predicate.md)
- **Process geometries**:
  [`ddbs_buffer()`](https://cidree.github.io/duckspatial/reference/ddbs_buffer.md),
  [`ddbs_union()`](https://cidree.github.io/duckspatial/reference/ddbs_union_funs.md),
  [`ddbs_simplify()`](https://cidree.github.io/duckspatial/reference/ddbs_simplify.md),
  [`ddbs_make_valid()`](https://cidree.github.io/duckspatial/reference/ddbs_make_valid.md)
- **Measure**:
  [`ddbs_area()`](https://cidree.github.io/duckspatial/reference/ddbs_measure_funs.md),
  [`ddbs_length()`](https://cidree.github.io/duckspatial/reference/ddbs_measure_funs.md),
  [`ddbs_distance()`](https://cidree.github.io/duckspatial/reference/ddbs_measure_funs.md)
- **Analyse**: clustering with
  [`ddbs_cluster_dbscan()`](https://cidree.github.io/duckspatial/reference/ddbs_cluster_funs.md)
  and
  [`ddbs_cluster_kmeans()`](https://cidree.github.io/duckspatial/reference/ddbs_cluster_funs.md),
  grids with
  [`ddbs_make_grid()`](https://cidree.github.io/duckspatial/reference/ddbs_make_grid.md),
  areal interpolation with
  [`ddbs_interpolate_aw()`](https://cidree.github.io/duckspatial/reference/ddbs_interpolate_aw.md)
- **Speed up repeated queries** on large tables with R-tree indexes and
  Hilbert sorting:
  [`ddbs_create_index()`](https://cidree.github.io/duckspatial/reference/ddbs_create_index.md),
  [`ddbs_write_table()`](https://cidree.github.io/duckspatial/reference/ddbs_write_table.md)
- **Create vector tiles** for web maps:
  [`ddbs_write_mbtiles()`](https://cidree.github.io/duckspatial/reference/ddbs_write_mbtiles.md)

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

| Operation | duckspatial (s) | sf (s) | Speed-up |
|:---|---:|---:|---:|
| [`ddbs_join()`](https://cidree.github.io/duckspatial/reference/ddbs_join.md) | 2.1 | 74.7 | 36x |
| [`ddbs_filter()`](https://cidree.github.io/duckspatial/reference/ddbs_filter.md) | 4.6 | 94.6 | 20x |
| [`ddbs_union_agg()`](https://cidree.github.io/duckspatial/reference/ddbs_union_funs.md) | 15.8 | 81.6 | 5x |
| [`ddbs_intersects()`](https://cidree.github.io/duckspatial/reference/ddbs_predicate.md) | 4.4 | 98.5 | 22x |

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
