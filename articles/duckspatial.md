# Getting started

## Getting started

**{duckspatial}** provides fast, memory-efficient functions for
analysing and manipulating large spatial vector datasets in R. It
bridges [DuckDB’s spatial
extension](https://duckdb.org/docs/stable/core_extensions/spatial/functions)
with R’s spatial ecosystem — in particular **{sf}** — so you can
leverage DuckDB’s analytical power without leaving your familiar R
workflow.

Let’s start by loading the packages we need:

``` r

library(duckdb)
library(duckspatial)
library(dplyr)
library(sf)
```

## Installation

Install the stable release from CRAN:

``` r

# install.packages("pak")
pak::pak("duckspatial")
```

Install the latest GitHub version (more features, fewer accumulated
bugs):

``` r

pak::pak("Cidree/duckspatial")
```

Install the development version (may be unstable):

``` r

pak::pak("Cidree/duckspatial@dev")
```

## Reading data

{duckspatial} is built around the `duckspatial_df` S3 class: a
lazy-table-like object that holds a geometry column alongside its
geospatial properties, but keeps the data **outside R’s memory** until
you explicitly ask for it.

If you have a local file (a GeoPackage, a Shapefile, a GeoJSON, etc.)
you can open it lazily with
[`ddbs_open_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_open_dataset.md):

``` r

countries_ddbs <- ddbs_open_dataset(
  system.file(
    "spatial/countries.geojson",
    package = "duckspatial"
  )
)
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/RtmpBvn8VP/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.

print(countries_ddbs)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geom 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: -178.91 ymin: -89.9 xmax: 180 ymax: 83.652 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 8
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>    OGC_FID CNTR_ID NAME_ENGL          ISO3_CODE CNTR_NAME FID   date       geom 
#>      <dbl> <chr>   <chr>              <chr>     <chr>     <chr> <date>     <wk_>
#>  1       0 AR      Argentina          ARG       Argentina AR    2021-01-01 <POL…
#>  2       1 AS      American Samoa     ASM       American… AS    2021-01-01 <POL…
#>  3       2 AT      Austria            AUT       Österrei… AT    2021-01-01 <POL…
#>  4       3 AQ      Antarctica         ATA       Antarcti… AQ    2021-01-01 <POL…
#>  5       4 AD      Andorra            AND       Andorra   AD    2021-01-01 <POL…
#>  6       5 AE      United Arab Emira… ARE       ????????… AE    2021-01-01 <POL…
#>  7       6 AF      Afghanistan        AFG       ????????… AF    2021-01-01 <POL…
#>  8       7 AG      Antigua and Barbu… ATG       Antigua … AG    2021-01-01 <POL…
#>  9       8 AI      Anguilla           AIA       Anguilla  AI    2021-01-01 <POL…
#> 10       9 AL      Albania            ALB       Shqipëria AL    2021-01-01 <POL…
#> # ℹ more rows
```

> **Note:** The first call to
> [`ddbs_open_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_open_dataset.md)
> may take a few seconds. Internally, {duckspatial} creates a default
> DuckDB connection, then installs and loads the Spatial extension into
> it. Subsequent calls reuse the same connection and are much faster. We
> cover this connection in more detail in the [Working in a
> database](#working-in-a-database) section below.

Printing a `duckspatial_df` object displays the most important metadata
at a glance:

| Field | Description |
|----|----|
| **CRS** | Coordinate reference system (AUTHORITY:CODE) |
| **Geometry column** | Name of the column holding geometries |
| **Geometry type** | Type(s) present (e.g. `POLYGON`, `MULTIPOLYGON`, `POINT`) |
| **Bounding box** | Four coordinates bounding all geometries |
| **Source** | Name of the temporary view inside DuckDB |
| **Database** | DuckDB database path and version |
| **Data** | First rows of the dataset |

The table is not in R’s memory; it lives inside the DuckDB connection.
Every {duckspatial} operation you apply runs there, using the DuckDB
engine.

Alternatively, if you already have an `sf` object in memory, you can
convert it to a `duckspatial_df` with
[`as_duckspatial_df()`](https://cidree.github.io/duckspatial/reference/as_duckspatial_df.md):

``` r

## read with sf as usual
countries_sf <- read_sf(
  system.file(
    "spatial/countries.geojson",
    package = "duckspatial"
  )
)

## push into DuckDB
countries_ddbs <- as_duckspatial_df(countries_sf)

class(countries_ddbs)
#> [1] "duckspatial_df"        "tbl_duckdb_connection" "tbl_dbi"              
#> [4] "tbl_sql"               "tbl_lazy"              "tbl"
```

## Processing data

Let’s run a typical spatial workflow: dissolving all country polygons
into a single `MULTIPOLYGON` with internal boundaries removed, using
[`ddbs_union()`](https://cidree.github.io/duckspatial/reference/ddbs_union_funs.md)
(the {duckspatial} equivalent of
[`sf::st_union()`](https://r-spatial.github.io/sf/reference/geos_combine.html)).

[`ddbs_union()`](https://cidree.github.io/duckspatial/reference/ddbs_union_funs.md)
requires all geometries to be valid. We can check this first with
[`ddbs_is_valid()`](https://cidree.github.io/duckspatial/reference/ddbs_geom_validation_funs.md)
(equivalent to
[`sf::st_is_valid()`](https://r-spatial.github.io/sf/reference/valid.html)),
which appends a logical `is_valid` column to the lazy table so the
subsequent
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) also
runs inside DuckDB:

``` r

countries_ddbs |>
  ddbs_is_valid() |>
  filter(!is_valid)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geometry 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: -178.91 ymin: -89.9 xmax: 180 ymax: -63.281 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 8
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   CNTR_ID NAME_ENGL  ISO3_CODE CNTR_NAME  FID   date       is_valid geometry    
#>   <chr>   <chr>      <chr>     <chr>      <chr> <date>     <lgl>    <wk_wkb>    
#> 1 AQ      Antarctica ATA       Antarctica AQ    2021-01-01 FALSE    <POLYGON ((…
```

Antarctica has invalid geometries (likely self-intersections). We can
repair them with
[`ddbs_make_valid()`](https://cidree.github.io/duckspatial/reference/ddbs_make_valid.md)
before computing the union, and because `duckspatial_df` objects are
lazy, we can chain both steps in a single pipe:

``` r

world_ddbs <- countries_ddbs |>
  ddbs_make_valid() |>
  ddbs_union()

print(world_ddbs)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geometry 
#> # ● Geometry type: MULTIPOLYGON 
#> # ● Bounding box: xmin: -178.91 ymin: -89.9 xmax: 180 ymax: 83.652 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 1
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   geometry                                                                      
#>   <wk_wkb>                                                                      
#> 1 <MULTIPOLYGON (((-148.8727 -85.21352, -150.1968 -85.49222, -151.2143 -85.4843…
```

The result is still a lazy `duckspatial_df`. To visualise it we need to
pull the data into R as an `sf` object. Any of the following three calls
do that:

``` r

# Option A
world_sf <- ddbs_collect(world_ddbs)

# Option B
world_sf <- collect(world_ddbs)

# Option C
world_sf <- st_as_sf(world_ddbs)
```

``` r

world_sf <- world_ddbs |>
  ddbs_collect()

print(world_sf)
#> Simple feature collection with 1 feature and 0 fields
#> Geometry type: MULTIPOLYGON
#> Dimension:     XY
#> Bounding box:  xmin: -178.9125 ymin: -89.9 xmax: 180 ymax: 83.65187
#> Geodetic CRS:  WGS 84
#> # A tibble: 1 × 1
#>                                                                         geometry
#> *                                                             <MULTIPOLYGON [°]>
#> 1 (((-148.8727 -85.21352, -150.1968 -85.49222, -151.2143 -85.48437, -151.7571 -…
```

``` r

plot(world_sf)
```

![](duckspatial_files/figure-html/unnamed-chunk-7-1.png)

### Mixing {duckspatial} and {dplyr}

A `duckspatial_df` is also a lazy {dbplyr} table, so `ddbs_*()`
functions and {dplyr} verbs can be chained in the same pipe. Everything
is translated to SQL and runs inside DuckDB:

``` r

countries_ddbs |>
  filter(ISO3_CODE %in% c("ESP", "PRT", "FRA")) |>
  ddbs_area() |>
  mutate(area_km2 = area / 1e6) |>
  select(NAME_ENGL, area_km2)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geometry 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: -9.487 ymin: 36.023 xmax: 8.2326 ymax: 51.089 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   NAME_ENGL area_km2 geometry                                                   
#>   <chr>        <dbl> <wk_wkb>                                                   
#> 1 Spain      493513. <POLYGON ((-1.78598 43.35048, -1.7289 43.29609, -1.38927 4…
#> 2 France     540321. <POLYGON ((2.54601 51.08938, 2.57769 51.00052, 2.60704 50.…
#> 3 Portugal    89260. <POLYGON ((-7.40192 37.17483, -7.8877 36.97288, -8.17413 3…
```

Several `ddbs_*()` functions are also available as DuckDB macros, so
they can be used *inside*
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) and
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html) on
the geometry column (here called `geometry`):

``` r

countries_ddbs |>
  mutate(area_km2 = ddbs_area(geometry) / 1e6) |>
  arrange(desc(area_km2)) |>
  select(NAME_ENGL, area_km2) |>
  head(5)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geometry 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: -178.91 ymin: -89.9 xmax: 180 ymax: 77.708 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   NAME_ENGL           area_km2 geometry                                         
#>   <chr>                  <dbl> <wk_wkb>                                         
#> 1 Russian Federation 16532227. <POLYGON ((130.6749 42.28361, 130.6339 42.41417,…
#> 2 Antarctica         12383030. <POLYGON ((-57.17601 -63.28141, -56.88297 -63.52…
#> 3 China               9313529. <POLYGON ((130.6339 42.41417, 130.5238 42.56606,…
#> 4 Canada              8990324. <POLYGON ((-67.27016 45.18856, -67.36083 45.1690…
#> 5 Brazil              8481088. <POLYGON ((-56.47737 1.94594, -56.03171 1.84199,…
```

See
[`vignette("dplyr_integration")`](https://cidree.github.io/duckspatial/articles/dplyr_integration.md)
for more details.

### Choosing the output

By default, {duckspatial} functions return a lazy `duckspatial_df`. If
you prefer to get an `sf` object directly, use `mode = "sf"` in a single
call, or set it globally with
[`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md):

``` r

# one call
ddbs_union(countries_ddbs, mode = "sf")

# all calls in the session
ddbs_options(mode = "sf")
```

[`ddbs_collect()`](https://cidree.github.io/duckspatial/reference/ddbs_collect.md)
(and [`collect()`](https://dplyr.tidyverse.org/reference/compute.html))
can also materialize the data in other formats with the `as` argument:
`"sf"` (default), `"tibble"` (drops the geometry), `"raw"` (geometry as
WKB) and `"geoarrow"`.

If a lazy pipeline is long and you are going to reuse its result several
times,
[`ddbs_compute()`](https://cidree.github.io/duckspatial/reference/ddbs_compute.md)
executes it once and stores the result in a temporary DuckDB table. The
result is still a `duckspatial_df`, but the next operations start from
the stored table instead of running the whole pipeline again:

``` r

countries_valid <- countries_ddbs |>
  ddbs_make_valid() |>
  ddbs_compute()
```

## Working in a database

So far we have been using the default, temporary DuckDB connection that
{duckspatial} manages for us. For some use cases you may want to manage
the connection yourself, most commonly when you need a **persistent
database** that survives the R session.

There are two connection modes:

- **Non-persistent (in-memory):** data exists only for the duration of
  the R session or until it is closed. As of v1.0.0, this mode is kept
  for backward compatibility, but working with `duckspatial_df` objects
  directly achieves the same goals with less boilerplate.
- **Persistent:** data is written to a DuckDB database file on disk and
  survives after the session ends. {duckspatial} accepts `.duckdb`,
  `.db`, and `.ddb` paths for persistent DuckDB databases.

### Creating a connection

{duckspatial} provides a convenience wrapper,
[`ddbs_create_conn()`](https://cidree.github.io/duckspatial/reference/ddbs_create_conn.md),
that creates a DuckDB connection, installs the Spatial extension, and
loads it, all in one call:

``` r

conn <- ddbs_create_conn()
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/RtmpBvn8VP/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.
```

You can also limit the resources DuckDB is allowed to use:

``` r

conn <- ddbs_create_conn(
  threads         = 2,
  memory_limit_gb = 8
)
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/RtmpBvn8VP/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.
```

The resources of an existing connection, including the default one, can
be changed with
[`ddbs_set_resources()`](https://cidree.github.io/duckspatial/reference/ddbs_set_resources.md),
and
[`ddbs_sitrep()`](https://cidree.github.io/duckspatial/reference/ddbs_sitrep.md)
prints a summary of the current options and of the default connection:

``` r

ddbs_set_resources(ddbs_default_conn(), threads = 4, memory_limit_gb = 4)
ddbs_sitrep()
```

Under the hood,
[`ddbs_create_conn()`](https://cidree.github.io/duckspatial/reference/ddbs_create_conn.md)
is equivalent to:

``` r

conn <- dbConnect(duckdb())
ddbs_install(conn)
ddbs_load(conn)
```

### Non-persistent database

Once you have a connection, write spatial data into it with
[`ddbs_write_table()`](https://cidree.github.io/duckspatial/reference/ddbs_write_table.md).
It accepts both `sf` and `duckspatial_df` objects:

``` r

ddbs_write_table(conn, countries_sf, name = "countries")
#> ✔ Table countries successfully imported
```

Verify the table is there:

``` r

ddbs_list_tables(conn)
#>   table_schema table_name table_type
#> 1         main  countries BASE TABLE
```

From here the workflow mirrors the `duckspatial_df` workflow. Functions
that accept a `duckspatial_df` also accept a table name + connection
pair:

``` r

ddbs_is_valid("countries", conn = conn) |>
  filter(!is_valid)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geometry 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: -178.91 ymin: -89.9 xmax: 180 ymax: -63.281 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 8
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>   CNTR_ID NAME_ENGL  ISO3_CODE CNTR_NAME  FID   date       is_valid geometry    
#>   <chr>   <chr>      <chr>     <chr>      <chr> <date>     <lgl>    <wk_wkb>    
#> 1 AQ      Antarctica ATA       Antarctica AQ    2021-01-01 FALSE    <POLYGON ((…
```

You can write intermediate results as named tables in the database by
passing a `name` argument:

``` r

ddbs_make_valid("countries", conn = conn, name = "countries_valid")
#> ✔ Query successful
ddbs_union("countries_valid", conn = conn, name = "world")
#> ✔ Query successful
```

[`ddbs_read_table()`](https://cidree.github.io/duckspatial/reference/ddbs_read_table.md)
materialises a table directly as `sf` (not lazily), so the result can be
passed straight to
[`plot()`](https://rspatial.github.io/terra/reference/plot.html):

``` r

ddbs_read_table(conn, "world") |>
  plot()
#> ✔ table world successfully imported.
```

![](duckspatial_files/figure-html/unnamed-chunk-16-1.png)

When you are done, close the connection. Because this is an in-memory
database, all tables written to it will be discarded:

``` r

ddbs_stop_conn(conn)
```

### Persistent database

The workflow is identical to the non-persistent case. The only
difference is the connection string, pass a file path to
[`ddbs_create_conn()`](https://cidree.github.io/duckspatial/reference/ddbs_create_conn.md):

``` r

conn <- ddbs_create_conn("my_database.duckdb")
```

A practical pattern is to do all processing with the `duckspatial_df`
workflow (which is lazily evaluated inside the default connection), and
only write the final results to the persistent database:

``` r

## open persistent connection
conn <- ddbs_create_conn("my_database.duckdb")

## do all processing with duckspatial_df objects
world_ddbs <- ddbs_open_dataset(
    system.file("spatial/countries.geojson", package = "duckspatial")
  ) |>
  ddbs_make_valid() |>
  ddbs_union()

## write only the final result to the persistent database
ddbs_write_table(conn, world_ddbs, name = "world")

## close — "my_database.duckdb" will persist on disk
ddbs_stop_conn(conn)
```

#### Reopening saved tables

You can easily reopen a saved DuckDB database and lazily “register” the
spatial tables using either
[`ddbs_open_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_open_dataset.md)
directly on the file, or
[`as_duckspatial_df()`](https://cidree.github.io/duckspatial/reference/as_duckspatial_df.md)
if you are manually managing connections.

**A note on CRS persistence:** {duckspatial} keeps the CRS of the tables
you write to a DuckDB database file. With DuckDB storage version v1.5.0
or later (the default is `"v2.0.0"`, set by `duckdb_storage_version` in
[`ddbs_create_conn()`](https://cidree.github.io/duckspatial/reference/ddbs_create_conn.md)
and
[`ddbs_write_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_write_dataset.md)),
the CRS is stored natively in the `GEOMETRY` column type. With older
storage versions, {duckspatial} stores it as a JSON comment on the
geometry column instead. Other tools (QGIS, GDAL, other DuckDB clients)
read the native CRS, but not that comment.

So, in most cases, you **do not** need to provide a `crs` argument when
reopening a table:

``` r

# CRS is automatically detected in most cases
reopened_world <- ddbs_open_dataset("my_database.duckdb", layer = "world")
```

Manual CRS input is typically only required if:

- The original data lacked CRS information entirely.
- You are reading a DuckDB file created by another tool that does not
  follow these conventions.

See
[`vignette("io_large_data")`](https://cidree.github.io/duckspatial/articles/io_large_data.md)
for more details on storage versions and file formats.

**Recommendation:** While DuckDB storage is now robust for spatial
metadata, **saving your data to GeoParquet files (`.parquet`) via
[`ddbs_write_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_write_dataset.md)**
remains an excellent choice for interoperability, as GeoParquet is a
standardized format designed specifically for durable spatial data
storage.

## Where next

- [`vignette("io_large_data")`](https://cidree.github.io/duckspatial/articles/io_large_data.md):
  reading and writing large files, GeoParquet, and out-of-memory
  workflows.
- [`vignette("dplyr_integration")`](https://cidree.github.io/duckspatial/articles/dplyr_integration.md):
  using {dplyr} verbs and {duckspatial} macros together.
- [`vignette("geometry_ops")`](https://cidree.github.io/duckspatial/articles/geometry_ops.md):
  geometry processing and measurements, with their {sf} equivalents.
- [`vignette("spatial_joins")`](https://cidree.github.io/duckspatial/articles/spatial_joins.md):
  spatial joins, filters and predicates.
- [`vignette("aw_interpolation")`](https://cidree.github.io/duckspatial/articles/aw_interpolation.md):
  areal-weighted interpolation.
- [`vignette("clustering")`](https://cidree.github.io/duckspatial/articles/clustering.md):
  clustering geometries with DBSCAN and K-means.
