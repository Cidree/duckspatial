# Write an SF Object to a DuckDB Database

This function writes a Simple Features (SF) object into a DuckDB
database as a new table. The table is created in the specified schema of
the DuckDB database.

## Usage

``` r
ddbs_write_table(
  conn,
  data,
  name,
  overwrite = FALSE,
  temp_view = FALSE,
  sort = NULL,
  index = FALSE,
  quiet = FALSE
)
```

## Arguments

- conn:

  A `DBIConnection` object to a DuckDB database

- data:

  A `sf` object to write to the DuckDB database, or the path to a local
  file that can be read with `ST_READ`

- name:

  A character string of length one specifying the name of the table
  (optionally schema-qualified as `"schema.table"`), or a character
  vector of length two, `c(schema, table)`. If `NULL` (the default), no
  table is written and the result is returned as a `duckspatial_df` or
  `sf` object, depending on `mode`

- overwrite:

  Boolean. whether to overwrite the existing table if it exists.
  Defaults to `FALSE`. This argument is ignored when `name` is `NULL`.

- temp_view:

  If `TRUE`, registers the `sf` object as a temporary Arrow-backed
  database 'view' using
  [ddbs_register_table](https://cidree.github.io/duckspatial/reference/ddbs_register_table.md)
  instead of creating a persistent table. This is much faster but the
  view will not persist. Defaults to `FALSE`.

- sort:

  Spatial row order. `NULL` (default) keeps the current order;
  `"hilbert"` orders rows along a Hilbert curve over the extent of
  `data` (`ST_Hilbert()`), so nearby features are stored together.
  DuckDB keeps a bounding box per row group, so spatial filters on the
  table (e.g. `ST_Intersects()` with a small area) can skip row groups
  and run much faster. Writing is slower because the data is fully
  sorted. Ignored (with a warning) when `temp_view = TRUE`.

- index:

  If `TRUE`, creates an R-tree index on each geometry column of the
  table with
  [`ddbs_create_index()`](https://cidree.github.io/duckspatial/reference/ddbs_create_index.md),
  so selective spatial queries on it (e.g.
  [`ddbs_filter()`](https://cidree.github.io/duckspatial/reference/ddbs_filter.md)
  with a small area) don't scan the whole table. Building the index
  takes time and memory: it pays off for tables that are queried many
  times. Defaults to `FALSE`. Ignored (with a warning) when
  `temp_view = TRUE`.

- quiet:

  A logical value. If `TRUE`, suppresses any informational messages for
  this call. Defaults to `FALSE`, in which case messages follow the
  global verbosity set with
  [`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md).

## Value

TRUE (invisibly) for successful import

## Details

**CRS Persistence:** `duckspatial` ensures CRS metadata is retained
across sessions using two strategies: **Native Spatial Storage** (for
DuckDB 1.5.0+ databases) and **Legacy Compatibility** (using column
comments for older database versions). For file-based spatial data
interchange,
[`ddbs_write_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_write_dataset.md)
to GeoParquet (`.parquet`) is recommended.

## Examples

``` r
if (FALSE) { # \dontrun{
## load packages
library(duckspatial)
library(sf)

# create a duckdb database in memory (with spatial extension)
conn <- ddbs_create_conn(dbdir = "memory")

## create random points
random_points <- data.frame(
  id = 1:5,
  x = runif(5, min = -180, max = 180),  # Random longitude values
  y = runif(5, min = -90, max = 90)     # Random latitude values
)

## convert to sf
sf_points <- st_as_sf(random_points, coords = c("x", "y"), crs = 4326)

## insert data into the database
ddbs_write_table(conn, sf_points, "points")

## store the rows in Hilbert curve order (faster spatial filters)
ddbs_write_table(conn, sf_points, "points_sorted", sort = "hilbert")

## also create a spatial index on the geometry column
ddbs_write_table(conn, sf_points, "points_indexed", sort = "hilbert", index = TRUE)

## read data back into R
ddbs_read_table(conn, "points")

## disconnect from db
ddbs_stop_conn(conn)
} # }
```
