# Create a regular grid covering the input geometries

Creates a regular grid of rectangular cells that cover the input
geometries, returning either the cells as polygons or their center
points. It is the DuckDB counterpart of
[`sf::st_make_grid()`](https://r-spatial.github.io/sf/reference/st_make_grid.html),
built on `ST_AsGrid`.

## Usage

``` r
ddbs_make_grid(
  x,
  cellsize = NULL,
  n = 10,
  what = c("polygons", "centers"),
  origin = NULL,
  all_touch = TRUE,
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE
)
```

## Arguments

- x:

  Input spatial data. Can be:

  - A `duckspatial_df` object (lazy spatial data frame via dbplyr)

  - An `sf` object

  - A `tbl_lazy` from dbplyr

  - A character string naming a table/view in `conn`, optionally
    schema-qualified as `"schema.table"` or `c(schema, table)`

  Data is returned from this object.

- cellsize:

  Numeric vector of length 1 or 2 with the cell size in the units of the
  CRS. A single value creates square cells; `c(x_size, y_size)` sets the
  width and height separately. Must be positive. If `NULL` (default), it
  is computed from `n`.

- n:

  Integer vector of length 1 or 2 with the number of cells in x and y
  over the bounding box of the whole input. Default is `10` (a 10 x 10
  grid). Ignored if `cellsize` is given.

- what:

  Character. `"polygons"` (default) returns each cell as a rectangle;
  `"centers"` returns the center point of each cell.

- origin:

  Numeric vector of length 2 (`c(x, y)`) with the bottom-left corner of
  the grid. If `NULL` (default), the bottom-left corner of the bounding
  box of the whole input is used, so the grids of all features are
  aligned.

- all_touch:

  Logical. If `TRUE` (default), every cell that intersects the geometry
  is returned. If `FALSE`, only cells whose center point is strictly
  inside the geometry are returned.

- conn:

  A connection object to a DuckDB database. Required when an input is a
  table name. If `NULL` (the default), the connection of a
  `duckspatial_df` input is used when there is one; otherwise the
  default connection from
  [`ddbs_default_conn()`](https://cidree.github.io/duckspatial/reference/ddbs_default_conn.md)
  is used.

- name:

  A character string of length one specifying the name of the table
  (optionally schema-qualified as `"schema.table"`), or a character
  vector of length two, `c(schema, table)`. If `NULL` (the default), no
  table is written and the result is returned as a `duckspatial_df` or
  `sf` object, depending on `mode`

- mode:

  Character. Controls the return type. Options:

  - `"duckspatial"` (default): Lazy spatial data frame backed by
    dbplyr/DuckDB

  - `"sf"`: Eagerly collected sf object (uses memory)

  Can be set globally via
  [`ddbs_options`](https://cidree.github.io/duckspatial/reference/ddbs_options.md)`(mode = "...")`
  or per-function via this argument. Per-function overrides global
  setting.

- overwrite:

  Boolean. whether to overwrite the existing table if it exists.
  Defaults to `FALSE`. This argument is ignored when `name` is `NULL`.

- quiet:

  A logical value. If `TRUE`, suppresses any informational messages for
  this call. Defaults to `FALSE`, in which case messages follow the
  global verbosity set with
  [`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md).

## Value

Depends on the `mode` argument (or global preference set by
[`ddbs_options`](https://cidree.github.io/duckspatial/reference/ddbs_options.md)):

- `duckspatial` (default): A `duckspatial_df` (lazy spatial data frame)
  backed by dbplyr/DuckDB.

- `sf`: An eagerly collected object in R memory, that will return the
  same data type as the `sf` equivalent (e.g. `sf` or `units` vector).

When `name` is provided, the result is also written as a table or view
in DuckDB and the function returns `TRUE` (invisibly).

## Details

The grid is computed for each feature, so the output has one row per
cell and feature, with the attributes of the input feature repeated on
each of its cells. A cell that intersects several features is returned
once for each of them.

With `n`, the bounding box of the whole input is split into `n` cells in
x and y, but only the cells that touch each feature are returned, so the
output usually has fewer rows than the grid has cells.

Point geometries are not supported. Empty geometries return no cells.

## Examples

``` r
if (FALSE) { # \dontrun{
## load packages
library(duckspatial)

## read data
argentina_ddbs <- ddbs_open_dataset(
  system.file("spatial/argentina.geojson",
  package = "duckspatial")
) |>
  ddbs_transform("EPSG:3857")

## grid of 200 km cells covering Argentina
ddbs_make_grid(argentina_ddbs, cellsize = 200000)

## 20 x 30 grid over the bounding box of Argentina
ddbs_make_grid(argentina_ddbs, n = c(20, 30))

## center points of the cells fully within Argentina
ddbs_make_grid(
  argentina_ddbs,
  cellsize  = 200000,
  what      = "centers",
  all_touch = FALSE
)
} # }
```
