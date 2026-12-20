# Loads the Spatial extension

Checks if a spatial extension is installed, and loads it in a DuckDB
database

## Usage

``` r
ddbs_load(conn, quiet = FALSE, extension = "spatial", create_macros = TRUE)
```

## Arguments

- conn:

  A `DBIConnection` object to a DuckDB database

- quiet:

  A logical value. If `TRUE`, suppresses any informational messages for
  this call. Defaults to `FALSE`, in which case messages follow the
  global verbosity set with
  [`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md).

- extension:

  name of the extension to load, default is "spatial"

- create_macros:

  if TRUE (default), it creates macros that allow some functions to be
  used within dplyr pipelines. They are not created again when the
  connection already has them

## Value

TRUE (invisibly) for successful installation

## Examples

``` r
if (FALSE) { # \dontrun{
## load packages
library(duckspatial)
library(duckdb)

## connect to in memory database
conn <- duckdb::dbConnect(duckdb::duckdb())

## install the spatial exntesion
ddbs_install(conn)
ddbs_load(conn)

## disconnect from db
duckdb::dbDisconnect(conn)
} # }
```
