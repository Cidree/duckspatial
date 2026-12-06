# Checks and installs the Spatial extension

Checks if a spatial extension is available, and installs it in a DuckDB
database

## Usage

``` r
ddbs_install(
  conn,
  upgrade = FALSE,
  quiet = FALSE,
  extension = "spatial",
  repos = NULL
)
```

## Arguments

- conn:

  A `DBIConnection` object to a DuckDB database

- upgrade:

  if TRUE, it upgrades the DuckDB extension to the latest version

- quiet:

  A logical value. If `TRUE`, suppresses any informational messages for
  this call. Defaults to `FALSE`, in which case messages follow the
  global verbosity set with
  [`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md).

- extension:

  name of the extension to install, default is "spatial"

- repos:

  optional character string naming the repository to install the
  extension from (e.g. `"core"`, `"core_nightly"`, or `"community"`); a
  URL or path can also be supplied. If `NULL` (default), core extensions
  known to DuckDB are installed from `core` and any other extension from
  `community`, falling back to the other repository if that fails.
  Switching an already-installed extension to a different repository
  requires `upgrade = TRUE`. See
  <https://duckdb.org/docs/stable/extensions/installing_extensions>.

## Value

TRUE (invisibly) for successful installation

## Examples

``` r
if (FALSE) { # \dontrun{
## load packages
library(duckspatial)
library(duckdb)

# connect to in memory database
conn <- duckdb::dbConnect(duckdb::duckdb())

# install the spatial extension
ddbs_install(conn)

# disconnect from db
duckdb::dbDisconnect(conn)

# install the h3 community extension
conn <- duckdb::dbConnect(duckdb::duckdb())
ddbs_install(conn, extension = "h3")
duckdb::dbDisconnect(conn)
} # }
```
