# Extending duckspatial

This article is for developers who want to write their own package on
top of duckspatial: new spatial operations, domain-specific analyses, or
bindings to other DuckDB extensions. Your functions can take the same
inputs as `ddbs_*()` functions (`sf`, `duckspatial_df`, lazy tables or
table names) and return the same outputs (`duckspatial_df`, `sf` or a
new table).

## The developer API

duckspatial exports the helpers it uses internally to build its own
functions. They all start with `.ddbs_`, so they don’t appear in your
users’ autocompletion and can’t clash with functions from other
packages. There are three groups:

| Group | Helpers | Help page |
|----|----|----|
| Inputs | [`.ddbs_normalize_input()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md), [`.ddbs_resolve_conn()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md), [`.ddbs_get_query_list()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md), [`.ddbs_get_geom_name()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md), [`.ddbs_get_mode()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md), … | [`?"duckspatial-dev-input"`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md) |
| SQL and output | [`.ddbs_sql_ident()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-output.md), [`.ddbs_sql_geom()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-output.md), [`.ddbs_handle_query()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-output.md), [`.ddbs_create_table()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-output.md), … | [`?"duckspatial-dev-output"`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-output.md) |
| Assertions | [`.ddbs_assert_logic()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-assert.md), [`.ddbs_assert_xy()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-assert.md), [`.ddbs_assert_name()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-assert.md), … | [`?"duckspatial-dev-assert"`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-assert.md) |

The class constructor
[`new_duckspatial_df()`](https://cidree.github.io/duckspatial/reference/new_duckspatial_df.md)
is also exported.

These helpers are a stable interface: they follow the same deprecation
rules as user-facing functions. To use them, add duckspatial to the
`Imports` of your package’s `DESCRIPTION`, requiring at least the first
version that has the developer API:

    Imports:
        duckspatial (>= 1.5.0)

Then call the helpers with `duckspatial::`. Don’t reach other
duckspatial functions with `duckspatial:::`: R CMD check flags `:::`
calls into packages by another maintainer, and CRAN doesn’t accept them.

## Writing a function

Every `ddbs_*()` function follows the same four steps. As an example,
here is a function returning the centroid of each geometry. duckspatial
already has
[`ddbs_centroid()`](https://cidree.github.io/duckspatial/reference/ddbs_centroid.md);
this is just to show the steps.

``` r

my_centroid <- function(x,
                        conn = NULL,
                        name = NULL,
                        mode = NULL,
                        overwrite = FALSE,
                        quiet = FALSE) {

  # 1. Validate the arguments
  duckspatial::.ddbs_assert_xy(x, "x")
  duckspatial::.ddbs_assert_conn_x_name(conn, x, name)
  duckspatial::.ddbs_assert_conn_character(conn, x)
  duckspatial::.ddbs_assert_name(name)
  duckspatial::.ddbs_assert_mode(mode)
  duckspatial::.ddbs_assert_logic(overwrite, "overwrite")
  duckspatial::.ddbs_assert_logic(quiet, "quiet")

  # 2. Prepare the input: one table name on one connection
  x     <- duckspatial::.ddbs_normalize_input(x, conn)
  crs_x <- duckspatial::ddbs_crs(x, conn)
  mode  <- duckspatial::.ddbs_get_mode(mode, name)

  res <- duckspatial::.ddbs_resolve_conn(x, conn = conn, quiet = quiet)
  on.exit(res$cleanup(), add = TRUE)

  x_list <- duckspatial::.ddbs_get_query_list(res$x, res$conn)
  on.exit(x_list$cleanup(), add = TRUE)

  x_geom <- attr(x, "sf_column")
  if (is.null(x_geom)) {
    x_geom <- duckspatial::.ddbs_get_geom_name(res$conn, x_list$query_name)
  }
  duckspatial::.ddbs_assert_geometry_column(x_geom, x_list)

  # 3. Build the query
  geom  <- duckspatial::.ddbs_sql_ident(x_geom)
  query <- paste0(
    "SELECT * EXCLUDE (", geom, "), ",
    duckspatial::.ddbs_sql_geom(paste0("ST_Centroid(", geom, ")"), name, crs_x, mode),
    " AS ", geom,
    " FROM ", x_list$sql_name
  )

  # 4. Write a table, or return a duckspatial_df / sf object
  if (!is.null(name)) {
    duckspatial::.ddbs_create_table(res$conn, name, query, overwrite, quiet)
  } else {
    duckspatial::.ddbs_handle_query(query, res$conn, mode, crs = crs_x, x_geom = x_geom)
  }
}
```

A few things to note:

- **Assertions** report errors as coming from your function
  (`my_centroid()`), not from the helper.
- **Cleanup**:
  [`.ddbs_resolve_conn()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md)
  and
  [`.ddbs_get_query_list()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md)
  may create temporary views. Register their `cleanup()` with
  [`on.exit()`](https://rdrr.io/r/base/on.exit.html) right after calling
  them, in your own function, so the views are dropped when your
  function returns, after the query has run.
- **Table names**:
  [`.ddbs_get_query_list()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md)
  returns two names for the same table. Paste `x_list$sql_name` into
  your SQL: it is quoted (and schema-qualified), so it works with any
  table name, such as `"my table"`. Pass `x_list$query_name`, the
  unquoted name, to helpers that take a table name, such as
  [`.ddbs_get_geom_name()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md).
  Quote column names with
  [`.ddbs_sql_ident()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-output.md).
- **Geometry column**: `sf` and `duckspatial_df` inputs already know
  their geometry column (`attr(x, "sf_column")`). For a table name, it
  is looked up in the database with
  [`.ddbs_get_geom_name()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md).
- **`name` and `mode`**: when the user gives `name`,
  [`.ddbs_get_mode()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md)
  always returns `"duckspatial"`, the result is written with
  [`.ddbs_create_table()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-output.md),
  and your function returns `TRUE` invisibly. Otherwise
  [`.ddbs_handle_query()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-output.md)
  returns a `duckspatial_df` or an `sf` object, following `mode` or the
  `duckspatial.mode` option (see
  [`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md)).
- **[`.ddbs_sql_geom()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-output.md)**
  takes `name` and `mode` for the same reason: for `sf` output it
  returns WKB, which R converts to `sf`. Otherwise it casts to a
  `GEOMETRY` that stores the CRS in the column, so the output keeps its
  CRS.

The function now works with every input and output type:

``` r

library(duckspatial)
#> duckspatial 1.4.0.9004 attached
#>  Compatible with DuckDB >= v2.0.0
#> 
#> Default duckdb_storage_version has changed in duckspatial v1.4.0:
#>   duckdb_storage_version is now v2.0.0

argentina <- ddbs_open_dataset(
  system.file("spatial/argentina.geojson", package = "duckspatial")
)
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/Rtmppn3M3F/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.

## duckspatial_df in, duckspatial_df out
my_centroid(argentina)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geom 
#> # ● Geometry type: POINT 
#> # ● Bounding box: xmin: -65.149 ymin: -35.202 xmax: -65.149 ymax: -35.202 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 8
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1024-azure:R 4.6.2/:memory:]
#>   OGC_FID CNTR_ID NAME_ENGL ISO3_CODE CNTR_NAME FID   date       geom           
#>     <dbl> <chr>   <chr>     <chr>     <chr>     <chr> <date>     <wk_wkb>       
#> 1       0 AR      Argentina ARG       Argentina AR    2021-01-01 <POINT (-65.14…

## sf output
my_centroid(argentina, mode = "sf")
#> Simple feature collection with 1 feature and 7 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: -65.14851 ymin: -35.20212 xmax: -65.14851 ymax: -35.20212
#> Geodetic CRS:  WGS 84
#>   OGC_FID CNTR_ID NAME_ENGL ISO3_CODE CNTR_NAME FID       date
#> 1       0      AR Argentina       ARG Argentina  AR 2021-01-01
#>                          geom
#> 1 POINT (-65.14851 -35.20212)

## table name in, new table out
conn <- ddbs_create_conn()
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/Rtmppn3M3F/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.
ddbs_write_table(conn, argentina, "argentina")
#> Warning: Imported via collection (materialized to R, then uploaded)
my_centroid("argentina", conn = conn, name = "argentina_centroid")
ddbs_read_table(conn, "argentina_centroid")
#> Simple feature collection with 1 feature and 7 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: -65.14851 ymin: -35.20212 xmax: -65.14851 ymax: -35.20212
#> Geodetic CRS:  WGS 84
#>   OGC_FID CNTR_ID NAME_ENGL ISO3_CODE CNTR_NAME FID       date
#> 1       0      AR Argentina       ARG Argentina  AR 2021-01-01
#>                          geom
#> 1 POINT (-65.14851 -35.20212)
ddbs_stop_conn(conn)
```

## Two inputs

For functions with two spatial inputs (`x` and `y`), pass both to
[`.ddbs_resolve_conn()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md).
It uses the same connection for both, importing one of them if needed.
Then call
[`.ddbs_get_query_list()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md)
once for each. Most binary operations also need both inputs in the same
CRS:

``` r

res    <- duckspatial::.ddbs_resolve_conn(x, y, conn = conn, quiet = quiet)
on.exit(res$cleanup(), add = TRUE)
x_list <- duckspatial::.ddbs_get_query_list(res$x, res$conn)
on.exit(x_list$cleanup(), add = TRUE)
y_list <- duckspatial::.ddbs_get_query_list(res$y, res$conn)
on.exit(y_list$cleanup(), add = TRUE)

if (!duckspatial::.ddbs_crs_equal(duckspatial::ddbs_crs(x, conn), duckspatial::ddbs_crs(y, conn))) {
  cli::cli_abort("{.arg x} and {.arg y} must have the same CRS.")
}
```

## Testing

Test your functions the way duckspatial tests its own. Each function
should be tested with:

- each input type: `sf`, `duckspatial_df` and a table name with `conn`;
- each output: `duckspatial_df` by default, `sf` with `mode = "sf"`, and
  a new table with `name`, including `overwrite`;
- invalid arguments, checking that the error names your function.

Including a table whose name needs quoting (e.g. `"my table"`) catches
SQL that uses `query_name` where it should use `sql_name`.
