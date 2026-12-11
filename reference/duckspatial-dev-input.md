# Input helpers for packages extending duckspatial

For developers of packages extending duckspatial. These helpers take the
`x` (and `y`) argument of a `ddbs_*()`-style function and turn it into a
table name that can be used in SQL on a single DuckDB connection. They
are part of the developer API described in
[`vignette("extending-duckspatial")`](https://cidree.github.io/duckspatial/articles/extending-duckspatial.md)
and follow the same deprecation rules as user-facing functions.

## Usage

``` r
.ddbs_conn_check(conn)

.ddbs_normalize_input(x, conn = NULL, geom_col = NULL)

.ddbs_crs_equal(crs1, crs2)

.ddbs_get_geom_name(conn, x, rest = FALSE, collapse = FALSE, table_id = NULL)

.ddbs_get_query_name(name)

.ddbs_get_query_list(x, conn)

.ddbs_resolve_conn(
  x,
  y = NULL,
  conn = NULL,
  conn_x = NULL,
  conn_y = NULL,
  quiet = FALSE
)

.ddbs_get_mode(mode, name)

.ddbs_check_extension(conn = NULL, extension)
```

## Arguments

- conn:

  A DuckDB connection. For `.ddbs_normalize_input()`, required when `x`
  is a table name. For `.ddbs_resolve_conn()`, the target connection, or
  `NULL` to resolve it from the inputs.

- x:

  Spatial input: `sf`, `duckspatial_df`, `tbl_duckdb_connection`,
  `tbl_lazy`, `data.frame` or a table name. For `.ddbs_get_geom_name()`,
  a table name (e.g. `query_name` from `.ddbs_get_query_list()`).

- geom_col:

  Name of the geometry column, used when coercing a
  `tbl_duckdb_connection`. `NULL` detects it.

- crs1, crs2:

  CRS objects (or anything accepted by
  [`sf::st_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html)).

- rest:

  Logical. If `TRUE`, return the non-geometry columns instead.

- collapse:

  Logical. If `TRUE`, return the columns as a single quoted,
  comma-separated string with a trailing comma, ready for
  `SELECT {cols} geometry`.

- table_id:

  Table alias to prefix the columns with when `collapse = TRUE` (e.g.
  `"v1"`).

- name:

  Table name to write the output to, or `NULL`.

- y:

  Second spatial input, or `NULL`.

- conn_x, conn_y:

  Source connections of `x` and `y`. `NULL` resolves them from the
  inputs.

- quiet:

  A logical value. If `TRUE`, suppresses any informational messages for
  this call. Defaults to `FALSE`, in which case messages follow the
  global verbosity set with
  [`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md).

- mode:

  Output mode: `"duckspatial"`, `"sf"` or `NULL`.

- extension:

  Character. Name of the DuckDB extension.

## Value

- `.ddbs_normalize_input()`: the normalized input.

- `.ddbs_resolve_conn()`: a list with `conn` (target connection), `x`
  and `y` (possibly replaced by the name of an imported view) and
  `cleanup`.

- `.ddbs_get_query_list()`, `.ddbs_get_query_name()`: a list with
  `sql_name` (quoted, schema-qualified name: use this in SQL),
  `query_name` (unquoted name, e.g. for `.ddbs_get_geom_name()`),
  `table_name`, `schema_name` and, for `.ddbs_get_query_list()`,
  `cleanup` (and `owned`, for internal use).

- `.ddbs_get_geom_name()`: a character vector of column names, or a
  single string when `collapse = TRUE`.

- `.ddbs_get_mode()`: `"duckspatial"` or `"sf"`.

- `.ddbs_conn_check()`, `.ddbs_crs_equal()`, `.ddbs_check_extension()`:
  a logical value.

## Details

The usual sequence inside a function is:

1.  `.ddbs_normalize_input()`: coerces a `tbl_duckdb_connection` to
    `duckspatial_df` and checks that a table name exists in `conn`. `sf`
    and `duckspatial_df` inputs are returned unchanged.

2.  `.ddbs_resolve_conn()`: picks the target connection (explicit
    `conn`, then the connection of `x`, of `y`, and finally
    [`ddbs_default_conn()`](https://cidree.github.io/duckspatial/reference/ddbs_default_conn.md))
    and imports `x`/`y` into it when they live in another connection.

3.  `.ddbs_get_query_list()`: registers `x` in the target connection
    (writing `sf` objects, rendering modified lazy tables to a temporary
    view, etc.) and returns its names. Use `sql_name` (quoted) in SQL
    and `query_name` (unquoted) as the `x` of other helpers.

4.  `.ddbs_get_geom_name()`: finds the geometry column (or the other
    columns) of that table.

**Cleanup**: `.ddbs_resolve_conn()` and `.ddbs_get_query_list()` may
create temporary views. Both return a `cleanup` function that you must
register in your own function, right after the call:
`on.exit(res$cleanup(), add = TRUE)`. Don't call it before your query
has run.

Other helpers:

- `.ddbs_get_mode()`: resolves the output mode. Returns `"duckspatial"`
  when `name` is given (a table is written), otherwise `mode` or the
  `duckspatial.mode` option (see
  [`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md)).

- `.ddbs_get_query_name()`: splits a table name (`"table"`,
  `"schema.table"` or `c(schema, table)`) into its parts.

- `.ddbs_conn_check()`: `TRUE` (invisibly) for a DuckDB connection,
  `FALSE` for `NULL`, and an error otherwise.

- `.ddbs_crs_equal()`: whether two CRSs are equal (`FALSE` if any is
  `NULL`), comparing them with
  [`sf::st_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html).

- `.ddbs_check_extension()`: loads a DuckDB extension if it is installed
  and not yet loaded. Returns `FALSE` when it is not installed.

## See also

[duckspatial-dev-output](https://cidree.github.io/duckspatial/reference/duckspatial-dev-output.md)
to build and return the result,
[duckspatial-dev-assert](https://cidree.github.io/duckspatial/reference/duckspatial-dev-assert.md)
to validate arguments.
