# Argument assertions for packages extending duckspatial

For developers of packages extending duckspatial. These helpers validate
the arguments shared by `ddbs_*()` functions and abort with an
informative error (via
[`cli::cli_abort()`](https://cli.r-lib.org/reference/cli_abort.html))
when the check fails. They are part of the developer API described in
[`vignette("extending-duckspatial")`](https://cidree.github.io/duckspatial/articles/extending-duckspatial.md)
and follow the same deprecation rules as user-facing functions.

## Usage

``` r
.ddbs_assert_logic(arg, ref = "quiet", call = rlang::caller_env())

.ddbs_assert_xy(xy, ref = "x", call = rlang::caller_env())

.ddbs_assert_name(
  name,
  ref = "name",
  allow_schema = identical(ref, "name"),
  call = rlang::caller_env()
)

.ddbs_assert_mode(mode, ref = "mode", call = rlang::caller_env())

.ddbs_assert_character_scalar(arg, ref, call = rlang::caller_env())

.ddbs_assert_numeric(arg, ref, call = rlang::caller_env())

.ddbs_assert_strict_positive_numeric(arg, ref, call = rlang::caller_env())

.ddbs_assert_positive_numeric(arg, ref, call = rlang::caller_env())

.ddbs_assert_integer_scalar(arg, ref, call = rlang::caller_env())

.ddbs_assert_numeric_interval(arg, minn, maxx, ref, call = rlang::caller_env())

.ddbs_assert_geometry_column(geom, name_list, call = rlang::caller_env())

.ddbs_assert_conn_character(conn, ..., call = rlang::caller_env())

.ddbs_assert_col_exists(conn, table, cols, ref, call = rlang::caller_env())

.ddbs_assert_geom_type(
  x,
  conn,
  geom,
  multi = FALSE,
  call = rlang::caller_env()
)

.ddbs_assert_conn_x_name(conn, x, name, call = rlang::caller_env())
```

## Arguments

- arg:

  Value to check.

- ref:

  Character. Name of the argument, used in the error message.

- call:

  The execution environment of the function the error is reported from.
  Defaults to the caller of the assertion, so the error names your
  function rather than the helper. See
  [`rlang::caller_env()`](https://rlang.r-lib.org/reference/stack.html).

- xy:

  Spatial input to check.

- name:

  Table name to check, or `NULL`.

- allow_schema:

  Logical. Whether `name` may be schema-qualified.

- mode:

  Output mode to check, or `NULL`.

- minn, maxx:

  Numeric. Lower and upper bounds (inclusive).

- geom:

  For `.ddbs_assert_geometry_column()`, the geometry column name(s)
  found. For `.ddbs_assert_geom_type()`, the allowed geometry type(s),
  e.g. `"POINT"`.

- name_list:

  List returned by
  [`.ddbs_get_query_list()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md),
  used in the error message.

- conn:

  A DuckDB connection, or `NULL`.

- ...:

  Inputs (typically `x` and `y`) that may be table names.

- table:

  Table name (as returned in `query_name` by
  [`.ddbs_get_query_list()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md)).

- cols:

  Character vector of column names.

- x:

  Spatial input (for `.ddbs_assert_geom_type()`, anything accepted by
  [`ddbs_geometry_type()`](https://cidree.github.io/duckspatial/reference/ddbs_geometry_type.md)).

- multi:

  Logical. Whether to also allow the `MULTI` variant of `geom`.

## Value

`NULL` or `TRUE`, invisibly, when the check passes. Otherwise an error
is raised.

## Details

- `.ddbs_assert_logic()`: `arg` is a single `TRUE` or `FALSE`.

- `.ddbs_assert_xy()`: `xy` is a supported spatial input: `sf`,
  `duckspatial_df`, a lazy table (`tbl_lazy`) or a table name.

- `.ddbs_assert_name()`: `name` is `NULL`, a table name,
  `"schema.table"` or `c(schema, table)` (the last two only if
  `allow_schema = TRUE`).

- `.ddbs_assert_mode()`: `mode` is `NULL`, `"duckspatial"` or `"sf"`.

- `.ddbs_assert_character_scalar()`: `arg` is a single string.

- `.ddbs_assert_numeric()`: `arg` is a single number.

- `.ddbs_assert_strict_positive_numeric()`: `arg` is a single number \>
  0.

- `.ddbs_assert_positive_numeric()`: `arg` is a single number \>= 0.

- `.ddbs_assert_integer_scalar()`: `arg` is a single whole number.

- `.ddbs_assert_numeric_interval()`: all values of `arg` are within
  `[minn, maxx]`.

- `.ddbs_assert_conn_character()`: `conn` is not `NULL` when any of the
  inputs in `...` is a table name.

- `.ddbs_assert_conn_x_name()`: `conn`, `x` and `name` are consistent:
  with `conn`, `x` or `name` must be a table name; with `name`, `conn`
  must be given.

- `.ddbs_assert_geometry_column()`: `geom` (from
  [`.ddbs_get_geom_name()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md))
  is not empty, i.e. the table has a geometry column.

- `.ddbs_assert_col_exists()`: all `cols` exist in `table`.

- `.ddbs_assert_geom_type()`: all geometries in `x` are of type `geom`
  (also the `MULTI` variants when `multi = TRUE`).

## Examples

``` r
my_fun <- function(quiet = FALSE) {
  duckspatial::.ddbs_assert_logic(quiet, "quiet")
  invisible(quiet)
}
my_fun(TRUE)
try(my_fun("yes"))
#> Error in my_fun("yes") : `quiet` must be either TRUE or FALSE.
```
