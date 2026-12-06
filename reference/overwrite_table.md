# Feedback for overwrite argument

Feedback for overwrite argument

## Usage

``` r
overwrite_table(x, conn, quiet, overwrite)
```

## Arguments

- x:

  table name

- conn:

  A `DBIConnection` object to a DuckDB database

- quiet:

  A logical value. If `TRUE`, suppresses any informational messages for
  this call. Defaults to `FALSE`, in which case messages follow the
  global verbosity set with
  [`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md).

- overwrite:

  Boolean. whether to overwrite the existing table if it exists.
  Defaults to `FALSE`. This argument is ignored when `name` is `NULL`.

## Value

cli message
