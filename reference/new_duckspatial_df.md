# Create a duckspatial lazy spatial data frame

Low-level constructor for developers of packages extending duckspatial.
It extends a `tbl_duckdb_connection` with spatial metadata (CRS,
geometry column). Users should call
[`as_duckspatial_df()`](https://cidree.github.io/duckspatial/reference/as_duckspatial_df.md)
instead, which also detects the geometry column and CRS.

## Usage

``` r
new_duckspatial_df(
  x,
  crs = NULL,
  geom_col = NULL,
  source_table = NULL,
  source_conn = NULL,
  create_view = FALSE
)
```

## Arguments

- x:

  Input: tbl_duckdb_connection, tbl_lazy, or similar dbplyr object

- crs:

  CRS object or string

- geom_col:

  Name of geometry column (default: "geom")

- source_table:

  Name of the source table if applicable

- source_conn:

  Name of the source connection if applicable

- create_view:

  Logical. If TRUE, creates a temporary view for the input query.
  Otherwise it generates a temporary table.

## Value

A duckspatial_df object

## Details

When `x` is a modified lazy table (no `source_table`) and `source_conn`
is given, its query is first materialized to a temporary table (or view,
if `create_view = TRUE`), so that the result has a source table.

## See also

[duckspatial-dev-output](https://cidree.github.io/duckspatial/reference/duckspatial-dev-output.md)
([`.ddbs_handle_query()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-output.md)
returns a `duckspatial_df` from a query).
