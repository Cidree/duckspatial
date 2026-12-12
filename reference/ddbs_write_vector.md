# Write an SF Object to a DuckDB Database

**\[deprecated\]**

`ddbs_write_vector()` was renamed to
[`ddbs_write_table`](https://cidree.github.io/duckspatial/reference/ddbs_write_table.md).

## Usage

``` r
ddbs_write_vector(
  conn,
  data,
  name,
  overwrite = FALSE,
  temp_view = FALSE,
  sort = NULL,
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

- quiet:

  A logical value. If `TRUE`, suppresses any informational messages for
  this call. Defaults to `FALSE`, in which case messages follow the
  global verbosity set with
  [`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md).

## Value

TRUE (invisibly) for successful import
