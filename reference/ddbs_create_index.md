# Create a spatial index on a table

Creates an R-tree index on a geometry column of a DuckDB table, so that
selective spatial queries on it (e.g.
[`ddbs_filter()`](https://cidree.github.io/duckspatial/reference/ddbs_filter.md)
or
[`ddbs_join()`](https://cidree.github.io/duckspatial/reference/ddbs_join.md)
with a small area) only read the matching rows instead of the whole
table.

## Usage

``` r
ddbs_create_index(
  conn,
  name,
  geom_col = NULL,
  index_name = NULL,
  overwrite = FALSE,
  quiet = FALSE
)
```

## Arguments

- conn:

  A `DBIConnection` object to a DuckDB database

- name:

  A character string with the name of the table, or `"schema.table"`.

- geom_col:

  Name of the geometry column to index. If `NULL` (default), the only
  `GEOMETRY` column of the table.

- index_name:

  Name of the index. If `NULL` (default), `"{table}_{geom_col}_rtree"`.

- overwrite:

  Boolean. If `TRUE`, an existing index with the same name is dropped
  first. Defaults to `FALSE`.

- quiet:

  A logical value. If `TRUE`, suppresses any informational messages for
  this call. Defaults to `FALSE`, in which case messages follow the
  global verbosity set with
  [`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md).

## Value

TRUE (invisibly) for successful index creation

## Details

The index is used by `ST_Intersects()`, `ST_Within()`, `ST_Contains()`,
`ST_DWithin()`, `ST_Intersects_Extent()` and the other spatial
predicates when one side is the indexed column, also through plain views
of the table. It is not used by the `&&` operator. DuckDB keeps it up to
date on `INSERT`, and drops it with the table.

Building the index takes about as long as a few full scans of the table,
and the index is kept in memory: it pays off for tables that are queried
many times. It can be combined with
`ddbs_write_table(sort = "hilbert")`. The index can be created on
persistent and temporary tables, but not on views.

## Examples

``` r
if (FALSE) { # \dontrun{
library(duckspatial)

conn <- ddbs_create_conn(dbdir = "memory")

countries <- ddbs_open_dataset(
  system.file("spatial/countries.geojson", package = "duckspatial")
)
ddbs_write_table(conn, countries, "countries")

## create the index
ddbs_create_index(conn, "countries")

## check the indexes of the database
DBI::dbGetQuery(conn, "SELECT index_name, table_name FROM duckdb_indexes()")

ddbs_stop_conn(conn)
} # }
```
