# Check tables and schemas inside a database

Check tables and schemas inside a database

## Usage

``` r
ddbs_list_tables(conn, geom_type = FALSE)
```

## Arguments

- conn:

  A `DBIConnection` object to a DuckDB database

- geom_type:

  If `TRUE`, scans each spatial table to get the distinct geometry types
  (POINT, POLYGON, ...). This reads the data, so it can be slow on large
  tables or views over remote files. Default `FALSE`.

## Value

`data.frame`

## Examples

``` r
if (FALSE) { # \dontrun{
## load packages
library(duckspatial)

## create a duckdb database in memory (with spatial extension)
conn <- ddbs_create_conn(dbdir = "memory")

## read some data
countries_ddbs <- ddbs_open_dataset(
  system.file("spatial/countries.geojson", 
  package = "duckspatial")
)

argentina_ddbs <- ddbs_open_dataset(
  system.file("spatial/argentina.geojson", 
  package = "duckspatial")
)

## insert into the database
ddbs_write_table(conn, argentina_ddbs, "argentina")
ddbs_write_table(conn, countries_ddbs, "countries")

## list tables in the database
ddbs_list_tables(conn)
} # }
```
