# SQL and output helpers for packages extending duckspatial

For developers of packages extending duckspatial. These helpers build
the SQL of a spatial operation and return its result the same way
`ddbs_*()` functions do. They are part of the developer API described in
[`vignette("extending-duckspatial")`](https://cidree.github.io/duckspatial/articles/extending-duckspatial.md)
and follow the same deprecation rules as user-facing functions.

## Usage

``` r
.ddbs_sql_string(conn, x)

.ddbs_overwrite_table(x, conn, quiet, overwrite)

.ddbs_feedback(quiet)

.ddbs_handle_query(
  query,
  conn,
  mode = NULL,
  crs = NULL,
  x_geom = "geometry",
  fun_group = 1,
  units = NULL
)

.ddbs_temp_view_name()

.ddbs_temp_table_name()

.ddbs_sql_geom(fun, name, crs, mode)

.ddbs_create_table(conn, name, query, overwrite = FALSE, quiet = FALSE)

.ddbs_sql_ident(x)

.ddbs_sql_table(x)
```

## Arguments

- conn:

  A DuckDB connection. For `.ddbs_sql_string()`, can be `NULL`.

- x:

  For `.ddbs_sql_ident()`, a character vector of unquoted identifiers.
  For `.ddbs_sql_table()` and `.ddbs_overwrite_table()`, a table name.

- quiet:

  A logical value. If `TRUE`, suppresses any informational messages for
  this call. Defaults to `FALSE`, in which case messages follow the
  global verbosity set with
  [`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md).

- overwrite:

  Boolean. whether to overwrite the existing table if it exists.
  Defaults to `FALSE`. This argument is ignored when `name` is `NULL`.

- query:

  Character. A `SELECT` query (without `CREATE` or trailing `;`).

- mode:

  Output mode, as returned by
  [`.ddbs_get_mode()`](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md).

- crs:

  CRS of the output: a `crs` object, anything accepted by
  [`sf::st_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html),
  or `NULL`.

- x_geom:

  Name of the geometry column of the output.

- fun_group:

  Integer. `1` (default) returns a spatial object; `2` returns the first
  column of the result as a vector, for `mode = "sf"`.

- units:

  Units to give the vector when `fun_group = 2`, or `NULL`.

- fun:

  Character. SQL expression returning a geometry, e.g.
  `"ST_Centroid(geom)"`.

- name:

  Table name to write the output to, or `NULL`.

## Value

- `.ddbs_sql_*()`, `.ddbs_temp_*_name()`: a character vector.

- `.ddbs_create_table()`: `TRUE`, invisibly.

- `.ddbs_handle_query()`: a `duckspatial_df`, an `sf` object, a vector
  or a lazy table (see above).

- `.ddbs_overwrite_table()`, `.ddbs_feedback()`: called for their side
  effects.

## Details

Building SQL:

- `.ddbs_sql_ident()`: quotes identifiers (column, table or schema
  names).

- `.ddbs_sql_table()`: quotes a table name, splitting `"schema.table"`
  or `c(schema, table)`. Quoted names are returned as they are.

- `.ddbs_sql_string()`: quotes a string literal, with
  [`DBI::dbQuoteString()`](https://dbi.r-dbi.org/reference/dbQuoteString.html)
  when `conn` is given.

- `.ddbs_sql_geom()`: wraps the geometry expression `fun` for output.
  For `mode = "sf"` without `name` it returns WKB (`ST_AsWKB()`);
  otherwise it casts to `GEOMETRY` carrying `crs`, so the CRS is stored
  in the column.

- `.ddbs_temp_view_name()`, `.ddbs_temp_table_name()`: unique names for
  temporary views and tables.

Returning the result:

- `.ddbs_create_table()`: writes `query` to the table `name`, dropping
  it first if `overwrite = TRUE`. Use it when the user gives `name`.

- `.ddbs_handle_query()`: otherwise, returns `query` as a
  `duckspatial_df` (backed by a temporary table) or as `sf`, depending
  on `mode`. Without `crs` and geometry column (`x_geom = character(0)`)
  it returns a lazy table.

- `.ddbs_overwrite_table()`: drops the table or view `x` if
  `overwrite = TRUE`.

- `.ddbs_feedback()`: prints the "Query successful" message, shown only
  with `ddbs_options(verbosity = "debug")`.

## See also

[duckspatial-dev-input](https://cidree.github.io/duckspatial/reference/duckspatial-dev-input.md)
to prepare the inputs,
[duckspatial-dev-assert](https://cidree.github.io/duckspatial/reference/duckspatial-dev-assert.md)
to validate arguments.

## Examples

``` r
duckspatial::.ddbs_sql_ident("my column")
#> [1] "\"my column\""
duckspatial::.ddbs_sql_table("main.my_table")
#> [1] "\"main\".\"my_table\""
duckspatial::.ddbs_sql_geom("ST_Centroid(geom)", name = NULL,
                            crs = "EPSG:4326", mode = "duckspatial")
#> ST_Centroid(geom)::GEOMETRY('EPSG:4326')
```
