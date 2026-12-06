# Calculate geometric measurements

Compute area, length, perimeter, or distance of geometries with
automatic method selection based on the coordinate reference system
(CRS).

## Usage

``` r
ddbs_area(
  x,
  new_column = "area",
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE
)

ddbs_length(
  x,
  new_column = "length",
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE
)

ddbs_perimeter(
  x,
  new_column = "perimeter",
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE
)

ddbs_distance(
  x,
  y,
  dist_type = NULL,
  conn = NULL,
  conn_x = NULL,
  conn_y = NULL,
  id_x = NULL,
  id_y = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE
)

ddbs_azimuth(
  x,
  y,
  unit = "radians",
  conn = NULL,
  conn_x = NULL,
  conn_y = NULL,
  id_x = NULL,
  id_y = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE
)
```

## Arguments

- x:

  Input geometry (sf object, duckspatial_df, or table name in DuckDB)

- new_column:

  Name of the new column to create on the input data. Ignored with
  `mode = "sf"`.

- conn:

  A connection object to a DuckDB database. Required when an input is a
  table name. If `NULL` (the default), the connection of a
  `duckspatial_df` input is used when there is one; otherwise the
  default connection from
  [`ddbs_default_conn()`](https://cidree.github.io/duckspatial/reference/ddbs_default_conn.md)
  is used.

- name:

  A character string of length one specifying the name of the table
  (optionally schema-qualified as `"schema.table"`), or a character
  vector of length two, `c(schema, table)`. If `NULL` (the default), no
  table is written and the result is returned as a `duckspatial_df` or
  `sf` object, depending on `mode`

- mode:

  Character. Controls the return type. Options:

  - `"duckspatial"` (default): Lazy spatial data frame backed by
    dbplyr/DuckDB

  - `"sf"`: Eagerly collected sf object (uses memory)

  Can be set globally via
  [`ddbs_options`](https://cidree.github.io/duckspatial/reference/ddbs_options.md)`(mode = "...")`
  or per-function via this argument. Per-function overrides global
  setting.

- overwrite:

  Boolean. whether to overwrite the existing table if it exists.
  Defaults to `FALSE`. This argument is ignored when `name` is `NULL`.

- quiet:

  A logical value. If `TRUE`, suppresses any informational messages for
  this call. Defaults to `FALSE`, in which case messages follow the
  global verbosity set with
  [`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md).

- y:

  Second input geometry for distance and azimuth calculations (sf
  object, duckspatial_df, or table name)

- dist_type:

  Character. Distance type to be calculated. By default it uses the best
  option for the input CRS (see details).

- conn_x:

  A `DBIConnection` object to a DuckDB database for the input `x`. If
  `NULL` (default), it is resolved from `conn` or extracted from `x`.

- conn_y:

  A `DBIConnection` object to a DuckDB database for the input `y`. If
  `NULL` (default), it is resolved from `conn` or extracted from `y`.

- id_x:

  Character; optional name of the column in `x` whose values will be
  used to name the list elements. If `NULL`, integer row numbers of `x`
  are used.

- id_y:

  Character; optional name of the column in `y` whose values will
  replace the integer indices returned in each element of the list.

- unit:

  Character. Output unit: `"radians"` (default) or `"degrees"`.

## Value

For `ddbs_area`, `ddbs_length`, and `ddbs_perimeter`:

- `mode = "duckspatial"` (default): A `duckspatial_df` (lazy spatial
  data frame) backed by dbplyr/DuckDB.

- `mode = "sf"`: An eagerly collected vector in R memory.

- When `name` is provided: writes the table in the DuckDB connection and
  returns `TRUE` (invisibly).

For `ddbs_distance`: A `units` matrix with dimensions nrow(x), nrow(y)
when `mode = "sf"`, or a lazy `tbl_duckdb_connection` otherwise. When
`name` is provided, the result is written as a table in the DuckDB
connection and `TRUE` is returned (invisibly).

Results are in metres (square metres for area) for geographic (lon/lat)
CRSs, and in the CRS units for projected CRSs (e.g. `[US_survey_foot^2]`
for EPSG:2264), as in `sf`. Inputs without a CRS raise an error; set one
with
[`ddbs_set_crs`](https://cidree.github.io/duckspatial/reference/ddbs_set_crs.md).

For `ddbs_azimuth`: A numeric matrix of azimuth values (in the specified
`unit`) with dimensions nrow(x) by nrow(y) when `mode = "sf"`, or a lazy
`tbl_duckdb_connection` with columns `sql_ident(id_x)`,
`sql_ident(id_y)`, and `azimuth` otherwise. Both inputs must contain
only POINT geometries. When `name` is provided, the result is written as
a table in the DuckDB connection and `TRUE` is returned (invisibly).

## Details

These functions automatically select the appropriate calculation method
based on the input CRS:

**For geographic (lon/lat) CRSs, e.g. EPSG:4326:**

- Uses `ST_*_Spheroid` functions (e.g., `ST_Area_Spheroid`,
  `ST_Length_Spheroid`)

- Leverages GeographicLib library for ellipsoidal earth model
  calculations on the WGS84 ellipsoid (a warning is raised for other
  datums)

- Highly accurate but slower than planar calculations

- For `ddbs_distance`: defaults to `"haversine"` for EPSG:4326 and to
  `"spheroid"` otherwise. Only POINT geometries are supported; transform
  other geometries to a projected CRS first

**For projected CRS (e.g., UTM, Web Mercator, State Plane):**

- Uses planar `ST_*` functions (e.g., `ST_Area`, `ST_Length`)

- Faster performance, with results in the CRS units (e.g. metres, or US
  survey feet for EPSG:2264)

- For `ddbs_distance`: defaults to `"planar"`

**`ddbs_azimuth`** always uses the planar `ST_Azimuth`. On a geographic
CRS it is computed on raw longitude/latitude values (not a geodesic
bearing), so transform to a projected CRS first.

**Inside
[`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html):**
`ddbs_area()`, `ddbs_length()` and `ddbs_perimeter()` run as DuckDB
macros, which use the spheroid only when the geometry's CRS is
`EPSG:4326`. Other geographic CRSs (e.g. EPSG:4267, or WGS84 stored as
OGC:CRS84) return planar results in degrees; transform them to
`EPSG:4326` or a projected CRS first.

**Distance calculation methods** (`dist_type` argument):

- `NULL` (default): Automatically selects best method for input CRS

- `"planar"`: Planar distance (for projected CRS)

- `"geos"`: Planar distance using GEOS library (for projected CRS)

- `"haversine"`: Great circle distance (requires EPSG:4326 and POINT
  geometries)

- `"spheroid"`: Ellipsoidal model using GeographicLib (most accurate,
  slowest)

**Distance type requirements:**

- `"planar"` and `"geos"`: Require projected coordinates (not degrees)

- `"haversine"` and `"spheroid"`: Require POINT geometries and EPSG:4326

## Performance

Speed comparison (fastest to slowest):

1.  Planar calculations on projected CRS

2.  Haversine (spherical approximation)

3.  Spheroid functions (ellipsoidal model)

## References

<https://geographiclib.sourceforge.io/>

## Examples

``` r
if (FALSE) { # \dontrun{
library(duckspatial)
library(dplyr)

# Create a DuckDB connection
conn <- ddbs_create_conn(dbdir = "memory")

# ===== AREA CALCULATIONS =====

# Load polygon data
countries_ddbs <- ddbs_open_dataset(
  system.file("spatial/countries.geojson", package = "duckspatial")
) |>
  ddbs_transform("EPSG:3857") |> 
  filter(NAME_ENGL != "Antarctica")

# Store in DuckDB
ddbs_write_table(conn, countries_ddbs, "countries")

# Calculate area (adds a new column - area by default)
ddbs_area("countries", conn)

# Calculate area with custom column name
ddbs_area("countries", conn, new_column = "area_sqm")

# Create new table with area calculations
ddbs_area("countries", conn, name = "countries_with_area", new_column = "area_sqm")

# Calculate area from sf object directly
ddbs_area(countries_ddbs)

# Calculate area using dplyr syntax
countries_ddbs |> 
  mutate(area = ddbs_area(geom))

# Calculate total area 
countries_ddbs |> 
  mutate(area = ddbs_area(geom)) |> 
  summarise(
    area = sum(area),
    geom = ddbs_union(geom)
  )

# ===== LENGTH CALCULATIONS =====

# Load line data
rivers_ddbs <- sf::read_sf(
  system.file("spatial/rivers.geojson", package = "duckspatial")
) |> 
  as_duckspatial_df()

# Store in DuckDB
ddbs_write_table(conn, rivers_ddbs, "rivers")

# Calculate length (add a new column - length by default)
ddbs_length("rivers", conn)

# Calculate length with custom column name
ddbs_length(rivers_ddbs, new_column = "length_meters")

# Calculate length by river name
rivers_ddbs |> 
  ddbs_union_agg("RIVER_NAME") |> 
  ddbs_length()

# Add length within dplyr
rivers_ddbs |> 
  mutate(length = ddbs_length(geometry))


# ===== PERIMETER CALCULATIONS =====

# Calculate perimeter (returns sf object with perimeter column)
ddbs_perimeter(countries_ddbs)

# Calculate perimeter within dplyr
countries_ddbs |> 
  mutate(perim = ddbs_perimeter(geom))


# ===== DISTANCE CALCULATIONS =====

# Create sample points in EPSG:4326
n <- 10
points_sf <- data.frame(
  id = 1:n,
  x = runif(n, min = -180, max = 180),
  y = runif(n, min = -90, max = 90)
) |>
  ddbs_as_spatial(coords = c("x", "y"), crs = "EPSG:4326")

# Option 1: Using sf objects (auto-selects haversine for EPSG:4326 points)
dist_matrix <- ddbs_distance(x = points_sf, y = points_sf)
head(dist_matrix)

# Option 2: Explicitly specify distance type
dist_matrix_harv <- ddbs_distance(
  x = points_sf,
  y = points_sf,
  dist_type = "haversine"
)

# Option 3: Using DuckDB tables
ddbs_write_table(conn, points_sf, "points", overwrite = TRUE)
dist_matrix_sph <- ddbs_distance(
  conn = conn,
  x = "points",
  y = "points",
  dist_type = "spheroid"  # Most accurate for geographic coordinates
)
head(dist_matrix_sph)

# Close connection
ddbs_stop_conn(conn)
} # }
if (FALSE) { # \dontrun{
library(duckspatial)

# Create two sets of points in a projected CRS
origins <- sf::st_as_sf(
  data.frame(id = 1:2, x = c(0, 0), y = c(0, 0)),
  coords = c("x", "y"), crs = "EPSG:3857"
)
destinations <- sf::st_as_sf(
  data.frame(id = 1:2, x = c(0, 1), y = c(1, 0)),
  coords = c("x", "y"), crs = "EPSG:3857"
)

# Returns a numeric matrix (nrow(origins) x nrow(destinations))
ddbs_azimuth(origins, destinations, mode = "sf")

# In degrees
ddbs_azimuth(origins, destinations, unit = "degrees", mode = "sf")

# Lazy tbl with all pairs (default mode)
ddbs_azimuth(origins, destinations)
} # }
```
