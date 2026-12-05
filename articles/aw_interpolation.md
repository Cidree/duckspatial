# Areal Interpolation

This vignette demonstrates how to use
[`ddbs_interpolate_aw()`](https://cidree.github.io/duckspatial/reference/ddbs_interpolate_aw.md)
to perform areal-weighted interpolation. This technique is essential
when you need to transfer attributes from one set of polygons (source)
to another incongruent set of polygons (target) based on their area of
overlap.

[`ddbs_interpolate_aw()`](https://cidree.github.io/duckspatial/reference/ddbs_interpolate_aw.md)
can be 9-30x faster than
[`sf::st_interpolate_aw`](https://r-spatial.github.io/sf/reference/interpolate_aw.html)
or
[`areal::aw_interpolate`](https://chris-prener.github.io/areal/reference/aw_interpolate.html)
(see benchmarks in [`{ducksf}`](https://www.ekotov.pro/ducksf/) where
prototype of
[`ddbs_interpolate_aw()`](https://cidree.github.io/duckspatial/reference/ddbs_interpolate_aw.md)
was originally developed).

`duckspatial` handles these heavy geometric calculations efficiently
using DuckDB. We will cover four scenarios:

1.  **Extensive vs. Intensive**: Understanding the difference between
    mass-preserving counts and densities.
2.  **Fast Output**: Returning a `tibble` (no geometry) for maximum
    speed.
3.  **Geographic CRS**: Interpolating data in longitude/latitude with
    `join_crs`.
4.  **Database Mode**: Performing operations on persistent database
    tables.

### Setup Data

We will use the North Carolina dataset from the `sf` package as our
**source**, and create a generic grid as our **target**.

*Note: We project the data to Albers Equal Area (EPSG:5070) because
accurate interpolation requires an equal-area projection.*

``` r

library(duckspatial)
library(sf)

# 1. Load Source Data (NC Counties)
nc <- st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)

# 2. Transform to projected CRS (Albers) for accurate area calculations
nc <- st_transform(nc, 5070)

# 3. Create a Target Grid
grid <- st_make_grid(nc, n = c(10, 5)) |> st_as_sf()

# 4. Create Unique IDs (Required for interpolation)
nc$source_id <- 1:nrow(nc)
grid$target_id <- 1:nrow(grid)
```

[`ddbs_interpolate_aw()`](https://cidree.github.io/duckspatial/reference/ddbs_interpolate_aw.md)
accepts `sf` objects, `duckspatial_df` objects, or table names. In this
vignette we pass `sf` objects and ask for an `sf` result with
`mode = "sf"`; without it, the result would be a lazy `duckspatial_df`.

## 1) Extensive vs. Intensive Interpolation

Areal interpolation works differently depending on the nature of the
data.

### Case A: Extensive Variables (Counts)

Variables like population counts or total births (`BIR74`) are
**spatially extensive**. If a source polygon is split in half, the count
should also be split in half. We use `weight = "total"` to ensure strict
mass preservation relative to the source.

``` r

# Interpolate Total Births (Extensive)
res_extensive <- ddbs_interpolate_aw(
  target = grid,
  source = nc,
  tid = "target_id",
  sid = "source_id",
  extensive = "BIR74",
  weight = "total",
  mode = "sf"
)
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/RtmpkVD8VL/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.
```

**Verification:** The total sum of births in the result should match the
original data (mass preservation).

``` r

orig_sum <- sum(nc$BIR74)
new_sum  <- sum(res_extensive$BIR74, na.rm = TRUE)

sprintf("Original: %s | Interpolated: %s", orig_sum, round(new_sum, 1))
#> [1] "Original: 329962 | Interpolated: 329962"
```

### Case B: Intensive Variables (Densities/Ratios)

Variables like population density or infection rates are **spatially
intensive**. If a source polygon is split, the density remains the same
in both pieces. `duckspatial` handles this by calculating the
area-weighted average.

`BIR74` is a count, so we first derive an intensive variable from it:
the birth density, in births per km².

``` r

# Births per km2 (an intensive variable)
nc$BIR74_DENS <- nc$BIR74 / as.numeric(st_area(nc) / 1e6)

res_intensive <- ddbs_interpolate_aw(
  target = grid,
  source = nc,
  tid = "target_id",
  sid = "source_id",
  intensive = "BIR74_DENS",
  weight = "sum",      # Standard behavior for intensive vars
  mode = "sf"
)
```

### Visual Comparison

Notice the difference in patterns. Extensive interpolation accumulates
values based on how much “stuff” falls into a grid cell, so cells that
only partly cover the state get low counts. Intensive interpolation
averages the densities of the counties that overlap each cell, weighted
by the overlapping area.

``` r

# Combine for plotting
plot_data <- res_extensive[, "BIR74"]
names(plot_data)[1] <- "Extensive_Count"
plot_data$Intensive_Density <- res_intensive$BIR74_DENS

plot(plot_data[c("Extensive_Count", "Intensive_Density")], 
     main = "Interpolation Methods Comparison",
     border = "grey90",
     key.pos = 4)
```

![](aw_interpolation_files/figure-html/unnamed-chunk-5-1.png)

## 2) High Performance: Output as Tibble

If you are working with massive datasets, constructing the geometry for
the result `sf` object can be slow. If you only need the interpolated
numbers, collect the default `duckspatial_df` using
`ddbs_collect(as = "tibble")`. This skips the geometry construction step
and is significantly faster.

``` r

# Return a standard data.frame/tibble without geometry
res_tbl <- ddbs_interpolate_aw(
  target = grid,
  source = nc,
  tid = "target_id",
  sid = "source_id",
  extensive = "BIR74"
) |> 
  ddbs_collect(as = "tibble")

head(res_tbl)
#> # A tibble: 6 × 2
#>   target_id BIR74
#>       <int> <dbl>
#> 1         1 1168.
#> 2         2  379.
#> 3         3   NA 
#> 4         4   NA 
#> 5         5   NA 
#> 6         6  753.
```

Alternatively,
[`ddbs_drop_geometry()`](https://cidree.github.io/duckspatial/reference/ddbs_drop_geometry.md)
drops the geometry column but keeps the result lazy, inside DuckDB.

## 3) Geographic CRS: `join_crs`

Areas computed on longitude/latitude coordinates are not meaningful, so
the source and target should be in a projected, equal-area CRS. If your
data is in a geographic CRS, you don’t need to reproject it yourself:
`join_crs` reprojects both layers temporarily, only to compute the
intersections and their areas. The result keeps the CRS of the target.

``` r

nc_lonlat   <- st_transform(nc, 4326)
grid_lonlat <- st_transform(grid, 4326)

res_lonlat <- ddbs_interpolate_aw(
  target = grid_lonlat,
  source = nc_lonlat,
  tid = "target_id",
  sid = "source_id",
  extensive = "BIR74",
  weight = "total",
  join_crs = 5070
)

res_lonlat
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: x 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: -84.382 ymin: 33.457 xmax: -75.192 ymax: 37.636 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>    target_id x                                                             BIR74
#>        <int> <wk_wkb>                                                      <dbl>
#>  1         1 <POLYGON ((-84.38198 34.61287, -83.53281 34.52481, -83.43402… 1168.
#>  2         2 <POLYGON ((-83.53281 34.52481, -82.68563 34.43058, -82.58031…  379.
#>  3         3 <POLYGON ((-82.68563 34.43058, -81.84058 34.3302, -81.72877 …   NA 
#>  4         4 <POLYGON ((-81.84058 34.3302, -80.99778 34.22368, -80.87953 …   NA 
#>  5         5 <POLYGON ((-80.99778 34.22368, -80.15735 34.11105, -80.03272…   NA 
#>  6         6 <POLYGON ((-80.15735 34.11105, -79.31942 33.99233, -79.18846…  753.
#>  7         7 <POLYGON ((-79.31942 33.99233, -78.4841 33.86755, -78.34688 … 5731.
#>  8         8 <POLYGON ((-78.4841 33.86755, -77.6515 33.73673, -77.50808 3… 8000.
#>  9         9 <POLYGON ((-77.6515 33.73673, -76.82175 33.59991, -76.6722 3…   NA 
#> 10        10 <POLYGON ((-76.82175 33.59991, -75.99495 33.45709, -75.83933…   NA 
#> # ℹ more rows
```

## 4) Database Mode: Large Data Workflows

For datasets larger than memory, or for persistent pipelines, you can
perform the interpolation directly inside the DuckDB database without
pulling data into R until the end.

First, let’s establish a connection and load our spatial layers into
tables.

``` r

# Create connection
conn <- ddbs_create_conn()
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/RtmpkVD8VL/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.

# Write layers to DuckDB
ddbs_write_table(conn, nc, "nc_table", overwrite = TRUE)
#> ℹ Table <nc_table> dropped
#> ✔ Table nc_table successfully imported
ddbs_write_table(conn, grid, "grid_table", overwrite = TRUE)
#> ℹ Table <grid_table> dropped
#> ✔ Table grid_table successfully imported
```

Now we run the interpolation by referencing the table names. We can also
use the `name` argument to save the result directly to a new table
instead of returning it to R.

``` r

# Run interpolation and save to new table 'nc_grid_births'
ddbs_interpolate_aw(
  conn = conn,
  target = "grid_table",
  source = "nc_table",
  tid = "target_id",
  sid = "source_id",
  extensive = "BIR74",
  weight = "total",
  name = "nc_grid_births", # <--- Writes to DB
  overwrite = TRUE
)
#> ℹ Table <nc_grid_births> dropped
#> ✔ Query successful

# Verify the table was created
ddbs_list_tables(conn)
#>   table_schema     table_name table_type
#> 1         main     grid_table BASE TABLE
#> 2         main nc_grid_births BASE TABLE
#> 3         main       nc_table BASE TABLE
```

We can now query this table or read it back later.

``` r

# Read the result back from the database
final_sf <- ddbs_read_table(conn, "nc_grid_births")
#> ✔ table nc_grid_births successfully imported.

head(final_sf)
#> Simple feature collection with 6 features and 2 fields
#> Geometry type: POLYGON
#> Dimension:     XY
#> Bounding box:  xmin: 1054293 ymin: 1348021 xmax: 1521815 ymax: 1416262
#> Projected CRS: NAD83 / Conus Albers
#>   target_id     BIR74                              x
#> 1         1 1168.3093 POLYGON ((1054293 1348021, ...
#> 2         2  378.5281 POLYGON ((1132214 1348021, ...
#> 3         3        NA POLYGON ((1210134 1348021, ...
#> 4         4        NA POLYGON ((1288054 1348021, ...
#> 5         5        NA POLYGON ((1365975 1348021, ...
#> 6         6  752.9156 POLYGON ((1443895 1348021, ...
```

We can also open it lazily, to keep working on it inside DuckDB:

``` r

as_duckspatial_df("nc_grid_births", conn)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:5070 
#> # ● Geometry column: x 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: 1.0543e+06 ymin: 1.348e+06 xmax: 1.8335e+06 ymax: 1.6892e+06 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 3
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1020-azure:R 4.6.2/:memory:]
#>    target_id x                                                             BIR74
#>        <int> <wk_wkb>                                                      <dbl>
#>  1         1 <POLYGON ((1054293 1348021, 1132214 1348021, 1132214 1416262… 1168.
#>  2         2 <POLYGON ((1132214 1348021, 1210134 1348021, 1210134 1416262…  379.
#>  3         3 <POLYGON ((1210134 1348021, 1288054 1348021, 1288054 1416262…   NA 
#>  4         4 <POLYGON ((1288054 1348021, 1365975 1348021, 1365975 1416262…   NA 
#>  5         5 <POLYGON ((1365975 1348021, 1443895 1348021, 1443895 1416262…   NA 
#>  6         6 <POLYGON ((1443895 1348021, 1521815 1348021, 1521815 1416262…  753.
#>  7         7 <POLYGON ((1521815 1348021, 1599735 1348021, 1599735 1416262… 5731.
#>  8         8 <POLYGON ((1599735 1348021, 1677656 1348021, 1677656 1416262… 8000.
#>  9         9 <POLYGON ((1677656 1348021, 1755576 1348021, 1755576 1416262…   NA 
#> 10        10 <POLYGON ((1755576 1348021, 1833496 1348021, 1833496 1416262…   NA 
#> # ℹ more rows
```

### Cleanup

Always close the connection when finished.

``` r

ddbs_stop_conn(conn)
```
