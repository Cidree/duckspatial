# Reading and writing large spatial data

{duckspatial} can process datasets that are larger than R’s memory:
files are read lazily by DuckDB, operations run inside DuckDB, and
results can be written back to disk without passing through R. This
vignette shows the typical workflow:

1.  Open a file lazily with
    [`ddbs_open_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_open_dataset.md).
2.  Process it inside DuckDB with `ddbs_*()` functions and {dplyr}
    verbs.
3.  Write the result to a file with
    [`ddbs_write_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_write_dataset.md),
    or to a DuckDB database with
    [`ddbs_write_table()`](https://cidree.github.io/duckspatial/reference/ddbs_write_table.md).

``` r

library(duckspatial)
library(dplyr)
```

We will write some files along the way; let’s keep them in a temporary
folder:

``` r

out_dir <- file.path(tempdir(), "duckspatial-io")
dir.create(out_dir, showWarnings = FALSE)
```

## Opening files

[`ddbs_open_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_open_dataset.md)
creates a `duckspatial_df` that points to a file, without reading it
into R. It supports any vector format that GDAL can read (GeoPackage,
Shapefile, GeoJSON, FlatGeobuf, …), plus GeoParquet, which DuckDB reads
natively:

``` r

countries_ddbs <- ddbs_open_dataset(
  system.file("spatial/countries.geojson", package = "duckspatial")
)
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/RtmprHkqDu/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.

countries_ddbs
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:4326 
#> # ● Geometry column: geom 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: -178.91 ymin: -89.9 xmax: 180 ymax: 83.652 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 8
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1024-azure:R 4.6.2/:memory:]
#>    OGC_FID CNTR_ID NAME_ENGL          ISO3_CODE CNTR_NAME FID   date       geom 
#>      <dbl> <chr>   <chr>              <chr>     <chr>     <chr> <date>     <wk_>
#>  1       0 AR      Argentina          ARG       Argentina AR    2021-01-01 <POL…
#>  2       1 AS      American Samoa     ASM       American… AS    2021-01-01 <POL…
#>  3       2 AT      Austria            AUT       Österrei… AT    2021-01-01 <POL…
#>  4       3 AQ      Antarctica         ATA       Antarcti… AQ    2021-01-01 <POL…
#>  5       4 AD      Andorra            AND       Andorra   AD    2021-01-01 <POL…
#>  6       5 AE      United Arab Emira… ARE       ????????… AE    2021-01-01 <POL…
#>  7       6 AF      Afghanistan        AFG       ????????… AF    2021-01-01 <POL…
#>  8       7 AG      Antigua and Barbu… ATG       Antigua … AG    2021-01-01 <POL…
#>  9       8 AI      Anguilla           AIA       Anguilla  AI    2021-01-01 <POL…
#> 10       9 AL      Albania            ALB       Shqipëria AL    2021-01-01 <POL…
#> # ℹ more rows
```

The CRS is detected from the file. If the file has no CRS, or a wrong
one, use the `crs` argument. For files with several layers (e.g. a
GeoPackage), choose one with `layer`.
[`ddbs_read_meta()`](https://cidree.github.io/duckspatial/reference/ddbs_read_meta.md)
lists the layers and their properties without opening the data:

``` r

meta <- ddbs_read_meta(
  system.file("spatial/countries.geojson", package = "duckspatial")
)

meta$layers[[1]]
#>        name feature_count
#> 1 countries           257
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       geometry_fields
#> 1 geom, Polygon, TRUE, WGS 84, EPSG, 4326, GEOGCS["WGS 84",DATUM["WGS_1984",SPHEROID["WGS 84",6378137,298.257223563,AUTHORITY["EPSG","7030"]],AUTHORITY["EPSG","6326"]],PRIMEM["Greenwich",0,AUTHORITY["EPSG","8901"]],UNIT["degree",0.0174532925199433,AUTHORITY["EPSG","9122"]],AXIS["Latitude",NORTH],AXIS["Longitude",EAST],AUTHORITY["EPSG","4326"]], +proj=longlat +datum=WGS84 +no_defs, {\n  "$schema": "https://proj.org/schemas/v0.5/projjson.schema.json",\n  "type": "GeographicCRS",\n  "name": "WGS 84",\n  "datum": {\n    "type": "GeodeticReferenceFrame",\n    "name": "World Geodetic System 1984",\n    "ellipsoid": {\n      "name": "WGS 84",\n      "semi_major_axis": 6378137,\n      "inverse_flattening": 298.257223563\n    }\n  },\n  "coordinate_system": {\n    "subtype": "ellipsoidal",\n    "axis": [\n      {\n        "name": "Geodetic latitude",\n        "abbreviation": "Lat",\n        "direction": "north",\n        "unit": "degree"\n      },\n      {\n        "name": "Geodetic longitude",\n        "abbreviation": "Lon",\n        "direction": "east",\n        "unit": "degree"\n      }\n    ]\n  },\n  "id": {\n    "authority": "EPSG",\n    "code": 4326\n  }\n}
#>                                                                                                                                                                                                                                                    fields
#> 1 CNTR_ID, NAME_ENGL, ISO3_CODE, CNTR_NAME, FID, date, String, String, String, String, String, Date, None, None, None, None, None, None, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
```

[`ddbs_drivers()`](https://cidree.github.io/duckspatial/reference/ddbs_drivers.md)
lists the GDAL drivers available in DuckDB, and whether they can be used
to read (`can_open`) and write (`can_create`) files:

``` r

ddbs_drivers() |>
  filter(short_name %in% c("GPKG", "ESRI Shapefile", "GeoJSON", "FlatGeobuf"))
#>       short_name      long_name can_create can_copy can_open
#> 1 ESRI Shapefile ESRI Shapefile       TRUE    FALSE     TRUE
#> 2        GeoJSON        GeoJSON       TRUE    FALSE     TRUE
#> 3           GPKG     GeoPackage       TRUE     TRUE     TRUE
#> 4     FlatGeobuf     FlatGeobuf       TRUE    FALSE     TRUE
#>                                          help_url
#> 1  https://gdal.org/drivers/vector/shapefile.html
#> 2    https://gdal.org/drivers/vector/geojson.html
#> 3       https://gdal.org/drivers/vector/gpkg.html
#> 4 https://gdal.org/drivers/vector/flatgeobuf.html
```

### Remote files

[`ddbs_open_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_open_dataset.md)
can also read files from a URL or from cloud storage (e.g. `s3://`),
using DuckDB’s `httpfs` extension. With GeoParquet, DuckDB only
downloads the parts of the file needed by the query, such as some
columns, or the row groups that pass a filter:

``` r

buildings <- ddbs_open_dataset("https://example.com/buildings.parquet")
```

### Data already in R

If the data is already in R as an `sf` object,
[`as_duckspatial_df()`](https://cidree.github.io/duckspatial/reference/as_duckspatial_df.md)
copies it to DuckDB. From there, the workflow is the same:

``` r

countries_ddbs <- as_duckspatial_df(countries_sf)
```

## Processing lazily

Every operation on a `duckspatial_df` runs inside DuckDB. Here we keep
the European countries, compute their area in an equal-area projection,
and add their centroids:

``` r

europe_ddbs <- countries_ddbs |>
  filter(ISO3_CODE %in% c(
    "ESP", "PRT", "FRA", "ITA", "DEU", "POL", "SWE", "NOR", "FIN", "GBR"
  )) |>
  ddbs_transform("EPSG:3035") |>
  ddbs_area(new_column = "area_m2") |>
  mutate(area_km2 = area_m2 / 1e6) |>
  select(NAME_ENGL, ISO3_CODE, area_km2)

europe_ddbs
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:3035 
#> # ● Geometry column: geom 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: 2.6367e+06 ymin: 1.5835e+06 xmax: 5.401e+06 ymax: 5.4108e+06 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 4
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1024-azure:R 4.6.2/:memory:]
#>    NAME_ENGL      ISO3_CODE area_km2 geom                                       
#>    <chr>          <chr>        <dbl> <wk_wkb>                                   
#>  1 Spain          ESP        493511. <POLYGON ((3367336 2324216, 3371029 231752…
#>  2 Finland        FIN        336323. <POLYGON ((5073774 5207018, 5065994 519080…
#>  3 France         FRA        540320. <POLYGON ((3799789 3135289, 3800998 312522…
#>  4 Italy          ITA        251665. <POLYGON ((4606152 2608175, 4604291 259860…
#>  5 Germany        DEU        357039. <POLYGON ((4283725 3525289, 4283896 352431…
#>  6 Norway         NOR        330746. <POLYGON ((5121980 5303619, 5129560 528845…
#>  7 Portugal       PRT         89259. <POLYGON ((2777974 1743032, 2731172 173115…
#>  8 Poland         POL        312485. <POLYGON ((4954962 3524884, 4988318 352504…
#>  9 United Kingdom GBR        221535. <POLYGON ((3655082 3195494, 3646809 319727…
#> 10 Sweden         SWE        447670. <POLYGON ((4967896 4811192, 4946338 480686…
```

Nothing has been loaded into R so far: printing shows only the first
rows.

### Caching intermediate results

Each `ddbs_*()` call stores its result in a temporary table, but the
{dplyr} verbs
([`filter()`](https://dplyr.tidyverse.org/reference/filter.html),
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html), …) are
only added to the query and run when the data is needed. If you reuse a
result several times,
[`ddbs_compute()`](https://cidree.github.io/duckspatial/reference/ddbs_compute.md)
runs the query once and stores the result in a temporary table:

``` r

europe_ddbs <- ddbs_compute(europe_ddbs)
```

### Controlling resources

By default, DuckDB uses all the cores of your machine and up to 80% of
the RAM. When the data does not fit in that memory, DuckDB writes
temporary data to disk. You can lower these limits for the default
connection with
[`ddbs_set_resources()`](https://cidree.github.io/duckspatial/reference/ddbs_set_resources.md):

``` r

ddbs_set_resources(ddbs_default_conn(), threads = 4, memory_limit_gb = 8)
```

[`ddbs_get_resources()`](https://cidree.github.io/duckspatial/reference/ddbs_set_resources.md)
returns the current limits, and
[`ddbs_sitrep()`](https://cidree.github.io/duckspatial/reference/ddbs_sitrep.md)
prints a summary of the options and of the default connection:

``` r

ddbs_sitrep()
#> 
#> ── duckspatial Status Report ───────────────────────────────────────────────────
#> 
#> ── Global Options ──
#> 
#> • Output Type: "sf"
#> • Mode: "duckspatial (default)"
#> • DuckDB Storage Version: "v2.0.0"
#> • Verbosity: "info"
#> 
#> ── Default Connection ──
#> 
#> ✔ Active DuckDB connection found.
```

## Writing files

[`ddbs_write_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_write_dataset.md)
writes a `duckspatial_df` (or an `sf` object) to a file. The format is
guessed from the file extension. The data is written by DuckDB directly,
without passing through R.

### GeoParquet

GeoParquet is the recommended format for large datasets: it is
compressed, it stores the CRS, it is fast to read and write, and it can
be read by most GIS software.

``` r

europe_path <- file.path(out_dir, "europe.parquet")

ddbs_write_dataset(europe_ddbs, europe_path, overwrite = TRUE)
```

Reading it back:

``` r

ddbs_open_dataset(europe_path)
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:3035 
#> # ● Geometry column: geom 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: 2.6367e+06 ymin: 1.5835e+06 xmax: 5.401e+06 ymax: 5.4108e+06 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 4
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1024-azure:R 4.6.2/:memory:]
#>    NAME_ENGL      ISO3_CODE area_km2 geom                                       
#>    <chr>          <chr>        <dbl> <wk_wkb>                                   
#>  1 Spain          ESP        493511. <POLYGON ((3367336 2324216, 3371029 231752…
#>  2 Finland        FIN        336323. <POLYGON ((5073774 5207018, 5065994 519080…
#>  3 France         FRA        540320. <POLYGON ((3799789 3135289, 3800998 312522…
#>  4 Italy          ITA        251665. <POLYGON ((4606152 2608175, 4604291 259860…
#>  5 Germany        DEU        357039. <POLYGON ((4283725 3525289, 4283896 352431…
#>  6 Norway         NOR        330746. <POLYGON ((5121980 5303619, 5129560 528845…
#>  7 Portugal       PRT         89259. <POLYGON ((2777974 1743032, 2731172 173115…
#>  8 Poland         POL        312485. <POLYGON ((4954962 3524884, 4988318 352504…
#>  9 United Kingdom GBR        221535. <POLYGON ((3655082 3195494, 3646809 319727…
#> 10 Sweden         SWE        447670. <POLYGON ((4967896 4811192, 4946338 480686…
```

`parquet_compression` and `parquet_row_group_size` control the
compression codec (e.g. `"zstd"`, `"snappy"`) and the number of rows per
row group.

### Partitioned datasets

For very large datasets, it is common to split the data into several
Parquet files, one folder per value of a column (*Hive partitioning*).
Queries that filter by that column then only need to read the relevant
files. With
[`ddbs_write_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_write_dataset.md),
use the `partitioning` argument, or group the data with
[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html):

``` r

points_ddbs <- ddbs_open_dataset(
  system.file("spatial/points.gpkg", package = "duckspatial")
)

points_path <- file.path(out_dir, "points.parquet")

points_ddbs |>
  group_by(class) |>
  ddbs_write_dataset(points_path, overwrite = TRUE)

list.files(points_path, recursive = TRUE)
#> [1] "class=A/data_0.parquet" "class=B/data_0.parquet" "class=C/data_0.parquet"
```

To open all the files together, use a glob pattern and
`parquet_hive_partitioning = TRUE`, which adds the partitioning column
back to the data:

``` r

ddbs_open_dataset(
  file.path(points_path, "**", "*.parquet"),
  parquet_hive_partitioning = TRUE
) |>
  count(class)
#> # A query:  ?? x 2
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1024-azure:R 4.6.2/:memory:]
#>   class     n
#>   <chr> <dbl>
#> 1 C       316
#> 2 B       347
#> 3 A       337
```

### Other formats

Any other format with a GDAL driver that can create files is also
supported. For extensions that are not recognised, pass the driver name
with `gdal_driver`:

``` r

ddbs_write_dataset(
  europe_ddbs,
  file.path(out_dir, "europe.gpkg"),
  overwrite = TRUE
)
```

## Persistent DuckDB databases

Instead of files, you can store the data in a DuckDB database file. This
is convenient when you have several related tables, or when you want to
run SQL queries on them later. Create a connection to a `.duckdb` file
and write tables to it with
[`ddbs_write_table()`](https://cidree.github.io/duckspatial/reference/ddbs_write_table.md):

``` r

db_path <- file.path(out_dir, "europe.duckdb")

conn <- ddbs_create_conn(db_path)
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/RtmprHkqDu/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.

ddbs_write_table(conn, europe_ddbs, "europe", overwrite = TRUE)
#> Warning: Imported via collection (materialized to R, then uploaded)
ddbs_write_table(conn, points_ddbs, "points", overwrite = TRUE)
#> Warning: Imported via collection (materialized to R, then uploaded)

ddbs_list_tables(conn)
#>   table_schema table_name table_type is_spatial geometry_column       crs
#> 1         main     europe BASE TABLE       TRUE            geom EPSG:3035
#> 2         main     points BASE TABLE       TRUE            geom EPSG:4326
#>   geometry_type
#> 1          <NA>
#> 2          <NA>

ddbs_stop_conn(conn)
```

Both `europe_ddbs` and `points_ddbs` live in another connection (the
default one), so {duckspatial} has to copy them to `conn`. `points_ddbs`
is a view that reads a file, so its query is simply recreated in `conn`
and the data never passes through R. `europe_ddbs`, however, is a
temporary table that only exists in the default connection, so it is
collected into R and then uploaded. For large data, avoid this round
trip by working directly in the persistent connection: open the files
with `ddbs_open_dataset(..., conn = conn)`, so that every intermediate
table is created there.

The database file can be reopened in another session with
[`ddbs_open_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_open_dataset.md),
choosing the table with `layer`:

``` r

ddbs_open_dataset(db_path, layer = "europe")
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/RtmprHkqDu/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.
#> # A duckspatial lazy spatial table
#> # ● CRS: EPSG:3035 
#> # ● Geometry column: geom 
#> # ● Geometry type: POLYGON 
#> # ● Bounding box: xmin: 2.6367e+06 ymin: 1.5835e+06 xmax: 5.401e+06 ymax: 5.4108e+06 
#> # Data backed by DuckDB (dbplyr lazy evaluation)
#> # Use ddbs_collect() or st_as_sf() to materialize to sf
#> #
#> # A query:  ?? x 4
#> # Database: DuckDB 2.0.1 [unknown@Linux 7.0.0-1024-azure:R 4.6.2//tmp/RtmprHkqDu/duckspatial-io/europe.duckdb]
#>    NAME_ENGL      ISO3_CODE area_km2 geom                                       
#>    <chr>          <chr>        <dbl> <wk_wkb>                                   
#>  1 Spain          ESP        493511. <POLYGON ((3367336 2324216, 3371029 231752…
#>  2 Finland        FIN        336323. <POLYGON ((5073774 5207018, 5065994 519080…
#>  3 France         FRA        540320. <POLYGON ((3799789 3135289, 3800998 312522…
#>  4 Italy          ITA        251665. <POLYGON ((4606152 2608175, 4604291 259860…
#>  5 Germany        DEU        357039. <POLYGON ((4283725 3525289, 4283896 352431…
#>  6 Norway         NOR        330746. <POLYGON ((5121980 5303619, 5129560 528845…
#>  7 Portugal       PRT         89259. <POLYGON ((2777974 1743032, 2731172 173115…
#>  8 Poland         POL        312485. <POLYGON ((4954962 3524884, 4988318 352504…
#>  9 United Kingdom GBR        221535. <POLYGON ((3655082 3195494, 3646809 319727…
#> 10 Sweden         SWE        447670. <POLYGON ((4967896 4811192, 4946338 480686…
```

### CRS and storage versions

The CRS of the tables is kept in the database file. How it is stored
depends on the DuckDB storage version, set with the
`duckdb_storage_version` argument of
[`ddbs_create_conn()`](https://cidree.github.io/duckspatial/reference/ddbs_create_conn.md)
(default `"v2.0.0"`):

- **v1.5.0 or later**: the CRS is stored natively in the `GEOMETRY`
  column type. Other software that reads DuckDB files (QGIS, GDAL, other
  DuckDB clients) will also read it.
- **Older versions**: DuckDB cannot store the CRS, so {duckspatial}
  stores it as a comment on the geometry column. Only {duckspatial}
  reads this comment.

Use an older storage version only if the file must be read by an older
version of DuckDB. See the [DuckDB storage
documentation](https://duckdb.org/docs/internals/storage) for the
compatibility of each version.

## Spatial sorting

Both Parquet files and DuckDB tables store rows in blocks called *row
groups*, and keep a summary of each one: the minimum and maximum of
every column, which for a geometry column is a bounding box. When a
query filters by location (e.g. “the points inside this area”), any row
group whose bounding box does not touch the area is skipped without
being read.

This only helps if nearby features are stored together. If rows are in
random order, every row group contains features from all over the map,
so every bounding box covers almost the whole extent and nothing can be
skipped. Sorting the rows spatially fixes this. A [Hilbert
curve](https://en.wikipedia.org/wiki/Hilbert_curve) is a line that
passes through every part of the space, so that features close along the
curve are also close on the map. `sort = "hilbert"` orders rows by their
position along this curve (DuckDB’s `ST_Hilbert()`), so each row group
covers a small, compact area.

The plot shows 1,000 random points joined by a line in the order they
are stored: first as they were created, then after sorting with
`ddbs_write_table(..., sort = "hilbert")`. Each colour is a block of 100
consecutive rows, like a small row group:

``` r

set.seed(42)
pts_sf <- sf::st_as_sf(
  data.frame(id = 1:1000, x = runif(1000), y = runif(1000)),
  coords = c("x", "y"), crs = 3857
)

conn <- ddbs_create_conn("memory")
ddbs_write_table(conn, pts_sf, "pts_sorted", sort = "hilbert")
pts_sorted <- ddbs_read_table(conn, "pts_sorted")
ddbs_stop_conn(conn)

plot_order <- function(x, main) {
  xy <- sf::st_coordinates(x)
  block <- (seq_len(nrow(xy)) - 1) %/% 100 + 1
  plot(xy, type = "l", col = "grey85", axes = FALSE,
       xlab = "", ylab = "", main = main, asp = 1)
  points(xy, pch = 20, col = hcl.colors(10, "Dark 3")[block])
}

op <- par(mfrow = c(1, 2), mar = c(1, 1, 2, 1))
plot_order(pts_sf, "Original order")
plot_order(pts_sorted, "Hilbert order")
```

![](io_large_data_files/figure-html/hilbert-plot-1.png)

``` r

par(op)
```

With the original order, every block is spread over the whole square, so
its bounding box is the whole square. With the Hilbert order, each block
covers only one small part of it.

### GeoParquet

[`ddbs_write_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_write_dataset.md)
accepts `sort = "hilbert"` when writing a single Parquet file:

``` r

ddbs_write_dataset(
  buildings_ddbs,
  "buildings.parquet",
  sort = "hilbert",
  geoparquet_version = "both",
  parquet_row_group_size = 10000
)
```

Two other arguments matter here:

- `geoparquet_version = "both"` (or `"v2"`) stores geometries with the
  native Parquet `GEOMETRY` type, which keeps a bounding box for each
  row group. Readers such as DuckDB use it to skip row groups. `"both"`
  also writes GeoParquet 1.0 metadata, so readers that only understand
  GeoParquet 1.x can still find the geometry column, but some older
  readers cannot read the native type yet. With DuckDB’s default
  (GeoParquet 1.0, plain WKB) there are no geometry statistics, so every
  row group is read. You don’t need to add a bounding-box column to the
  data: with the native type it makes the file larger without skipping
  more row groups.
- `parquet_row_group_size` sets the number of rows per row group.
  Smaller row groups cover smaller areas, so a filter can skip more of
  the file, but they make the file slightly larger.

The order is lost when the output is split into several files, so `sort`
is ignored (with a warning) with `partitioning` or the options that
split the output.

### DuckDB tables

DuckDB keeps the same bounding boxes for the row groups of its own
tables, so
[`ddbs_write_table()`](https://cidree.github.io/duckspatial/reference/ddbs_write_table.md)
also accepts `sort = "hilbert"`. To see the effect, we create one
million random points in a DuckDB connection and store them twice,
unsorted and sorted:

``` r

conn <- ddbs_create_conn("memory")

invisible(DBI::dbExecute(conn, "
  CREATE TABLE pts AS
  SELECT range AS id,
         ST_Point(random() * 360 - 180, random() * 180 - 90)::GEOMETRY('EPSG:4326') AS geom
  FROM range(1000000)
"))

pts <- dplyr::tbl(conn, "pts")
ddbs_write_table(conn, pts, "pts_unsorted")
ddbs_write_table(conn, pts, "pts_hilbert", sort = "hilbert")
```

Now we count the points inside a small box in each table.
`EXPLAIN ANALYZE` reports how many row groups DuckDB had to read:

``` r

query <- "
  SELECT COUNT(*) AS n FROM {tbl}
  WHERE ST_Intersects(geom, ST_MakeEnvelope(-5, 35, 5, 45))
"

row_groups_scanned <- function(tbl) {
  plan <- DBI::dbGetQuery(conn, paste("EXPLAIN ANALYZE", glue::glue(query)))[[2]]
  regmatches(plan, regexpr("Row Groups Scanned: [0-9]+ / [0-9]+", plan))
}

for (tbl in c("pts_unsorted", "pts_hilbert")) {
  time <- system.time(n <- DBI::dbGetQuery(conn, glue::glue(query))$n)
  cat(tbl, ":", n, "points |", row_groups_scanned(tbl), "|",
      round(time[["elapsed"]], 3), "seconds\n")
}
#> pts_unsorted : 1586 points | Row Groups Scanned: 9 / 9 | 0.047 seconds
#> pts_hilbert : 1586 points | Row Groups Scanned: 2 / 9 | 0.009 seconds
```

Both tables return the same points, but the sorted table only reads the
row groups around the box, and the query is much faster. The difference
grows with the size of the data.

[`ddbs_filter()`](https://cidree.github.io/duckspatial/reference/ddbs_filter.md)
takes advantage of the sort too: before testing the predicate, it keeps
only the features whose bounding box intersects the extent of `y`, and
DuckDB checks that against the bounding box of each row group:

``` r

pts_hilbert <- as_duckspatial_df(dplyr::tbl(conn, "pts_hilbert"))
box <- ddbs_make_envelope(-5, 35, 5, 45, conn = conn)

ddbs_filter(pts_hilbert, box, mode = "sf")
#> Simple feature collection with 1586 features and 1 field
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: -4.995688 ymin: 35.00256 xmax: 4.999372 ymax: 44.99996
#> Geodetic CRS:  WGS 84
#> First 10 features:
#>        id                         geom
#> 1   20572  POINT (-0.2578186 44.86186)
#> 2  244071 POINT (-0.02911819 44.67377)
#> 3  179431  POINT (-0.3530597 44.81057)
#> 4  477908  POINT (-0.4205294 44.79497)
#> 5  928771  POINT (-0.5197712 44.70926)
#> 6  810442  POINT (-0.8904702 44.99854)
#> 7  570755   POINT (-1.368811 44.96926)
#> 8  669816    POINT (-1.307305 44.9122)
#> 9  506048   POINT (-1.068694 44.81874)
#> 10 992366  POINT (-0.9509138 44.80642)

ddbs_stop_conn(conn)
```

If you filter with
[`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html)
instead, add `ST_Intersects_Extent()` with the same geometry before
`ST_Intersects()`, as in
`filter(x, ST_Intersects_Extent(geom, box), ST_Intersects(geom, box))`.
Datasets opened with
[`ddbs_open_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_open_dataset.md),
and the results of most duckspatial functions, are views, and DuckDB
can’t use the row-group bounding boxes for `ST_Intersects()` through a
view, but it can for `ST_Intersects_Extent()`.

If you only need one area of a large file, you can also filter it when
opening it. With `spatial_filter_box` (or `spatial_filter`, a WKB
geometry),
[`ddbs_open_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_open_dataset.md)
puts the filter directly on the file scan, so DuckDB skips the row
groups outside the box. For a remote file, those row groups are never
downloaded. GeoParquet 1.1 files written by other tools (e.g. Overture
Maps) often store plain WKB with a bounding-box column declared in their
metadata (`covering`).
[`ddbs_open_dataset()`](https://cidree.github.io/duckspatial/reference/ddbs_open_dataset.md)
then also compares that column with the filter, so DuckDB can skip row
groups in these files too:

``` r

iberia <- ddbs_open_dataset(
  "points_hilbert.parquet",
  spatial_filter_box = c(-10, 35, 5, 44)
)
```

### When to use it

Sorting is worth it for large datasets that will be queried by location
later, especially when they are written once and read many times. It is
not worth it for small datasets, for data that is always read in full,
or for a file that is written once and read once: writing is slower,
because the whole dataset has to be sorted first. `sort` is ignored with
`ddbs_write_table(temp_view = TRUE)`, because Arrow views have no row
group summaries.

## Which format should I use?

| Format | When to use it |
|----|----|
| GeoParquet | Large datasets, data you want to share, input for other tools. Fast and compressed. |
| Partitioned GeoParquet | Very large datasets that are usually queried by one column (e.g. region, year). |
| DuckDB database | Several related tables, intermediate results, SQL workflows. |
| GeoPackage / Shapefile / GeoJSON | Small datasets, or when the receiving software requires them. |

For large GeoParquet files and DuckDB tables that are usually queried by
location, add `sort = "hilbert"` (see [Spatial
sorting](#spatial-sorting)).
