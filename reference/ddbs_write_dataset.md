# Write spatial dataset to disk

Writes spatial data to disk using DuckDB's `COPY` command for Parquet
and GDAL spatial formats, or as a native DuckDB database for `.duckdb`,
`.db`, and `.ddb` paths. Format is auto-detected from file extension for
common formats, or can be specified explicitly via `gdal_driver`.

## Usage

``` r
ddbs_write_dataset(
  data,
  path,
  gdal_driver = NULL,
  conn = NULL,
  overwrite = FALSE,
  crs = NULL,
  layer = NULL,
  options = list(),
  partitioning = if (inherits(data, c("tbl_lazy", "duckspatial_df")))
    dplyr::group_vars(data) else NULL,
  parquet_compression = NULL,
  parquet_row_group_size = NULL,
  geoparquet_version = NULL,
  sort = NULL,
  layer_creation_options = NULL,
  quiet = FALSE,
  duckdb_storage_version = duckspatial_storage_default()
)
```

## Arguments

- data:

  A `duckspatial_df`, `tbl_lazy` (DuckDB), or `sf` object.

- path:

  Path to output file.

- gdal_driver:

  GDAL driver name for writing spatial formats. If `NULL` (default), the
  driver is auto-detected from the file extension for common formats:

  - `.geojson`, `.json` → "GeoJSON"

  - `.shp` → "ESRI Shapefile"

  - `.gpkg` → "GPKG"

  - `.fgb` → "FlatGeobuf"

  - `.kml` → "KML"

  - `.gpx` → "GPX"

  - `.gml` → "GML"

  - `.sqlite` → "SQLite"

  For **non-standard file extensions** (e.g., `.dat`, `.xyz`) or to
  **explicitly override** auto-detection, specify the exact driver name
  as it appears in `ddbs_drivers()$short_name`. Examples:
  `gdal_driver = "GeoJSON"`, `gdal_driver = "ESRI Shapefile"`.

  **Note**: If you specify a driver that doesn't match the file
  extension (e.g., `path = "output.shp"` with
  `gdal_driver = "GeoJSON"`), a warning will be issued but your explicit
  driver choice will be honored (creating a GeoJSON file with `.shp`
  extension).

  The function validates that the specified driver is available and
  writable on your system. Note: `.parquet` and `.csv` files use native
  DuckDB writers and do not require a GDAL driver.

- conn:

  A connection object to a DuckDB database. Required when an input is a
  table name. If `NULL` (the default), the connection of a
  `duckspatial_df` input is used when there is one; otherwise the
  default connection from
  [`ddbs_default_conn()`](https://cidree.github.io/duckspatial/reference/ddbs_default_conn.md)
  is used.

- overwrite:

  Logical. If `TRUE`, overwrites the existing file. For multi-layer
  formats (GeoPackage, SQLite and DuckDB databases), a new layer is
  added to an existing file without needing `overwrite`, and
  `overwrite = TRUE` replaces only the layer named by `layer`, keeping
  the others.

- crs:

  Output CRS (e.g., "EPSG:4326"). Passed to GDAL as `SRS` option. For
  Parquet, sets the CRS recorded in the GeoParquet metadata. In both
  cases the CRS is only assigned, geometries are not reprojected (use
  [`ddbs_transform()`](https://cidree.github.io/duckspatial/reference/ddbs_transform.md)
  for that). If `NULL` (default), the CRS of `data` is used.

- layer:

  Name of the layer (GDAL formats with layers, such as GeoPackage) or of
  the table (DuckDB database output). If `NULL` (default), the file name
  without extension is used. Ignored for Parquet, CSV and single-layer
  formats that always use the file name (e.g. Shapefile).

- options:

  Named list of additional options passed to DuckDB's `COPY` statement.
  Names are DuckDB option names and values are scalars, or character
  vectors for options that take several values. They are added after
  (and override) the options built from the other arguments. Useful
  options include:

  - **Parquet**: `COMPRESSION_LEVEL` (e.g. `22` for `zstd`),
    `PARQUET_VERSION` (`"v1"` or `"v2"`), `ROW_GROUPS_PER_FILE`,
    `FILE_SIZE_BYTES`. See the [Parquet export
    docs](https://duckdb.org/docs/stable/data/parquet/overview).

  - **CSV**: `DELIMITER`, `HEADER`, `QUOTE`, `DATEFORMAT`. See the [CSV
    export
    docs](https://duckdb.org/docs/stable/sql/statements/copy#csv-options).

  - **GDAL formats**: `DATASET_CREATION_OPTIONS` (e.g.
    `c("VERSION=1.4")` for GeoPackage). See the [GDAL COPY
    docs](https://duckdb.org/docs/stable/core_extensions/spatial/gdal)
    and the creation options of each [GDAL vector
    driver](https://gdal.org/en/stable/drivers/vector/index.html).

  Ignored (with a warning) for DuckDB database output. See the [`COPY`
  statement docs](https://duckdb.org/docs/stable/sql/statements/copy)
  for all options.

- partitioning:

  Character vector of columns to partition by (Parquet/CSV only).

- parquet_compression:

  Compression codec for Parquet, such as `"snappy"` (DuckDB's default),
  `"zstd"`, `"gzip"`, `"lz4"` or `"uncompressed"`. Set the compression
  level with `options = list(COMPRESSION_LEVEL = ...)`.

- parquet_row_group_size:

  Row group size for Parquet.

- geoparquet_version:

  GeoParquet version to write (Parquet only). One of:

  - `"v1"`: GeoParquet 1.0.0 metadata, geometries stored as plain WKB.

  - `"v2"`: GeoParquet 2.0.0, geometries stored with the native Parquet
    `GEOMETRY` type and 2.0.0 metadata.

  - `"both"`: native Parquet `GEOMETRY` type and GeoParquet 1.0.0
    metadata, so readers that only understand GeoParquet 1.x can still
    read the file.

  - `"none"`: native Parquet `GEOMETRY` type with no GeoParquet
    metadata.

  If `NULL` (default), DuckDB's default is used (currently `"v1"`).
  Readers that do not support the native Parquet `GEOMETRY` type may
  fail on `"v2"`, `"both"` and `"none"` files. Ignored (with a warning)
  for other formats.

- sort:

  Spatial row order (Parquet only). `NULL` (default) keeps the current
  order; `"hilbert"` orders rows along a Hilbert curve over the extent
  of `data` (`ST_Hilbert()`), so nearby features are stored together.
  Combine with `geoparquet_version = "both"` (or `"v2"`) and a smaller
  `parquet_row_group_size` so readers can skip row groups outside a
  bounding box: the native `GEOMETRY` type stores the bounding box of
  each row group, so no extra bounding-box column is needed. GeoParquet
  1.0 files (`"v1"`, the default) have no geometry statistics, and
  readers read every row group. Writing is slower because the data is
  fully sorted. Ignored (with a warning) for other formats and for
  writes split into several files (partitioning, `PER_THREAD_OUTPUT`,
  `FILE_SIZE_BYTES`).

- layer_creation_options:

  Character vector of GDAL layer creation options as `"KEY=VALUE"`
  strings (e.g. `c("WRITE_BBOX=YES", "SPATIAL_INDEX=NO")`). Valid
  options depend on the driver. If `NULL` (default), `"WRITE_BBOX=YES"`
  is used.

- quiet:

  A logical value. If `TRUE`, suppresses any informational messages for
  this call. Defaults to `FALSE`, in which case messages follow the
  global verbosity set with
  [`ddbs_options()`](https://cidree.github.io/duckspatial/reference/ddbs_options.md).

- duckdb_storage_version:

  Storage compatibility for newly created persistent native DuckDB files
  (`.duckdb`, `.db`, `.ddb`). See
  <https://duckdb.org/docs/2.0/internals/storage> for more information
  on DuckDB storage versions and compatibility.

  - `"v2.0.0"` (**Default, Modern Storage**): Introduces lazy column
    metadata loading, enables `DICT_FSST` string compression by default,
    stores row deletions more compactly, and performs stronger
    corruption validation. Requires DuckDB \>= 2.0.0 to open the file.

  - `"v1.5.0"` (**Native Spatial Storage**): Preserves CRS metadata in
    native DuckDB `GEOMETRY` columns. Requires DuckDB \>= 1.5.0 to open
    the file.

  - `"v1.0.0"` (**Legacy Compatibility**): Creates files readable by
    older DuckDB versions (\>= 1.0.0). Persists CRS metadata in
    duckspatial-managed column comments (a convention not recognized by
    other spatial software).

  - `"latest"`: Use the highest storage version supported by your
    installed DuckDB engine.

  Other major version strings like `"v1.4.0"`, `"v1.3.0"`, etc., are
  also supported.

## Value

The `path` invisibly.

## Details

Persistent DuckDB database files created by duckspatial use **Modern
Storage** (`duckdb_storage_version = "v2.0.0"`) by default, which keeps
CRS metadata in native `GEOMETRY` columns. These files require DuckDB
\>= 2.0.0 to open. Use `duckdb_storage_version = "v1.5.0"` for files
readable by DuckDB \>= 1.5.0, or **Legacy Compatibility** (`"v1.0.0"`)
when the output must be readable by older DuckDB versions.

Any `COPY` option not covered by a dedicated argument (e.g. the Parquet
compression level) can be passed through `options`. To run your own SQL
on a `duckspatial_df` instead, get its connection with
[`dbplyr::remote_con()`](https://dbplyr.tidyverse.org/reference/remote_name.html)
and the name of its underlying table or view with
[`dbplyr::remote_name()`](https://dbplyr.tidyverse.org/reference/remote_name.html).

## References

This function is inspired by and builds upon the logic found in the
`duckdbfs` package (<https://github.com/cboettig/duckdbfs>),
particularly its `write_dataset` and `write_geo` functions. For advanced
features like cloud storage (S3) support, the `duckdbfs` package is
highly recommended.

## See also

[`ddbs_drivers()`](https://cidree.github.io/duckspatial/reference/ddbs_drivers.md)
to list all available GDAL drivers and formats.

## Examples

``` r
if (FALSE) { # \dontrun{
library(duckspatial)

# Read example data
path <- system.file("spatial/countries.geojson", package = "duckspatial")
ds <- ddbs_open_dataset(path)

# Write to a temporary directory
out_dir <- tempdir()

# Auto-detect format from extension
ddbs_write_dataset(ds, file.path(out_dir, "output.geojson"))
ddbs_write_dataset(ds, file.path(out_dir, "output.gpkg"))
ddbs_write_dataset(ds, file.path(out_dir, "output.parquet"))

# Write several layers to the same GeoPackage
gpkg_path <- file.path(out_dir, "layers.gpkg")
ddbs_write_dataset(ds, gpkg_path, layer = "countries")
ddbs_write_dataset(head(ds, 10), gpkg_path, layer = "first_countries")
sf::st_layers(gpkg_path)

# Explicit GDAL driver for non-standard extension
ddbs_write_dataset(ds, file.path(out_dir, "mydata.dat"), gdal_driver = "GeoJSON")

# See available drivers on your system
drivers <- ddbs_drivers()
writable <- drivers[drivers$can_create == TRUE, ]
head(writable)

# CRS override
ddbs_write_dataset(ds, file.path(out_dir, "output_3857.geojson"), crs = "EPSG:3857")

# Overwrite existing file
ddbs_write_dataset(ds, file.path(out_dir, "output.gpkg"), overwrite = TRUE)

# Extra COPY options: maximum zstd compression and Parquet v2
ddbs_write_dataset(
  ds,
  file.path(out_dir, "output_zstd.parquet"),
  parquet_compression = "zstd",
  options = list(COMPRESSION_LEVEL = 22, PARQUET_VERSION = "v2")
)

# GeoParquet 2.0 (native Parquet GEOMETRY type)
ddbs_write_dataset(ds, file.path(out_dir, "output_v2.parquet"), geoparquet_version = "v2")

# Hilbert-sorted GeoParquet; readers can skip row groups by bounding box
ddbs_write_dataset(ds, file.path(out_dir, "output_hilbert.parquet"),
  sort = "hilbert", geoparquet_version = "v2", parquet_row_group_size = 10000)

# CSV with a custom delimiter
ddbs_write_dataset(ds, file.path(out_dir, "output.csv"), options = list(DELIMITER = ";"))

# Several GDAL layer creation options
ddbs_write_dataset(
  ds,
  file.path(out_dir, "output_lco.gpkg"),
  layer_creation_options = c("WRITE_BBOX=YES", "SPATIAL_INDEX=NO")
)

# Clean up
unlink(file.path(out_dir, c(
  "output.geojson", "output.gpkg", "output.parquet",
  "mydata.dat", "output_3857.geojson", "layers.gpkg",
  "output_zstd.parquet", "output_v2.parquet", "output_hilbert.parquet",
  "output.csv", "output_lco.gpkg"
)))
} # }
```
