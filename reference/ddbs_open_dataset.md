# Open spatial dataset lazily via DuckDB

Reads spatial data directly from disk using DuckDB's spatial extension
or native Parquet reader, returning a `duckspatial_df` object for lazy
processing.

## Usage

``` r
ddbs_open_dataset(
  path,
  crs = NULL,
  layer = NULL,
  geom_col = NULL,
  conn = NULL,
  parquet_binary_as_string = NULL,
  parquet_file_row_number = NULL,
  parquet_filename = NULL,
  parquet_hive_partitioning = NULL,
  parquet_union_by_name = NULL,
  parquet_encryption_config = NULL,
  read_shp_mode = c("ST_ReadSHP", "GDAL"),
  read_osm_mode = c("GDAL", "ST_ReadOSM"),
  shp_encoding = NULL,
  spatial_filter = NULL,
  spatial_filter_box = NULL,
  gdal_keep_wkb = NULL,
  gdal_max_batch_size = NULL,
  gdal_sibling_files = NULL,
  gdal_allowed_drivers = NULL,
  gdal_open_options = NULL,
  gdal_spatial_filter = lifecycle::deprecated(),
  gdal_spatial_filter_box = lifecycle::deprecated()
)
```

## Arguments

- path:

  Path to spatial file. Supports Parquet (`.parquet`, with optional
  GeoParquet metadata), GeoJSON, GeoPackage, Shapefile, FlatGeoBuf, OSM
  PBF, DuckDB database files (`.duckdb`, `.db`, and `.ddb`), and other
  GDAL-supported formats.

- crs:

  Coordinate reference system. Can be an EPSG code (e.g., 4326), a CRS
  string, or an `sf` crs object. If `NULL` (default), attempts to
  auto-detect from the file, including native DuckDB CRS metadata and
  duckspatial-managed column-comment metadata for compatibility
  `.duckdb` files.

- layer:

  Layer name or index to read (ST_Read). For DuckDB database files, this
  is required and specifies the table name to read. Default is NULL
  (first layer for ST_Read, with a warning naming it when the file has
  more than one layer).

- geom_col:

  Name of the geometry column. Default is `NULL`, which attempts
  auto-detection.

- conn:

  DuckDB connection to use. If NULL, uses the default connection.

- parquet_binary_as_string:

  Logical. (Parquet) If TRUE, load binary columns as strings.

- parquet_file_row_number:

  Logical. (Parquet) If TRUE, include a `file_row_number` column.

- parquet_filename:

  Logical. (Parquet) If TRUE, include a `filename` column.

- parquet_hive_partitioning:

  Logical. (Parquet) If TRUE, interpret path as Hive partitioned.

- parquet_union_by_name:

  Logical. (Parquet) If TRUE, unify columns by name.

- parquet_encryption_config:

  Not supported yet. Must be `NULL`.

- read_shp_mode:

  Mode for reading Shapefiles. "ST_ReadSHP" (default, fast native
  reader) or "GDAL" (ST_Read).

- read_osm_mode:

  Mode for reading OSM PBF files. "GDAL" (default, ST_Read) or
  "ST_ReadOSM" (fast native reader, no geometry).

- shp_encoding:

  Encoding for Shapefiles when using "ST_ReadSHP" (e.g., "UTF-8",
  "ISO-8859-1").

- spatial_filter:

  Optional WKB geometry (as raw vector or hex string). Only rows whose
  geometry intersects it are kept. Works for Parquet and for files read
  with ST_Read (see Details).

- spatial_filter_box:

  Optional bounding box as a numeric vector `c(xmin, ymin, xmax, ymax)`.
  Only rows whose bounding box intersects it are kept. Works for Parquet
  and for files read with ST_Read (see Details).

- gdal_keep_wkb:

  Logical. If TRUE, return WKB blobs instead of GEOMETRY type (ST_Read
  only).

- gdal_max_batch_size:

  Integer. Maximum batch size for reading (ST_Read only).

- gdal_sibling_files:

  Character vector. List of sibling files (ST_Read only).

- gdal_allowed_drivers:

  Character vector. List of allowed GDAL drivers (ST_Read only).

- gdal_open_options:

  Character vector. Driver-specific open options (ST_Read only).

- gdal_spatial_filter, gdal_spatial_filter_box:

  **\[deprecated\]** Use `spatial_filter` and `spatial_filter_box`
  instead.

## Value

A `duckspatial_df` object, or a lazy `tbl_duckdb_connection` when no
geometry column is found (e.g. a non-spatial Parquet or CSV file).

## Details

`spatial_filter` and `spatial_filter_box` are applied lazily as a
`WHERE` clause directly on the file scan, so the dataset only contains
the rows in that area:

- With `ST_Read()` (GDAL formats), DuckDB pushes the filter down to
  GDAL, which can use the format's spatial index (e.g. the R-tree of a
  GeoPackage).

- With Parquet files that use the native geometry type (e.g. written
  with `ddbs_write_dataset(geoparquet_version = "v2")`), DuckDB skips
  the row groups whose bounding box is outside the filter. This works
  best when rows are spatially sorted (`sort = "hilbert"`), and for
  remote files the skipped row groups are never downloaded. GeoParquet
  1.0 files are filtered too, but every row group is read, unless the
  file declares a bounding-box column (GeoParquet 1.1 `covering`, as in
  Overture Maps files): the filter is then also checked against that
  column, which lets DuckDB skip row groups.

They are ignored (with a warning) for Shapefiles read with
`read_shp_mode = "ST_ReadSHP"` and for DuckDB database files.

## References

This function is inspired by the dataset opening logic in the `duckdbfs`
package (<https://github.com/cboettig/duckdbfs>).
