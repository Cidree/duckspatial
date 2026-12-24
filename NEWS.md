
# development version

## BREAKING CHANGES

* `ddbs_write_dataset()`: `layer` now defaults to `NULL`, which uses the file name without extension, and it also sets the layer name for GDAL formats such as GeoPackage. DuckDB database files written without `layer` now get a table named after the file instead of `"spatial"` (#201).

* Confirmations of successful operations (`"Query successful"`, `"Table … successfully imported"`, `"spatial extension loaded"`, `"Written to …"`, etc.) are no longer shown by default; set `ddbs_options(verbosity = "debug")` to see them. The undocumented `duckspatial.debug` option is superseded by `verbosity = "debug"` (#81).

* `ddbs_open_dataset()`: removed `gdal_sequential_layer_scan`, which DuckDB's `ST_Read()` no longer supports (#221).

## NEW FEATURES

* `ddbs_create_index()`: creates an R-tree index on a geometry column of a table, also a temporary one, so that selective spatial queries such as `ddbs_filter()` and `ddbs_join()` only read the matching rows. `ddbs_write_table()` gains `index = TRUE` to create it when writing the table. For 5 million points in a database file, filtering with a small box takes 45 ms instead of 340 ms, and joining with 200 small polygons 18 ms instead of 360 ms (#235).

* duckspatial now exports a documented developer API so other packages can build on it without `:::`: input helpers (`.ddbs_normalize_input()`, `.ddbs_resolve_conn()`, `.ddbs_get_query_list()`, …), SQL and output helpers (`.ddbs_sql_ident()`, `.ddbs_sql_geom()`, `.ddbs_handle_query()`, `.ddbs_create_table()`, …), assertions (`.ddbs_assert_*()`) and the `new_duckspatial_df()` constructor. See `vignette("extending-duckspatial")` (#214).

## PERFORMANCE

* `ddbs_open_dataset()` opens files 3 to 4 times faster: it opens the file fewer times to read its columns and CRS, and no longer re-creates the SQL macros on every call. With a 200,000-point file, a GeoParquet opens in 12 ms instead of 48 ms, and a GeoJSON, which GDAL parses in full each time it is opened, in 0.6 s instead of 2.3 s. `ddbs_load()`, and so `ddbs_write_dataset()`, also skip the macros when the connection already has them.

* `ddbs_filter()` applies `ST_Intersects()` directly on the Parquet scan when `x` is a Parquet dataset from `ddbs_open_dataset()`, not transformed since, and `y` is a single geometry, so DuckDB skips the row groups outside `y`. With `predicate = "intersects"` it is as fast as `ddbs_open_dataset(spatial_filter = ...)`: for 4 million Hilbert-sorted points and a 4,096-segment polygon (608,346 matches), 0.4 s instead of 2.3 s. The other predicates that imply an intersection (`"within"`, `"touches"`, …) use it as a pre-filter (#234).

## BUG FIXES

* Operations on inputs from two different DuckDB databases no longer read the wrong data. When a table with the same name existed in both, e.g. `ddbs_join(as_duckspatial_df("pts", conn1), as_duckspatial_df("pts", conn2))`, the second input was read from the first connection. Inputs are now imported from their own database. The import through an Arrow stream, which never worked, is removed.

* `as_duckspatial_df()` and every `ddbs_*()` function now detect the geometry column of a `dplyr::tbl()` when it is not named `geometry` or `geom` (e.g. `shape`); previously they assumed `geom`, so `ddbs_collect()` returned a tibble and operations failed with a Binder Error.

* `ddbs_join()`, `ddbs_filter()` and `ddbs_predicate()` with `"dwithin"` now check that `distance` is a single non-negative number; previously any value was written into the SQL query.

* Column names containing a double quote (`"`) no longer break `ddbs_glimpse()`, `ddbs_read_table()` on Arrow views, the `...` columns of `ddbs_point()`, and the `coords` and `wkt` arguments of `ddbs_as_points()` and `as_duckspatial_df()`.

* `ddbs_open_dataset()` now reads the CRS of the layer given in `layer` from the file metadata; previously it always read the CRS of the first layer.

* `ddbs_generate_points()` accepts `n` and `seed` written in scientific notation, such as `n = 1e6`, which failed with a Binder Error. `n` must now be a non-negative whole number and `seed` a whole number.

* Values written into SQL are now always escaped: `ddbs_install()` and `ddbs_load()` refuse `extension` names that are not bare identifiers, `.ddbs_sql_table()` only returns names unchanged when they are well-formed quoted identifiers (`"t"` or `"s"."t"`), and `ddbs_set_crs()`, `ddbs_crs()`, `ddbs_open_dataset(shp_encoding)` and `.ddbs_assert_col_exists()` quote the values they write into SQL. Values with quotes no longer break the query or run other SQL statements (#231).

* Spatial predicates with `sparse = FALSE` no longer fail when a value of the `id_y` column contains a single quote, such as `"Cote d'Ivoire"` (#230).

* `ddbs_write_table()` now keeps the geometry type and CRS when `data` is a plain `dplyr::tbl()` from another connection; previously the geometry was written as `BLOB` with no CRS (#225).

* `ddbs_open_dataset()`: `gdal_spatial_filter` and `gdal_spatial_filter_box` work again with DuckDB >= 2.0, where they failed with "Invalid named parameter". They are now applied as a `WHERE` clause that DuckDB pushes down to GDAL, instead of as `ST_Read()` parameters, which DuckDB removed. Invalid values now raise an error instead of being silently ignored, and the filters warn when ignored with `read_shp_mode = "ST_ReadSHP"` (#221).

* `ddbs_open_dataset()`: data opened with `gdal_keep_wkb = TRUE` can now be collected and streamed with `nanoarrow`; `ddbs_collect()` and `as_nanoarrow_array_stream()` no longer wrap WKB `BLOB` geometry columns in `ST_AsWKB()`, which failed with DuckDB >= 2.0.

* `ddbs_crs()` and `ddbs_open_dataset()` now read the CRS from the declared `GEOMETRY('<crs>')` column type, so tables, views and files with no rows or only `NULL` geometries keep their CRS; previously it was read from the first non-`NULL` geometry and was lost.

* `ddbs_open_dataset()` now uses the primary geometry column declared in GeoParquet metadata, which need not be the first geometry column, and reads an explicit `crs: null` as an unknown CRS without warning. Thanks to @e-kotov for the original fix.
* On Windows, `ddbs_write_dataset()` now writes GDAL formats (GeoPackage, GeoJSON, Shapefile, …) with a single DuckDB thread. With duckdb >= 2.0, GDAL writes on several threads made R hang when exiting (duckdb/duckdb-r#2978).

* `ddbs_open_dataset()` can now open a DuckDB database file that is already open in the same session on Windows, where the open file is locked; previously it failed with "cannot open the connection".

* `mode` is now validated against `"duckspatial"` and `"sf"` in all functions, in `ddbs_options()` and for the `duckspatial.mode` option, with an error listing the valid values; previously any other string silently behaved as `"duckspatial"` (#197).
* Functions that take a table name in `x` or `y` now accept schema-qualified tables, either as `"schema.table"` or as `c(schema, table)`; previously the first was reported as missing and the second failed with "the condition has length > 1". `as_duckspatial_df()` also accepts `c(schema, table)` (#195).

* `name` now accepts a length-two character vector `c(schema, table)`, as documented; previously `assert_name()` rejected it. `ddbs_read_table()` also prints the schema-qualified name in its success message (#196).

* `ddbs_predicate()` (and its wrappers such as `ddbs_intersects()`), `ddbs_distance()` and `ddbs_azimuth()` now write the result to `name` and returns `TRUE` invisibly, as documented; previously `name` was ignored and no table was created (#202).

* `ddbs_write_dataset()` now renames an `OGC_FID` column to `OGC_FID_original` when writing GDAL formats, so data opened with `ddbs_open_dataset()` can be written back to formats such as GeoPackage or Shapefile (#200).

* `ddbs_open_dataset()` now records the resolved CRS on the geometry column, not only on the R object. Shapefiles read with `read_shp_mode = "ST_ReadSHP"` (the default) and datasets opened with a `crs` override previously lost their CRS when written to GeoParquet, which readers then took as `OGC:CRS84`. `ddbs_write_dataset()` now also writes the CRS of a `duckspatial_df` to GeoParquet when its column has none, and no longer ignores `crs` for Parquet output (it assigns the CRS without reprojecting) (#204).

* `ddbs_write_dataset()` now accepts several values in `layer_creation_options` and character vectors in `options` (e.g. `DATASET_CREATION_OPTIONS`); previously they failed with "the condition has length > 1". It also warns when `options` is given for DuckDB database output, where it is ignored (#149).

## DOCUMENTATION

* `ddbs_write_dataset()`: expanded the documentation of `options`, `parquet_compression` and `layer_creation_options`, with links to the DuckDB and GDAL docs and examples such as setting the Parquet compression level (#149).

* `ddbs_write_vector()`, `ddbs_register_vector()`, `ddbs_read_vector()`, `ddbs_startpoint()` and `ddbs_endpoint()` now return a warning on deprecation message.

## NEW FEATURES

* `ddbs_open_dataset()` now opens Parquet files with native GeoArrow geometry encoding, such as those written by `arrow::write_parquet()` with geoarrow or by GeoPandas with `geometry_encoding = "geoarrow"`. Geometries and their CRS are rebuilt lazily inside DuckDB; previously these files failed with an error.

* `ddbs_write_dataset()` gains `geoparquet_version` (`"v1"`, `"v2"`, `"both"` or `"none"`) to write GeoParquet 2.0 or the native Parquet `GEOMETRY` type. The default is still GeoParquet 1.0 (#184).

* `ddbs_write_dataset()` gains `sort = "hilbert"` to write Parquet rows in Hilbert curve order, so nearby features are stored together. With `geoparquet_version = "v2"`, bounding-box filters can skip whole row groups (#215).

* `ddbs_write_table()` gains `sort = "hilbert"` to store rows in Hilbert curve order. DuckDB keeps a bounding box per row group, so spatial filters on the table can skip row groups and run much faster.

* `ddbs_filter()` now first keeps only the features of `x` whose bounding box intersects the extent of `y` (except for `disjoint` and `dwithin`). DuckDB can check this against the bounding box of each row group, so on Hilbert-sorted tables and GeoParquet files `ddbs_filter()` reads only the row groups near `y` (#226).

* `ddbs_open_dataset()` gains `spatial_filter` and `spatial_filter_box`, which now also work for Parquet files. The filter is applied directly on the file scan, so with native-geometry Parquet (`geoparquet_version = "v2"`) DuckDB skips the row groups outside it, best with `sort = "hilbert"`. For GeoParquet 1.1 files that declare a bounding-box column (`covering`, as in Overture Maps), the filter is also checked against that column, so DuckDB can skip row groups of plain-WKB files too (#223). `gdal_spatial_filter` and `gdal_spatial_filter_box` are deprecated in favour of them (#228).

* `ddbs_options()` gains `verbosity` (`"quiet"`, `"info"` or `"debug"`) to control informational messages globally. The default `"info"` shows useful notes but not success confirmations; `quiet = TRUE` still silences a single call, and warnings are always shown (#81).

* `ddbs_write_dataset()` can now add layers to an existing GeoPackage, SQLite or DuckDB database file. `overwrite = TRUE` replaces only the target layer instead of the whole file.

* `ddbs_open_dataset()` now warns which layer is opened when a file has several layers and `layer` is not given.

* `ddbs_cluster_dbscan()`: assigns a cluster id to each geometry using the DBSCAN algorithm, optionally within groups.

* `ddbs_cluster_kmeans()`: assigns a cluster id to each geometry using the K-means algorithm, optionally within groups.

* `ddbs_make_grid()`: creates a regular grid of rectangular cells (as polygons or center points) covering the input geometries, from a cell size or a number of cells.

## ENHANCEMENTS

* `ddbs_list_tables()` now returns four new columns: is_spatial, geometry_column, crs, and geometry_type (#219).

# duckspatial 1.4.0

* Updated the `duckdb` dependency to v2.0.0 See <https://r.duckdb.org/news/index.html#duckdb-200>.

## NEW FEATURES

* `duckspatial` defaults storage is now v2.0.0 (see <https://duckdb.org/docs/2.0/internals/storage>).

* `ddbs_coverage_invalid_edges()`: returns the invalid edges in a polygonal coverage, which are edges that are not shared by two polygons (#191).

* `ddbs_coverage_union()`: union all geometries in a polygonal coverage into a single geometry (#191).

## BUG FIXES

* `ddbs_install()` now installs extensions that are not core DuckDB extensions (e.g. `h3`) from the community repository directly, instead of first trying a core download that always fails. With duckdb 2.0.0 on Windows, a failed extension download can crash the R session later on.

* `ddbs_distance()` (haversine and spheroid) and `ddbs_predicate(predicate = "dwithin")` on a geographic CRS now pass coordinates in [LONGITUDE, LATITUDE] order. With DuckDB v2.0 they returned distances of the wrong magnitude and missed `dwithin` matches (#109).
* Internal Spheroid functions (ST_Area_Spheroid, ST_Length_Spheroid, ...) are affected by a flip of the axis order to [LONGITUDE, LATITUDE] (#109).
* `ddbs_write_dataset()` after `distinct()` or `count()` on a table opened by name no longer writes the original, unfiltered table.
* `select()` now keeps track of a renamed geometry column (e.g. `select(x, geom2 = geometry)`).
* `mutate()` that reprojects the geometry column in place (e.g. with `ST_Transform`) now warns and sets the CRS to `NA`, instead of keeping the old, wrong CRS.
* `ddbs_transform()` now gives the standard "connection cannot be NULL" error when a table name is passed without a connection.
* `ddbs_crop()` now accepts a table name in `y`.
* The distance predicates (`ddbs_is_within_distance()`, `dwithin` in `ddbs_join()`/`ddbs_filter()`) on a geographic CRS now give an informative error for non-POINT geometries (including MULTIPOINT), instead of a raw DuckDB error.
* `ddbs_write_table()` can now write sf objects whose geometry column name needs quoting (e.g. `"my geom"`), and can overwrite an existing view.
* `ddbs_collect()` now honours the `duckspatial.output_type` option, like `collect()`, and `st_as_sf()` no longer fails when called with `as =`.
* `ddbs_transform()` now gives a clear error when `x` has no CRS.
* `ddbs_install()` and `ddbs_load()` check the connection before using it, so an invalid connection gives the package's error message.
* `ddbs_union_agg()` now works without `by`, unioning all geometries into one, as documented.
* `as_duckspatial_df()` on a data.frame (including `coords` and `wkt` input) now uploads it as a temporary table. Before, it left a permanent `temp_table_*` table in file-backed databases.
* The default `duckspatial.output_type` option is now `"sf"`, as documented, so `ddbs_options(output_type = getOption("duckspatial.output_type"))` no longer errors. `collect()` returns the same output as before, and `"duckspatial_df"` is still accepted as an alias for `"sf"`.
* Joins between two `duckspatial_df` whose geometry columns share a name no longer lose the geometry: the result keeps the geometry of `x` and drops the geometry column of `y`, as `sf::st_join()` does. Natural joins (`by = NULL`) are unchanged.
* `ddbs_write_table()` with a lazy table from the same connection now quotes the table name, so names like `"my-table"` work.
* Schema-qualified names given as a single string (e.g. `"main.table"`) now work in `ddbs_read_table()`, `ddbs_crs()`, `ddbs_glimpse()`, `as_duckspatial_df()` and `ddbs_register_table()`.
* File paths containing a single quote (e.g. `"it's.parquet"`) no longer break the generated SQL.
* `ddbs_open_dataset()` now errors when `parquet_encryption_config` is used with a Parquet file, instead of silently ignoring it.
* `ddbs_load()` now returns `TRUE` invisibly, as documented.
* When `x` and `y` come from two different connections and are both imported into a third one (`conn`), the imported view of `x` is no longer left behind.
* `ddbs_line_locate_point()` now errors when `x` and `y` have different CRSs, instead of returning a wrong fraction.
* The warning for a `dwithin` predicate without `distance` now says it uses `distance = 0` (it previously said "Using ST_Within").
* `ddbs_azimuth()` now gives a clear error for mixed geometry types, and documents that it is planar.
* `ddbs_has_z()` and `ddbs_has_m()` with `by_feature = FALSE` now check every feature, not only the first one.
* Functions with `by_feature = FALSE` that return a single value (e.g. `ddbs_xmax()`, `ddbs_has_z()`) now warn that `name` is ignored.
* `ddbs_force_3d()` and `ddbs_force_4d()` now quote the `var`, `var_z` and `var_m` column names, so names like `"my z"` work. A single number is still accepted.
* `ddbs_maximum_inscribed_circle()` validates `geom`, and `ddbs_quadkey(name = ...)` no longer requires the `quadkeyr` package.
* `ddbs_write_mbtiles()` writes `"fields": {}` instead of `[]` for layers without attributes.
* Documentation fixes: the `name` argument now describes the actual default (a `duckspatial_df` or `sf` result, depending on `mode`), `ddbs_generate_points()` generates `n` points in total within the bounding box of the whole input, and the `ddbs_x()`/`ddbs_y()` example no longer errors. `ddbs_write_dataset()` now documents v2.0.0 as the default storage version, and its examples write to `tempdir()`. `as_duckspatial_df()` documents that `coords` input with no `crs` is assumed to be in EPSG:4326. `ddbs_rotate()` explains that `by_feature = FALSE` rotates around the centroid of the whole dataset, and that `center_x`/`center_y` need `by_feature = TRUE`; its example no longer errors. The `conn` argument now describes the default connection, `ddbs_exterior_ring()` only supports POLYGON, and several other examples and descriptions were corrected.

## PERFORMANCE

* `ddbs_distance()` and `ddbs_azimuth()` with `mode = "sf"` no longer sort the n x m pairs before building the matrix; each value is written straight to its cell. For 100k x 100 points this is ~4x faster for planar distance, ~2x for azimuth and ~1.4x for haversine distance.

# duckspatial 1.3.0

## NEW FEATURES

* Updated the `duckdb` dependency to v1.5.6. See <https://r.duckdb.org/news/index.html#duckdb-156>.

* `ddbs_expand()`: expand the bounding box of geometries.

* `ddbs_default_conn()`: creates or returns the default duckdb connection used internally by the package (#154).

## PERFORMANCE

* Less fixed overhead on every call with sf input: `ddbs_register_table()` no longer runs a call to `register_geoarrow_extensions()`, which does not exist in duckdb >= 1.5 and always failed (~45 ms per sf input), and building the DuckDB CRS literal skips a slow `sf::st_crs(parameters = TRUE)` lookup when the CRS has an EPSG code (~10 ms -> ~4 ms per call).

## BUG FIXES

* Functions called with sf or data.frame input no longer leak the registered data: each call left one Arrow registration (or a registered data.frame) and its memory in the connection until the session ended.
* `ddbs_write_table()` is much faster: for sf input about 5x (1 million points: 6.3 s → 1.4 s, half the memory), and for a `duckspatial_df` or lazy table from the same connection about 100x (1 million rows: 5.4 s → 0.05 s), because the data no longer makes a round trip through R. `ddbs_write_dataset()` with sf input is about 2x faster.
* `ddbs_write_table()` and `ddbs_write_dataset()` can now write sf objects that mix XYZ, XY and EMPTY geometries (previously "Skipping beyond end of binary data").
* `ddbs_write_table()` now accepts a schema-qualified name as a single string (e.g. `"s1.t"`), and a failed write no longer leaves a partial table behind.
* `ddbs_filter()`, the predicate functions with `mode = "sf"` (`ddbs_intersects()`, `ddbs_within()`, …) and the dense (`sparse = FALSE`) predicates in duckspatial mode now put the spatial predicate in a join condition, so DuckDB uses its spatial join instead of a cross product over every pair of features. On 100,000 points and the 100 `nc` counties, `ddbs_filter()` goes from about 14 s to about 1 s, `ddbs_intersects(mode = "sf")` from about 15 s to about 1 s and the dense duckspatial predicate from about 29 s to about 2 s. The sparse `mode = "sf"` result is built from the matching pairs only, so it no longer allocates an n × m matrix in R. Two consequences: `ddbs_disjoint()` cannot use the spatial join (nearly every pair matches) and is somewhat slower on large inputs; and in the dense `mode = "sf"` matrix, rows whose geometry is SQL `NULL` are now `FALSE` instead of `NA`.
* Registering sf data in DuckDB is 3–4x faster and uses ~4x less memory (e.g. `as_duckspatial_df()` on 1 million points: 3.4 s → 0.8 s, 67 MB → 17 MB). This speeds up every `ddbs_*()` call with sf input. `ddbs_register_table()` no longer builds a chunk index for data that fits in a single Arrow chunk.
* Every `ddbs_*()` call that uses the default connection is faster by about 50–100 ms: `ddbs_default_conn()` no longer re-creates the package's 35 SQL macros on each call. The macros are created once, when the connection is created. If you set the internal `duckspatial_conn` option to your own connection, run `ddbs_load(conn)` to create the macros on it.
* `as_duckspatial_df()`, `ddbs_register_table()` and other functions that take an sf object no longer fail with "subscript out of bounds" on a 0-row sf. The result keeps the columns and the CRS.
* sf data larger than ~500 MB (registered in several Arrow chunks) could only be read once: a second query or `collect()` on the same object returned 0 rows. It can now be read any number of times.
* Fix `nanoarrow::as_nanoarrow_array_stream(..., native = TRUE)` to convert WKB
  geometry columns to native GeoArrow layouts such as `geoarrow.point`. Since
  the method was introduced, it had incorrectly returned `geoarrow.wkb`
  unchanged because its target schema was inferred from the existing WKB Arrow
  column ([#121](https://github.com/Cidree/duckspatial/pull/121)).
* `ddbs_filter()` no longer drops rows of `x` that are exact duplicates of another row, and now returns the matching rows in their original order (#156).
* `ddbs_distance()`, `ddbs_azimuth()` and the predicate functions (`ddbs_predicate()`, `ddbs_intersects()`, etc.) with `mode = "sf"` could return matrices with values in the wrong cells, because the cross join results were reshaped without an explicit row order (#155).
* `ddbs_*` functions and `print()` now respect dplyr verbs that have no `duckspatial_df` method (e.g. `distinct()`, `semi_join()`, `anti_join()`, `union_all()`). Previously they silently used the original, unmodified table (#159).
* `ddbs_area()`, `ddbs_length()`, `ddbs_perimeter()`, `ddbs_distance()` and the `dwithin` predicate (`ddbs_is_within_distance()`, `ddbs_join()`, `ddbs_filter()`) now compute planar results in the CRS's own units for projected CRSs not in metres (e.g. US survey feet), labelled as in `sf`; previously they returned `NaN`, mislabelled feet as metres, or found no `dwithin` matches. These functions and `ddbs_buffer()` now give an informative error when the input has no CRS, and WGS84 written as `"OGC:CRS84"` or `"WGS 84"` no longer triggers an accuracy warning (#161).
* `ddbs_read_meta()` now gives an informative error for files GDAL can't open (e.g. GeoParquet) or that don't exist, instead of silently returning an empty tibble. `ddbs_write_table()` on a `.parquet` path no longer emits a spurious "Could not auto-detect CRS from file" warning before its error (#166).
* `ddbs_quadkey()` no longer overwrites the input table when `x` is not in EPSG:4326, and now returns the correct quadkeys for such input. Previously, a table passed by name was replaced with lat/lon-swapped coordinates and no CRS, and all inputs returned wrong tiles (#164).
* `ddbs_contains()` and `ddbs_crosses()` are now exported. They were documented but missing from the package namespace.
* `group_by()` groups on a `duckspatial_df` are no longer lost after `mutate()`, `filter()`, `arrange()`, `select()` and other verbs. Previously a following `summarise()` silently collapsed all groups into a single row (#170).
* Column, table and schema names that contain spaces or are SQL reserved words (e.g. a geometry column `"my geom"`, `by = "group"`, `name = "my table"`, or a table named `"order"` passed as `x`) are now quoted in the generated SQL. Previously they failed with a parser error (#168).



# duckspatial 1.2.1

## ENHANCEMENTS

* Capture output message of `ddbs_install()` and `ddbs_load()`(#147).

# duckspatial 1.2.0

## NEW FEATURES

* `ddbs_extension_info()`: prints a `glimpse()` of a DuckDB extension's row from `duckdb_extensions()` (the spatial extension by default), showing its installed/loaded status, version, and install path.

* `ddbs_reduce_precision()`: snaps geometry coordinates to a regular grid, reducing their precision.

* `ddbs_line_node()`: nodes a set of line geometries, splitting them at every crossing and returning a fully noded `MULTILINESTRING`.

* `ddbs_intersection_agg()`: computes the geometric intersection (common area) of a set of geometries, optionally grouped by one or more columns. The intersection counterpart to `ddbs_union_agg()`.

* `ddbs_reverse()`: returns each geometry with the order of its vertices reversed.

* `ddbs_normalize()`: returns each geometry in its normalized (canonical) form.

* `ddbs_write_mbtiles()`: generates a Mapbox Vector Tile pyramid from a spatial dataset and writes it to an MBTiles file, ready to serve or convert to PMTiles.

* `ddbs_as_mvt_geom()`: transforms geometries into Mapbox Vector Tile (MVT) coordinate space, clipping them to a tile's bounding box and mapping the coordinates into the tile's integer pixel space.

* `ddbs_geom_from_text()`, `ddbs_geom_from_wkb()`, `ddbs_geom_from_hexwkb()`, `ddbs_geom_from_hexewkb()`, `ddbs_geom_from_geojson()`: parse serialized geometries (WKT, WKB, HEXWKB, HEXEWKB, GeoJSON) into a spatial object. These are the inverses of the `ddbs_as_*()` serializers.

* `ddbs_get_ninterior_rings()`: returns the number of interior rings (holes) in a POLYGON geometry.

## ENHANCEMENTS

* `ddbs_install()`: gains a `repos` argument to install an extension from a specific DuckDB repository (e.g. `"core"`, `"core_nightly"`, `"community"`). When `NULL` (default), the previous behaviour is kept (core, then community) (#144).

* `ddbs_as_geojson()`: now includes all non-geometry columns as feature `properties` instead of serializing only the geometry. By default it returns a single GeoJSON `FeatureCollection` (matching `geojsonsf::sf_geojson()`); pass `feature_collection = FALSE` for a vector with one `Feature` per row (#141).

## BUG FIXES

* Fix a mistake in the startup message (#146).

* `ddbs_install()`: removed a broken "already on the latest version" check that referenced a `requires_version_upgrade` column which `duckdb_extensions()` does not provide (and compared `install_mode` with the wrong case), so it never took effect (#144).


# duckspatial 1.1.2

## NEW FEATURES

* `ddbs_shortest_line()`: returns the LINESTRING connecting the closest points between each pair of geometries from `x` and `y`.

* `ddbs_azimuth()`: computes the clockwise azimuth (bearing from north) between two sets of POINT geometries. Returns a numeric matrix (`mode = "sf"`) or a lazy tbl with all pairs (default). Supports radians (default) and degrees via the `unit` argument.

* `ddbs_vertices()`: collects all vertices of a geometry into a MULTIPOINT.

* `ddbs_point()`: creates POINT geometries from numeric coordinate vectors. Supports 2D, 3D (Z), and 4D (Z + M) coordinates, extra attribute columns via `...`, and CRS assignment.

* `ddbs_xmax()`, `ddbs_xmin()`, `ddbs_ymax()`, `ddbs_ymin()`, `ddbs_zmax()`, `ddbs_zmin()`, `ddbs_mmax()`, `ddbs_mmin()`: return the maximum or minimum coordinate value for each geometry (`by_feature = TRUE`) or the global extreme across the dataset (`by_feature = FALSE`).

* `ddbs_dimension()`: returns the topological dimension of each geometry (0 = point, 1 = line, 2 = polygon, -1 = empty).

* `ddbs_line_locate_point()`: returns the fractional position (0–1) of the closest point on a linestring to a reference point. The `y` argument accepts an `sf` object, a `duckspatial_df`, or a character DuckDB table name (each must contain exactly 1 point feature).

## ENHANCEMENTS

* `ddbs_union_agg()`: gains a `mem` argument. Set `mem = TRUE` to use `ST_MemUnion_Agg()` instead of `ST_Union_Agg()` — slower but more memory efficient.

# duckspatial 1.1.1

## NEW FEATURES

* `ddbs_get_npoints()`: returns the number of points (vertices) in a geometry.

* `ddbs_get_ngeometries()`: returns the number of sub-geometries in a GEOMETRYCOLLECTION or MULTI* geometry.

* `ddbs_affine()`: applies an affine transformation to geometries using a 2x3 or 3x4 matrix (#133).

## ENHANCEMENTS

* `ddbs_create_conn()` and `ddbs_write_dataset()` gain a `duckdb_storage_version` argument to control DuckDB storage compatibility. They now default to DuckDB `v1.5.0` storage (**Native Spatial Storage**) so that CRS metadata can persist in native `GEOMETRY` columns. Users can specify older versions (e.g., `v1.0.0` for **Legacy Compatibility**) when the output must be readable by older DuckDB clients. For more details on DuckDB storage versions, see <https://duckdb.org/docs/internals/storage> (#130, #132).

* `ddbs_create_conn()`: stricter validation of `dbdir` parameter. Now only accepts `"memory"`, `"tempdir"`, or file paths with `.duckdb`, `.db`, or `.ddb` extensions (#132).

* `ddbs_stop_conn()`: now explicitly shuts down the DuckDB driver and forces a checkpoint (necessary to release the file lock on Windows) (#132).

* `dplyr` methods on `duckspatial_df` now return a lazy temporary view, rather than creating a new temporary table (#130, #134).


# duckspatial 1.1.0

## NEW FEATURES

* Implementation of `duckspatial` macros: this allows to use some `duckspatial` functions within `dplyr` verbs (e.g. `data |> mutate(area = ddbs_area(geometry))`) (#92).

* `ddbs_dump()`: decompose multi-geometry types into individual single geometry components (#44, 117).

* `ddbs_maximum_inscribed_circle()`: returns the maximum inscribed circle of the input geometry (#117).

* `ddbs_minimum_rotated_rectangle()`: returns the minimum rotated rectangle that bounds the input geometry (#117).

* `ddbs_set_crs()`: assigns the CRS to a spatial object. No transformation is applied to the geometries (#118).

* `ddbs_crop()`: similar to `ddbs_intersection()`, but it crops to the bounding box (#118).

* `ddbs_line_interpolate()`: interpolates a point or points along a line geometry (#118).

* `ddbs_line_substring()`: gets a fraction of a linestring (#118).

* `ddbs_line_merge()`:merges connected multistrings (#118).

* `ddbs_z()` and `ddbs_m()`: to extract Z and M coordinates as a new column (#118).

* `ddbs_make_envelope()`: creates a rectangular polygon from 4 coordinates (#118).

* `ddbs_locate_between()`: locates points that fall with the specified M range (#118).

* `ddbs_locate_along()`: locates points that match the specified M value (#118).

* `ddbs_remove_repeated_points()`: removes repeated points, optionally with some tolerance (#118).

* `ddbs_read_meta()`: reads the metadata of a vectorial data file (#118).

* `ddbs_make_line()`: creates LINESTRINGS from POINT geometries (#126).

## ENHANCEMENTS

* `group_by` and `summarise` methods now drop the spatial attributes when the output is not a `duckspatial_df` anymore (#119).

* `ddbs_create_conn()`: gains the `upgrade` argument that is passed to `ddbs_install()`.

* `ddbs_install()`: now returns a better error message if the extension is already loaded, and there's an attempt to upgrade it.

* `ddbs_centroid()`: gains the argument `method` to implement ST_PointOnSurface (#118).

* `ddbs_as_points()` allows to create a `duckspatial_df` from raw coordinate or WKT columns. It also gains two new arguments: `remove` and `na.fail` (#125).

* `ddbs_open_dataset()`: can open geoparquet files when the geometry is encoded as WKB geoparquet. It also fails with a better error message when the geometry is encoded as a native arrow/geoarrow encoding (#129).

## BUG FIXES

* Large datasets couldn't be processed because an `arrow` code limitation in `ddbs_register_table()` (#124).


# duckspatial 1.0.0

Learn more about this version [here](https://adrian-cidre.com/posts/015_duckspatial_v100/).

## MAJOR CHANGES

-   `duckspatial_df` becomes the main class of `duckspatial`. It represents a lazy, table-like object whose data is not loaded into memory until explicitly materialized (with `ddbs_collect()` or `st_as_sf()`). Every function now accepts this class as input, and it's the returned class by default. If the user wants to materialize the result in the same way `sf` would do, that can be done with `mode = "sf"` (#55, #63).

-   `ddbs_buffer()`: now has four new arguments: `num_triangles`, `cap_style`, `join_style`, and `mitre_limit` (#72).

-   `ddbs_union()`: is split into two new functions depending on the desired behavior: `ddbs_union()` and `ddbs_union_agg()` (#77).

-   `ddbs_length()`, `ddbs_area()` and `ddbs_distance()`: now use by default the best DuckDB function (e.g. `ST_Area()` or `ST_Area_Spheroid()`) depending on the input's CRS. They also return a `duckspatial_df` object by default rather than a materialized vector. In the case of `ddbs_distance()`, it returns a `tbl_duckdb_connection` (#80, #82, #103).

-   `ddbs_simplify()`: tolerance defaults to 0; gains a new argument `preserve_topology` specified before `conn` (#86).

-   `ddbs_is_simple()`, `ddbs_is_valid()`, `ddbs_area()`, `ddbs_length()`, `ddbs_distance()`: the `new_column` argument now defaults to a column name, as we now encourage the users to keep most of the work inside DuckDB, rather than materialize the result. For materializing a vector in R, use `mode = "sf"`. This argument is also moved before `conn` argument (#83).

-    `ddbs_predicate()` and colleagues: they gain new arguments: name, mode, overwrite, and quiet. When `mode = "duckspatial"`, they return a lazy tbl backed by DuckDB. When `mode = "sf"`, they return a list/matrix (#105).

## NEW FEATURES

-   `ddbs_as_points()`: converts a table with coordinates into a spatial object (#75).

-   `ddbs_geometry_type()`: returns the geometry type of an object (#76).

-   `ddbs_as_geojson()`: converts the geometry to geojson format (#84).

-   `ddbs_perimeter()`: calculates the perimeter of polygons (#89).

-   New geometry validation/check functions: `ddbs_is_empty()`, `ddbs_is_ring()` and `ddbs_is_closed()` (#91).

-   `ddbs_sym_difference()`: performs symmetric difference between pairs of geometries (#91).

-   `ddbs_force_2d()`, `ddbs_force_3d()`, `ddbs_force_4d()`: force the geometries to have specfic dimensions (#91).

-   `ddbs_has_z()` and `ddbs_has_m()`: check if the geometry has the dimension (#91).

-   `ddbs_polygonize()`, `ddbs_build_area()`: generates polygons from lines (#91).

-   `ddbs_voronoi()`: generates Voronoi diagrams from point geometries (#91).

-   `ddbs_endpoint()` and `ddbs_start_point()`: extracts the start/end point of a linestring geometry (#91).

-   `ddbs_flip_coordinates()`: swaps X and Y coordinates (#91).

-   `ddbs_register_vector()`, `ddbs_write_vector()` and `ddbs_read_vector()` deprecated in favour of `ddbs_register_table()`, `ddbs_write_table()` and `ddbs_read_table()` (#100).

-   `ddbs_x()` and `ddbs_y()`: extract the `x` and `y` coordinates of points (#108).

-   `ddbs_drop_geometry()`: drops the geometry column of a `duckspatial_df` object.

-   `ddbs_options()`: to set some `duckspatial` default options.

-   `ddbs_join()`: dwithin is now implemented for spatial join.

## MINOR CHANGES

-   Improve the documentation of the functions (#85).

-   `ddbs_buffer()`: warns if the input CRS is not a projected CRS, as the distance uses its units.

-   `ddbs_quadkey()`: can aggregate by `field` when output is `polygon` and `tilexy` (#78).

-   `ddbs_crs()`: accepts CRS codes and `crs` objects as inputs. It returns `NULL` when the input doesn't have a geometry (e.g. a `data.frame`) (#87).

-   `ddbs_create_conn()`: now has ... that are paseed to `dbConnect()` for extra configuration.

## BUG FIXES

-   `ddbs_length()`, `ddbs_area()` and `ddbs_distance()` were calculating the wrong measure when the CRS was geographic (#82).

-   `ddbs_filter(predicate = "dwithin")` and `ddbs_is_within_distance` were calculating wrong distances for geographic CRS (#88).



# duckspatial 0.9.0

Learn more about this version [here](https://adrian-cidre.com/posts/014_duckspatial/).

## MAJOR CHANGES

-   `conn` argument defaults now to `NULL`. This parameter is not mandatory anymore in spatial operations, and it will be handled internally. The argument has been moved after `x`, `y`, and function-mandatory arguments (#9).

-   `ddbs_write_vector()` allows to create a temporary view with the argument `temp = TRUE`, which is much faster than creating a table (#14).

-   `ddbs_read_vector()` uses internal optimizations with `geoarrow` making it much faster (#15).

-   The spatial functions allow now to have either an `sf` or a DuckDB table as input (`x`) and/or output (`name = NULL` or `name != NULL`) (#19).

-   The `crs` and `crs_column` arguments are deprecated and will be removed in `duckspatial` v1.0.0. This change aligns with planned native CRS support in DuckDB, scheduled for v1.5.0 (expected February 2025) (#7).

## NEW FEATURES

-   Affine functions: `ddbs_rotate()`, `ddbs_rotate_3d()`, `ddbs_shift()`, `ddbs_flip()`, `ddbs_scale()`, and `ddbs_shear()` (#37).

-   `ddbs_boundary()`: returns the boundary of geometries (#17).

-   `ddbs_concave_hull()`: new function to create the concave hull enclosing a geometry (#23).

-   `ddbs_convex_hull()`: new function to create the convex hull enclosing a geometry (#23).

-   `ddbs_create_conn()`: new convenient function to create a DuckDB connection with spatial extension installed and loaded.

-   `ddbs_drivers()`: get list of GDAL drivers and file formats supported by DuckDB spatial extension.

-   `ddbs_join()`: new function to perform spatial join operations (#6).

-   `ddbs_length()`: adds a new column with the length of the geometries (#17).

-   `ddbs_area()`: adds a new column with the area of the geometries (#17).

-   `ddbs_distance()`: calculates the distance between two geometries (#34).

-   `ddbs_is_valid()`: adds a new logical column asserting the simplicity of the geometries (#17).

-   `ddbs_is_valid()`: adds a new logical column asserting the validity of the geometries (#17).

-   `ddbs_make_valid()`: makes the geometries valid (#17).

-   `ddbs_simplify()`: makes the geometries simple (#17).

-   `ddbs_bbox()`: calculates the bounding box (#25).

-   `ddbs_envelope()`: returns the envelope of the geometries (#36).

-   `ddbs_union()`: union of geometries (#36).

-   `ddbs_combine()`: combines geometries into a multi-geometry (#36).

-   `ddbs_quadkey()`: calculates quadkey tiles from point geometries (#52).

-   `ddbs_exterior_ring()`: returns the exterior ring (shell) of a polygon geometry (#45).

-   `ddbs_make_polygon()`: create a POLYGON from a LINESTRING shell (#46).

-   `ddbs_predicate()`: spatial predicates between two geometries (#28).

-   `ddbs_intersects()`, `ddbs_crosses()`, `ddbs_touches()`, ...: shortcuts for e.g.: `ddbs_predicate(predicate = "intersects")` (#28).

-   `ddbs_transform()`: transforms from one coordinates reference system to another (#43).

-   `ddbs_as_text()`: converts geometries to well-known text (WKT) format (#47).

-   `ddbs_as_wkb()`: converts geometries to well-known binary (WKB) format (#48).

-   `ddbs_generate_points()`: generates random points within the bounding box of `x` (#54).

-   **Spatial predicates**: spatial predicates are all included in a function called `ddbs_predicate()`, where the user can specify the spatial predicate. Another option, it's to use the spatial predicate function, such as `ddbs_intersects()`, `ddbs_crosses()`, `ddbs_touches()`, etc.

## MINOR CHANGES

-   All functions now have a parameter `quiet` that allows users to suppress messages (#3).

-   Spatial operations now don't fail when a column has a dot (#33).

-   Added some vignettes (#42).

-   `ddbs_filter()`: uses `intersects` for `ST_Intersects` instead of `intersection`.

-   `ddbs_filter()`: doesn't return duplicated observations when the same geometry fulfills the spatial predicate in more than one geometries of `y` (#50).

# duckspatial 0.2.0

## NEW FEATURES

-   `ddbs_read_vector()`: gains a new argument `clauses` to modify the query from the table (e.g. "WHERE ...", "ORDER BY...")

## NEW FUNCTIONS

-   `ddbs_list_tables()`: lists table schemas and tables inside the database

-   `ddbs_glimpse()`: check first rows of a table

-   `ddbs_buffer()`: calculates the buffer around the input geometry

-   `ddbs_centroid()`: calculates the centroid of the input geometry

-   `ddbs_difference()`: calculates the geometric difference between two objects

## IMPROVEMENTS

-   `ddbs_intersection()`: overwrite argument defaults to `FALSE` instead of `NULL`

-   Better schemas management. Added support for all functions.

# duckspatial 0.1.0

-   Initial CRAN submission.
