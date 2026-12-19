# Tests for ddbs_open_dataset following the ssf_read testing pattern
# Uses internal package datasets (countries, argentina, rivers) from setup.R

# =============================================================================
# Format-specific tests
# =============================================================================
testthat::skip_on_cran()

expect_duckdb_st_crs <- function(ds, conn) {
  view_name <- attr(ds, "source_table")
  geom_col <- attr(ds, "sf_column")
  q_geom <- as.character(DBI::dbQuoteIdentifier(conn, geom_col))

  res <- DBI::dbGetQuery(
    conn,
    glue::glue(
      "SELECT ST_CRS({q_geom}) AS crs ",
      "FROM {view_name} ",
      "WHERE {q_geom} IS NOT NULL ",
      "LIMIT 1"
    )
  )

  expect_equal(nrow(res), 1)
  expect_false(is.na(res$crs[[1]]))
  expect_false(identical(res$crs[[1]], ""))
  res$crs[[1]]
}

test_that("ddbs_open_dataset works with GeoJSON", {
  conn <- ddbs_temp_conn()

  countries_path <- system.file("spatial/countries.geojson", package = "duckspatial")
  ds <- ddbs_open_dataset(countries_path, conn = conn)

  expect_s3_class(ds, "duckspatial_df")

  # Verify row count via SQL (countries.geojson has 257 countries)
  view_name <- attr(ds, "source_table")
  res <- DBI::dbGetQuery(conn, sprintf("SELECT count(*) FROM %s", view_name))
  expect_equal(as.numeric(res[[1]]), 257)

  # Verify CRS detection delegates to DuckDB when available
  duckdb_crs <- expect_duckdb_st_crs(ds, conn)
  expect_equal(attr(ds, "crs"), sf::st_crs(duckdb_crs))

  # Verify geometry is valid
  res_geom <- DBI::dbGetQuery(
    conn,
    sprintf("SELECT ST_AsText(geom) FROM %s LIMIT 1", view_name)
  )
  expect_true(nrow(res_geom) == 1)
  expect_true(grepl("POLYGON", res_geom[[1]]))
})

test_that("ddbs_open_dataset works with GeoPackage", {
  conn <- ddbs_temp_conn()

  # Create temp GeoPackage
  tmp_gpkg <- ddbs_create_temp_spatial_file(
    countries_sf,
    ext = "gpkg",
    conn = conn
  )

  ds <- ddbs_open_dataset(tmp_gpkg, conn = conn)

  expect_s3_class(ds, "duckspatial_df")

  # Verify row count
  view_name <- attr(ds, "source_table")
  res <- DBI::dbGetQuery(conn, sprintf("SELECT count(*) FROM %s", view_name))
  expect_equal(as.numeric(res[[1]]), nrow(countries_sf))

  # Verify CRS detection delegates to DuckDB when available
  duckdb_crs <- expect_duckdb_st_crs(ds, conn)
  expect_equal(attr(ds, "crs"), sf::st_crs(duckdb_crs))
})

test_that("ddbs_open_dataset works with Parquet (GeoArrow)", {
  skip_if_not_installed("arrow")

  conn <- ddbs_temp_conn()

  # Create temp Parquet from internal data using helper
  tmp_parquet <- ddbs_create_temp_spatial_file(countries_sf, ext = "parquet", conn = conn)

  ds <- ddbs_open_dataset(tmp_parquet, conn = conn)

  expect_s3_class(ds, "duckspatial_df")

  # Verify row count
  view_name <- attr(ds, "source_table")
  res <- DBI::dbGetQuery(conn, sprintf("SELECT count(*) FROM %s", view_name))
  expect_equal(as.numeric(res[[1]]), nrow(countries_sf))

  # Check geometry column detection
  expect_equal(attr(ds, "sf_column"), "geometry")

  # Verify CRS detection delegates to DuckDB when available
  duckdb_crs <- expect_duckdb_st_crs(ds, conn)
  expect_equal(attr(ds, "crs"), sf::st_crs(duckdb_crs))
})

test_that("ddbs_open_dataset works with Shapefile", {
  conn <- ddbs_temp_conn()

  # Create temp shapefile from internal data using helper
  tmp_shp <- ddbs_create_temp_spatial_file(rivers_sf, ext = "shp", conn = conn)
  expect_true(file.exists(tmp_shp))

  ds <- ddbs_open_dataset(tmp_shp, conn = conn)

  expect_s3_class(ds, "duckspatial_df")

  # Verify row count (rivers_sf has 100 features)
  view_name <- attr(ds, "source_table")
  res <- DBI::dbGetQuery(conn, sprintf("SELECT count(*) FROM %s", view_name))
  expect_equal(as.numeric(res[[1]]), nrow(rivers_sf))

  # Verify CRS detection (rivers is EPSG:3035)
  detected_crs <- attr(ds, "crs")
  expect_equal(sf::st_crs(detected_crs)$epsg, 3035)

  # Verify geometry is valid (rivers are linestrings)
  res_geom <- DBI::dbGetQuery(
    conn,
    sprintf("SELECT ST_AsText(geom) FROM %s LIMIT 1", view_name)
  )
  expect_true(nrow(res_geom) == 1)
  expect_true(grepl("LINESTRING", res_geom[[1]]))
})

test_that("ddbs_open_dataset detects CRS across generated and bundled formats", {
  skip_if_not_installed("arrow")

  conn <- ddbs_temp_conn()

  generated_geojson <- ddbs_create_temp_spatial_file(countries_sf, ext = "geojson", conn = conn)
  generated_geoparquet <- ddbs_create_temp_spatial_file(countries_sf, ext = "parquet", conn = conn)
  bundled_gpkg <- system.file("spatial/points.gpkg", package = "duckspatial")
  bundled_shp <- system.file("shape/nc.shp", package = "sf")

  generated_geojson_ds <- ddbs_open_dataset(generated_geojson, conn = conn)
  expect_equal(attr(generated_geojson_ds, "crs"), sf::st_crs(expect_duckdb_st_crs(generated_geojson_ds, conn)))

  generated_geoparquet_ds <- ddbs_open_dataset(generated_geoparquet, conn = conn)
  expect_equal(attr(generated_geoparquet_ds, "crs"), sf::st_crs(expect_duckdb_st_crs(generated_geoparquet_ds, conn)))
  expect_false(is.na(attr(generated_geoparquet_ds, "crs")))

  bundled_gpkg_ds <- ddbs_open_dataset(bundled_gpkg, conn = conn)
  expect_equal(attr(bundled_gpkg_ds, "crs"), sf::st_crs(expect_duckdb_st_crs(bundled_gpkg_ds, conn)))

  bundled_shp_ds <- ddbs_open_dataset(bundled_shp, conn = conn)
  expect_equal(sf::st_crs(attr(bundled_shp_ds, "crs"))$epsg, 4267)
})

# =============================================================================
# Dedicated reader dispatch tests
# =============================================================================

test_that("ddbs_open_dataset dispatches to ST_ReadSHP vs GDAL correctly", {
  conn <- ddbs_temp_conn()

  # Create temp shapefile using helper
  tmp_shp <- ddbs_create_temp_spatial_file(argentina_sf, ext = "shp", conn = conn)
  expect_true(file.exists(tmp_shp))

  # Default mode: ST_ReadSHP
  ds_shp <- ddbs_open_dataset(tmp_shp, conn = conn)
  expect_s3_class(ds_shp, "duckspatial_df")

  view_sql_shp <- DBI::dbGetQuery(
    conn,
    glue::glue("SELECT sql FROM duckdb_views() WHERE view_name = '{attr(ds_shp, 'source_table')}'")
  )$sql
  expect_true(grepl("st_readshp", view_sql_shp, ignore.case = TRUE))

  # Explicit GDAL mode
  ds_gdal <- ddbs_open_dataset(tmp_shp, conn = conn, read_shp_mode = "GDAL")
  expect_s3_class(ds_gdal, "duckspatial_df")

  view_sql_gdal <- DBI::dbGetQuery(
    conn,
    glue::glue("SELECT sql FROM duckdb_views() WHERE view_name = '{attr(ds_gdal, 'source_table')}'")
  )$sql
  expect_true(grepl("st_read", view_sql_gdal, ignore.case = TRUE))
  expect_false(grepl("st_readshp", view_sql_gdal, ignore.case = TRUE))

  # Data integrity: counts should match
  expect_equal(
    ds_shp |> dplyr::count() |> dplyr::collect() |> dplyr::pull(n),
    ds_gdal |> dplyr::count() |> dplyr::collect() |> dplyr::pull(n)
  )
})

test_that("ddbs_open_dataset handles shp_encoding argument", {
  conn <- ddbs_temp_conn()

  # Create temp shapefile using helper
  tmp_shp <- ddbs_create_temp_spatial_file(argentina_sf, ext = "shp", conn = conn)
  expect_true(file.exists(tmp_shp))

  ds_enc <- ddbs_open_dataset(tmp_shp, conn = conn, shp_encoding = "UTF-8")

  expect_s3_class(ds_enc, "duckspatial_df")

  # view_sql_enc <- DBI::dbGetQuery(
  #   conn,
  #   glue::glue("SELECT sql FROM duckdb_tables() WHERE table_name = '{attr(ds_enc, 'source_table')}'")
  # )$sql
  # expect_true(grepl("encoding.*UTF-8", view_sql_enc, ignore.case = TRUE))
})

test_that("ddbs_open_dataset OSM mode dispatch", {

  conn <- ddbs_temp_conn()

  # GDAL mode (default) - uses dummy file that doesn't exist.
  # Since our logic now correctly dispatches to ST_Read (GDAL), and we have strict error handling,
  # this should error "Unable to open file" because ST_Read validates existence.
  expect_error(
    ddbs_open_dataset("dummy.osm.pbf", conn = conn, read_osm_mode = "GDAL"),
    # "Could not open GDAL"
    "File format not recognized"
  )
  
  # ST_ReadOSM mode
  # This path is lazy/permissive and might not error on open, allowing us to inspect SQL.
  # ST_ReadOSM mode
  # Note: ST_ReadOSM does not produce a spatial column DuckDB understands,
  # so it returns a regular table, not a duckspatial_df.
  ds_osm_read <- ddbs_open_dataset("dummy.osm.pbf", conn = conn, read_osm_mode = "ST_ReadOSM")
  expect_false(inherits(ds_osm_read, "duckspatial_df"))

  # The view name is stored in the remote_name for dbplyr objects
  view_name_osm <- as.character(dbplyr::remote_name(ds_osm_read))

  view_sql_osm_read <- DBI::dbGetQuery(
    conn,
    glue::glue("SELECT sql FROM duckdb_views() WHERE view_name = '{view_name_osm}'")
  )$sql

  expect_true(grepl("st_readosm", view_sql_osm_read, ignore.case = TRUE))
})

# =============================================================================
# Argument validation and warnings
# =============================================================================

test_that("ddbs_open_dataset warns when ST_Read args are passed to Parquet", {
  skip_if_not_installed("arrow")

  conn <- ddbs_temp_conn()

  tmp_parquet <- tempfile(fileext = ".parquet")
  arrow::write_parquet(data.frame(x = 1, y = 2), tmp_parquet)
  on.exit(unlink(tmp_parquet), add = TRUE)

  expect_warning(
    ddbs_open_dataset(tmp_parquet, conn = conn, layer = "foo"),
    "Arguments specific to ST_Read .* are ignored"
  )
})

test_that("ddbs_open_dataset detects format correctly with GDAL options", {
  conn <- ddbs_temp_conn()

  countries_path <- system.file("spatial/countries.geojson", package = "duckspatial")

  ds <- ddbs_open_dataset(
    countries_path,
    conn = conn,
    gdal_open_options = c("FLATTEN_NESTED_ATTRIBUTES=YES")
  )

  expect_s3_class(ds, "duckspatial_df")
  res <- collect(ds)
  expect_true(nrow(res) > 0)
})


# =============================================================================
# CRS and geometry handling
# =============================================================================

test_that("ddbs_open_dataset handles explicit CRS override", {
  conn <- ddbs_temp_conn()

  countries_path <- system.file("spatial/countries.geojson", package = "duckspatial")

  # countries.geojson is EPSG:4326, override to 3857
  ds <- ddbs_open_dataset(countries_path, crs = 3857, conn = conn)

  expect_s3_class(ds, "duckspatial_df")

  # Verify CRS is the overridden value (3857), not the original (4326)
  detected_crs <- attr(ds, "crs")
  expect_equal(sf::st_crs(detected_crs)$epsg, 3857)
})

test_that("ddbs_open_dataset with custom geom_col", {
  conn <- ddbs_temp_conn()

  countries_path <- system.file("spatial/countries.geojson", package = "duckspatial")

  ds <- ddbs_open_dataset(countries_path, geom_col = "geom", conn = conn)

  expect_s3_class(ds, "duckspatial_df")
  expect_equal(attr(ds, "sf_column"), "geom")
})

# =============================================================================
# Error handling
# =============================================================================

test_that("ddbs_open_dataset handles missing file gracefully", {
  conn <- ddbs_temp_conn()

  expect_error(
    ddbs_open_dataset("/path/to/nonexistent/file.geojson", conn = conn),
    regexp = "Unable to open file",
    ignore.case = TRUE
  )
})

# =============================================================================
# DuckDB Native Format Support
# =============================================================================

test_that("ddbs_open_dataset validates DuckDB files properly", {
  expect_error(
    ddbs_open_dataset("/nonexistent_path.duckdb"),
    "does not exist"
  )

  tmp_empty_duck <- tempfile(fileext = ".duckdb")
  on.exit(unlink(tmp_empty_duck), add = TRUE)
  file.create(tmp_empty_duck)
  expect_error(
    ddbs_open_dataset(tmp_empty_duck),
    "not a valid DuckDB database"
  )

  tmp_bad_duck <- tempfile(fileext = ".duckdb")
  on.exit(unlink(tmp_bad_duck), add = TRUE)
  writeLines("this is just text", tmp_bad_duck)
  expect_error(
    ddbs_open_dataset(tmp_bad_duck),
    "not a valid DuckDB database"
  )

  # Use a unique file for the valid DuckDB test to avoid any interference
  # We use the established ddbs_temp_conn helper for clean connection management
  tmp_good_duck <- tempfile(fileext = ".duckdb")
  on.exit(unlink(tmp_good_duck), add = TRUE)

  local({
    conn <- ddbs_temp_conn(file = tmp_good_duck, cleanup = FALSE)
    ddbs_write_table(conn, countries_sf, "countries", quiet = TRUE)
  })

  expect_error(
    ddbs_open_dataset(tmp_good_duck),
    "layer"
  )

  expect_error(
    ddbs_open_dataset(tmp_good_duck, layer = "missing_table"),
    "not present"
  )

  ds <- ddbs_open_dataset(tmp_good_duck, layer = "countries", crs = 4326)
  expect_s3_class(ds, "duckspatial_df")
  expect_equal(as.character(dbplyr::remote_name(ds)), "countries")
  expect_equal(nrow(dplyr::collect(ds)), nrow(countries_sf))
})

test_that("ddbs_open_dataset opens supported DuckDB file extensions", {
  # Helper to create a fresh DB file for each extension to avoid lock issues
  create_duckdb_test_file <- function(ext) {
    db_path <- tempfile(fileext = ext)
    local({
      conn <- ddbs_temp_conn(file = db_path, cleanup = FALSE)
      ddbs_write_table(conn, countries_sf, "countries", quiet = TRUE)
    })
    db_path
  }

  expect_duckdb_open <- function(db_path) {
    on.exit(unlink(db_path), add = TRUE)
    ds <- ddbs_open_dataset(db_path, layer = "countries", crs = 4326)

    expect_s3_class(ds, "duckspatial_df")
    expect_equal(as.character(dbplyr::remote_name(ds)), "countries")
    expect_equal(nrow(dplyr::collect(ds)), nrow(countries_sf))
  }

  for (ext in c(".duckdb", ".db", ".ddb")) {
    expect_duckdb_open(create_duckdb_test_file(ext))
  }
})

test_that("ddbs_open_dataset does not open DuckDB files with unsupported extensions natively", {
  tmp_txt <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp_txt), add = TRUE)

  local({
    conn <- ddbs_temp_conn(file = tmp_txt, cleanup = FALSE)
    DBI::dbExecute(conn, "CREATE TABLE countries AS SELECT 1 AS value")
  })

  expect_error(
    ddbs_open_dataset(tmp_txt, layer = "countries"),
    regexp = "Unable to open file",
    ignore.case = TRUE
  )
})

test_that("ddbs_open_dataset lets non-DuckDB .db files fall through to ST_Read", {
  tmp_db <- tempfile(fileext = ".db")
  on.exit(unlink(tmp_db), add = TRUE)
  writeLines("not a duckdb database", tmp_db)

  expect_error(
    ddbs_open_dataset(tmp_db),
    regexp = "Unable to open file",
    ignore.case = TRUE
  )
})

describe("ddbs_open_dataset()", {
  it("rejects parquet_encryption_config", {
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, quiet = TRUE)
    expect_error(ddbs_open_dataset(f, parquet_encryption_config = list(a = 1)), "not supported")
  })
})

test_that("ddbs_open_dataset keeps the CRS of a file whose path contains a single quote", {
  dir <- file.path(tempdir(), "it's")
  dir.create(dir, showWarnings = FALSE)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  f <- file.path(dir, "nc.shp")
  sf::st_write(nc_sf, f, quiet = TRUE)
  expect_true(ddbs_crs(ddbs_open_dataset(f)) == sf::st_crs(nc_sf))
  expect_equal(nrow(ddbs_read_meta(f)), 1)
})

describe("ddbs_open_dataset() with multi-layer files", {
  it("warns which layer is opened when layer is not given", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, layer = "nc_1", quiet = TRUE)
    ddbs_write_dataset(head(nc_ddbs, 10), f, layer = "nc_2", quiet = TRUE)

    expect_warning(ds <- ddbs_open_dataset(f), "2 layers.*nc_1")
    expect_equal(nrow(ddbs_collect(ds)), nrow(nc_sf))
  })

  it("does not warn when layer is given", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, layer = "nc_1", quiet = TRUE)
    ddbs_write_dataset(head(nc_ddbs, 10), f, layer = "nc_2", quiet = TRUE)

    expect_no_warning(ds <- ddbs_open_dataset(f, layer = "nc_2"))
    expect_equal(nrow(ddbs_collect(ds)), 10)
  })

  it("does not warn for single-layer files", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, quiet = TRUE)

    expect_no_warning(ddbs_open_dataset(f))
  })

  it("reads the CRS of the layer that is opened from the file metadata", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, layer = "nc_1", quiet = TRUE)
    ddbs_write_dataset(ddbs_transform(nc_ddbs, "EPSG:3857"), f, layer = "nc_2", quiet = TRUE)

    conn <- ddbs_default_conn()
    layers <- read_file_layers(f, conn)
    expect_equal(layers$name, c("nc_1", "nc_2"))
    expect_equal(get_file_crs(f, conn, layers = layers)$epsg, 4267)
    expect_equal(get_file_crs(f, conn, layers = layers, layer = "nc_2")$epsg, 3857)
    expect_equal(get_file_crs(f, conn, layer = "nc_2")$epsg, 3857)

    expect_equal(ddbs_crs(ddbs_open_dataset(f, layer = "nc_2"))$epsg, 3857)
  })
})

describe("ddbs_open_dataset() records the CRS on the geometry column", {

  geom_type <- function(conn, ds) {
    d <- DBI::dbGetQuery(conn, paste("DESCRIBE", dbplyr::sql_render(ds)))
    d$column_type[d$column_name == attr(ds, "sf_column")]
  }

  it("sets the .prj CRS on shapefiles read with ST_ReadSHP", {
    conn <- ddbs_temp_conn()
    tmp_shp <- ddbs_create_temp_spatial_file(
      sf::st_transform(argentina_sf, 4258), ext = "shp", conn = conn
    )

    ds <- ddbs_open_dataset(tmp_shp, conn = conn)

    expect_equal(ddbs_crs(ds)$epsg, 4258)
    expect_equal(geom_type(conn, ds), "GEOMETRY('EPSG:4258')")
  })

  it("sets a `crs` override on the column, replacing the file CRS", {
    conn <- ddbs_temp_conn()
    countries_path <- system.file("spatial/countries.geojson", package = "duckspatial")

    ds <- ddbs_open_dataset(countries_path, crs = "EPSG:4258", conn = conn)

    expect_equal(ddbs_crs(ds)$epsg, 4258)
    expect_equal(geom_type(conn, ds), "GEOMETRY('EPSG:4258')")
  })
})

describe("ddbs_open_dataset() GeoParquet metadata", {
  skip_if_not_installed("arrow")
  conn <- ddbs_temp_conn()

  # GeoParquet file with WKB columns `geometry` and `secondary`; the footer
  # declares `secondary` as primary. `secondary_crs` is "absent" (omitted,
  # meaning OGC:CRS84) or "null" (explicit null, meaning unknown)
  write_fixture <- function(secondary_crs = c("absent", "null")) {
    secondary_crs <- match.arg(secondary_crs)
    col <- list(encoding = "WKB", geometry_types = list("Point"))
    if (secondary_crs == "null") col["crs"] <- list(NULL)
    meta <- list(
      version = "1.1.0",
      primary_column = "secondary",
      columns = list(
        geometry = list(encoding = "WKB", geometry_types = list("Point"), crs = NULL),
        secondary = col
      )
    )
    wkb <- unclass(sf::st_as_binary(sf::st_sfc(sf::st_point(c(7, 51)))))
    tab <- arrow::Table$create(
      id = 1L,
      geometry = arrow::Array$create(wkb, type = arrow::binary()),
      secondary = arrow::Array$create(wkb, type = arrow::binary())
    )
    tab <- tab$ReplaceSchemaMetadata(list(
      geo = as.character(jsonlite::toJSON(meta, auto_unbox = TRUE, null = "null", digits = NA))
    ))
    path <- tempfile(fileext = ".parquet")
    arrow::write_parquet(tab, path)
    path
  }

  it("uses the declared primary column when it is not the first", {
    p <- write_fixture("absent")
    on.exit(unlink(p), add = TRUE)
    expect_equal(attr(ddbs_open_dataset(p, conn = conn), "sf_column"), "secondary")
  })

  it("reads an omitted CRS as OGC:CRS84", {
    p <- write_fixture("absent")
    on.exit(unlink(p), add = TRUE)
    expect_true(duckspatial:::crs_equal(
      duckspatial:::get_parquet_crs(p, conn), sf::st_crs("OGC:CRS84")
    ))
    ds <- ddbs_open_dataset(p, conn = conn)
    expect_true(duckspatial:::crs_equal(ddbs_crs(ds), sf::st_crs("OGC:CRS84")))
  })

  it("reads an explicit null CRS as unknown, without a warning", {
    p <- write_fixture("null")
    on.exit(unlink(p), add = TRUE)
    expect_true(is.na(duckspatial:::get_parquet_crs(p, conn)))
    expect_no_warning(ds <- ddbs_open_dataset(p, conn = conn))
    expect_equal(attr(ds, "sf_column"), "secondary")
    expect_true(is.na(ddbs_crs(ds)))
  })

  it("reads the CRS of a given column, and NULL without metadata", {
    p <- write_fixture("absent")
    on.exit(unlink(p), add = TRUE)
    expect_true(is.na(duckspatial:::get_parquet_crs(p, conn, geom_col = "geometry")))
    expect_null(duckspatial:::get_parquet_crs(p, conn, geom_col = "id"))

    plain <- tempfile(fileext = ".parquet")
    on.exit(unlink(plain), add = TRUE)
    arrow::write_parquet(data.frame(id = 1), plain)
    expect_null(duckspatial:::get_parquet_geometry_metadata(plain, conn))
    expect_null(duckspatial:::get_parquet_crs(plain, conn))
  })

  it("keeps the CRS of a GeoParquet file with no rows (GeoParquet 2)", {
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    DBI::dbExecute(conn, glue::glue(
      "COPY (SELECT ST_Point(1, 2)::GEOMETRY('EPSG:25830') AS geom LIMIT 0) ",
      "TO '{f}' (FORMAT parquet, GEOPARQUET_VERSION 'V2')"
    ))
    ds <- ddbs_open_dataset(f, conn = conn)
    expect_equal(ddbs_crs(ds)$epsg, 25830L)
    expect_equal(nrow(ddbs_collect(ds)), 0L)
  })
})
describe("ddbs_open_dataset() GeoArrow-native Parquet", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("geoarrow")
  loadNamespace("geoarrow")

  sq <- matrix(c(0, 0, 10, 0, 10, 10, 0, 10, 0, 0), ncol = 2, byrow = TRUE)
  hole <- matrix(c(2, 2, 4, 2, 4, 4, 2, 4, 2, 2), ncol = 2, byrow = TRUE)

  # Write with arrow + geoarrow (native encoding), open and compare with input
  expect_native_roundtrip <- function(x, type, ...) {
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    arrow::write_parquet(x, f)

    ds <- ddbs_open_dataset(f, ...)
    expect_s3_class(ds, "duckspatial_df")
    back <- ddbs_collect(ds)

    expect_equal(nrow(back), nrow(x))
    expect_true(sf::st_crs(back) == sf::st_crs(x))
    expect_equal(unique(as.character(sf::st_geometry_type(back))), type)
    same <- sf::st_equals_exact(sf::st_geometry(back), sf::st_geometry(x), par = 0, sparse = FALSE)
    empty <- sf::st_is_empty(back) & sf::st_is_empty(x)
    expect_true(all(diag(same) | empty))
  }

  sfc_df <- function(..., crs = 3857) {
    geom <- sf::st_sfc(..., crs = crs)
    sf::st_sf(id = seq_along(geom), geometry = geom)
  }

  it("opens multipolygons (nc) lazily, with CRS", {
    expect_native_roundtrip(nc_sf, "MULTIPOLYGON")
  })

  it("opens points, linestrings and polygons with holes", {
    expect_native_roundtrip(sfc_df(sf::st_point(c(1, 2)), sf::st_point(c(3, 4)), crs = 4326), "POINT")
    expect_native_roundtrip(sfc_df(sf::st_linestring(sq), sf::st_linestring(hole)), "LINESTRING")
    expect_native_roundtrip(
      sfc_df(sf::st_polygon(list(sq, hole)), sf::st_polygon(list(sq)), crs = 25830),
      "POLYGON"
    )
  })

  it("opens multipoints and multilinestrings", {
    expect_native_roundtrip(sfc_df(sf::st_multipoint(sq), sf::st_multipoint(hole[1, , drop = FALSE])), "MULTIPOINT")
    expect_native_roundtrip(
      sfc_df(sf::st_multilinestring(list(sq, hole)), sf::st_multilinestring(list(sq))),
      "MULTILINESTRING"
    )
  })

  it("opens Z geometries", {
    expect_native_roundtrip(sfc_df(sf::st_point(c(1, 2, 3)), sf::st_point(c(3, 4, 5))), "POINT")
    expect_native_roundtrip(sfc_df(sf::st_linestring(cbind(sq, 1)), sf::st_linestring(cbind(hole, 0.1))), "LINESTRING")
    expect_native_roundtrip(
      sfc_df(sf::st_polygon(list(cbind(sq, 1), cbind(hole, 2))), sf::st_polygon(list(cbind(sq, 1 / 3)))),
      "POLYGON"
    )
    expect_native_roundtrip(
      sfc_df(sf::st_multipolygon(list(list(cbind(sq, 1)), list(cbind(hole, pi))))),
      "MULTIPOLYGON"
    )
  })

  it("keeps empty geometries", {
    expect_native_roundtrip(sfc_df(sf::st_polygon(), sf::st_polygon(list(sq)), crs = 25830), "POLYGON")
  })

  it("keeps a custom (non-EPSG) CRS", {
    custom <- sf::st_crs("+proj=laea +lat_0=40 +lon_0=-3 +datum=WGS84 +units=m")
    expect_native_roundtrip(sf::st_transform(nc_sf[1:5, ], custom), "MULTIPOLYGON")
  })

  it("opens interleaved coordinates", {
    x <- sfc_df(sf::st_point(c(1, 2)), sf::st_point(c(3, 4)), crs = 4326)
    native <- x
    native$geometry <- geoarrow::as_geoarrow_vctr(
      x$geometry,
      schema = geoarrow::geoarrow_point(coord_type = "INTERLEAVED", crs = wk::wk_crs(x$geometry))
    )
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    arrow::write_parquet(native, f)

    back <- ddbs_collect(ddbs_open_dataset(f))
    expect_true(sf::st_crs(back) == sf::st_crs(x))
    expect_true(all(diag(sf::st_equals_exact(sf::st_geometry(back), sf::st_geometry(x), par = 0, sparse = FALSE))))
  })

  it("uses the crs argument over the file CRS", {
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    arrow::write_parquet(nc_sf[1:3, ], f)
    expect_equal(ddbs_crs(ddbs_open_dataset(f, crs = "EPSG:4326"))$epsg, 4326L)
  })

  it("works with other functions and can be rewritten as WKB GeoParquet", {
    x <- sf::st_transform(nc_sf, 32119)
    f <- tempfile(fileext = ".parquet")
    out <- tempfile(fileext = ".parquet")
    on.exit(unlink(c(f, out)), add = TRUE)
    arrow::write_parquet(x, f)

    ds <- ddbs_open_dataset(f)
    expect_equal(
      as.numeric(ddbs_area(ds, mode = "sf")),
      as.numeric(sf::st_area(x)),
      tolerance = 1e-6
    )

    ddbs_write_dataset(ds, out, quiet = TRUE)
    back <- ddbs_open_dataset(out)
    expect_true(ddbs_crs(back) == sf::st_crs(x))
    expect_equal(nrow(ddbs_collect(back)), nrow(x))
  })

  it("infers multipolygons from the nesting when there is no metadata", {
    conn <- ddbs_temp_conn()
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    DBI::dbExecute(conn, glue::glue(
      "COPY (SELECT [[[{{'x': 0.0::DOUBLE, 'y': 0.0::DOUBLE}}, {{'x': 1.0::DOUBLE, 'y': 0.0::DOUBLE}}, {{'x': 1.0::DOUBLE, 'y': 1.0::DOUBLE}}, {{'x': 0.0::DOUBLE, 'y': 0.0::DOUBLE}}]]] AS geometry) ",
      "TO '{f}' (FORMAT parquet)"
    ))
    back <- suppressWarnings(ddbs_collect(ddbs_open_dataset(f, conn = conn)))
    expect_equal(as.character(sf::st_geometry_type(back)), "MULTIPOLYGON")
  })

  it("errors when the nesting is ambiguous and there is no metadata", {
    conn <- ddbs_temp_conn()
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    DBI::dbExecute(conn, glue::glue(
      "COPY (SELECT [[{{'x': 0.0::DOUBLE, 'y': 0.0::DOUBLE}}, {{'x': 1.0::DOUBLE, 'y': 1.0::DOUBLE}}]] AS geometry) ",
      "TO '{f}' (FORMAT parquet)"
    ))
    expect_error(ddbs_open_dataset(f, conn = conn), "Cannot tell the geometry type")
  })

  it("errors on nested geometry columns that are not GeoArrow", {
    conn <- ddbs_temp_conn()
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    DBI::dbExecute(conn, glue::glue(
      "COPY (SELECT {{'a': 1, 'b': 2}} AS geometry) TO '{f}' (FORMAT parquet)"
    ))
    expect_error(ddbs_open_dataset(f, conn = conn), "nested encoding")
  })

  it("errors on M coordinates", {
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    arrow::write_parquet(sfc_df(sf::st_point(c(1, 2, 3, 4), dim = "XYZM")), f)
    expect_error(ddbs_open_dataset(f), "M coordinates")
  })
})

describe("ddbs_open_dataset() GeoParquet with several geometry columns", {
  conn <- ddbs_temp_conn()
  f <- tempfile(fileext = ".parquet")
  DBI::dbExecute(conn, glue::glue(
    "COPY (SELECT 1 AS id, ",
    "ST_Point(-3.7, 40.4)::GEOMETRY('EPSG:4326') AS a, ",
    "ST_Point(440000, 4474000)::GEOMETRY('EPSG:25830') AS b) ",
    "TO '{f}' (FORMAT parquet)"
  ))
  withr::defer(unlink(f))

  it("uses the declared primary column and its CRS by default", {
    ds <- ddbs_open_dataset(f, conn = conn)
    expect_equal(attr(ds, "sf_column"), "a")
    expect_equal(ddbs_crs(ds)$epsg, 4326L)
    expect_equal(sf::st_crs(ddbs_collect(ds))$epsg, 4326L)
  })

  it("uses the CRS of the column selected with geom_col", {
    ds <- ddbs_open_dataset(f, conn = conn, geom_col = "b")
    expect_equal(attr(ds, "sf_column"), "b")
    expect_equal(ddbs_crs(ds)$epsg, 25830L)
    back <- ddbs_collect(ds)
    expect_equal(sf::st_crs(back)$epsg, 25830L)
    expect_equal(as.numeric(sf::st_coordinates(back)[1, 1:2]), c(440000, 4474000))
  })
})

describe("ddbs_open_dataset() DuckDB file locked by another connection", {
  it("opens the file when its header cannot be read (Windows file lock)", {
    f <- tempfile(fileext = ".duckdb")
    on.exit(unlink(f), add = TRUE)
    suppressMessages(ddbs_write_dataset(nc_ddbs, f, layer = "nc", quiet = TRUE))

    local_mocked_bindings(duckdb_file_info = function(path) {
      list(exists = TRUE, size = file.size(path), valid = FALSE, empty = FALSE, locked = TRUE)
    })
    ds <- ddbs_open_dataset(f, layer = "nc")
    on.exit(ddbs_stop_conn(dbplyr::remote_con(ds)), add = TRUE, after = FALSE)
    expect_equal(nrow(ddbs_collect(ds)), nrow(nc_sf))
  })

  it("reports a locked file in duckdb_file_info() instead of erroring", {
    info <- duckspatial:::duckdb_file_info(tempfile(fileext = ".duckdb"))
    expect_false(info$locked)
    expect_false(info$exists)
  })
})

describe("ddbs_open_dataset() spatial filters", {
  nc_path <- system.file("shape/nc.shp", package = "sf")
  box <- c(-80, 35, -78, 36)
  wake <- nc_sf[nc_sf$NAME == "Wake", ]
  wake_wkb <- sf::st_as_binary(sf::st_geometry(wake))[[1]]

  # rows whose bounding box intersects `box`, computed with sf
  box_sf <- sf::st_as_sfc(sf::st_bbox(
    c(xmin = box[1], ymin = box[2], xmax = box[3], ymax = box[4]), crs = sf::st_crs(nc_sf)
  ))
  nc_bboxes <- do.call(c, lapply(sf::st_geometry(nc_sf), \(g) sf::st_as_sfc(sf::st_bbox(g))))
  sf::st_crs(nc_bboxes) <- sf::st_crs(nc_sf)
  names_box <- nc_sf$NAME[lengths(sf::st_intersects(nc_bboxes, box_sf)) > 0]
  names_wake <- nc_sf$NAME[lengths(sf::st_intersects(nc_sf, wake)) > 0]

  it("filters by bounding box", {
    ds <- ddbs_open_dataset(nc_path, read_shp_mode = "GDAL", spatial_filter_box = box)
    expect_s3_class(ds, "duckspatial_df")
    out <- ddbs_collect(ds)
    expect_setequal(out$NAME, names_box)
    expect_lt(nrow(out), nrow(nc_sf))
    expect_equal(sf::st_crs(out)$epsg, 4267L)
  })

  it("filters by a WKB geometry given as raw or hex", {
    raw_out <- ddbs_collect(ddbs_open_dataset(
      nc_path, read_shp_mode = "GDAL", spatial_filter = wake_wkb
    ))
    hex_out <- ddbs_collect(ddbs_open_dataset(
      nc_path, read_shp_mode = "GDAL",
      spatial_filter = paste(as.character(wake_wkb), collapse = "")
    ))
    expect_setequal(raw_out$NAME, names_wake)
    expect_setequal(hex_out$NAME, names_wake)
  })

  it("combines both filters", {
    out <- ddbs_collect(ddbs_open_dataset(
      nc_path, read_shp_mode = "GDAL",
      spatial_filter = wake_wkb, spatial_filter_box = box
    ))
    expect_setequal(out$NAME, intersect(names_wake, names_box))
  })

  it("works with other GDAL formats", {
    path <- system.file("spatial/countries.geojson", package = "duckspatial")
    all <- ddbs_collect(ddbs_open_dataset(path))
    out <- ddbs_collect(ddbs_open_dataset(path, spatial_filter_box = c(-10, 35, 5, 44)))
    expect_gt(nrow(out), 0)
    expect_lt(nrow(out), nrow(all))
  })

  it("errors on an invalid box", {
    expect_error(ddbs_open_dataset(nc_path, spatial_filter_box = c(1, 2)), "4 finite values")
    expect_error(ddbs_open_dataset(nc_path, spatial_filter_box = c("a", "b", "c", "d")), "4 finite values")
    expect_error(ddbs_open_dataset(nc_path, spatial_filter_box = c(1, 2, NA, 4)), "4 finite values")
    expect_error(ddbs_open_dataset(nc_path, spatial_filter_box = c(10, 0, 0, 10)), "ordered")
  })

  it("errors on an invalid geometry filter", {
    expect_error(ddbs_open_dataset(nc_path, spatial_filter = 1), "WKB geometry")
    expect_error(ddbs_open_dataset(nc_path, spatial_filter = "not hex"), "WKB geometry")
    expect_error(ddbs_open_dataset(nc_path, spatial_filter = c("01", "02")), "WKB geometry")
  })

  it("warns that the filters are ignored with ST_ReadSHP", {
    expect_warning(
      ds <- ddbs_open_dataset(nc_path, spatial_filter_box = box),
      "ignored when"
    )
    expect_equal(nrow(ddbs_collect(ds)), nrow(nc_sf))
  })

  it("filters Parquet files, GeoParquet 1.0 and native geometry", {
    for (version in c("v1", "v2")) {
      f <- tempfile(fileext = ".parquet")
      ddbs_write_dataset(nc_ddbs, f, geoparquet_version = version, quiet = TRUE)
      ds <- expect_no_warning(ddbs_open_dataset(f, spatial_filter_box = box))
      out <- ddbs_collect(ds)
      expect_setequal(out$NAME, names_box)
      expect_equal(sf::st_crs(out)$epsg, 4267L)
      out_wkb <- ddbs_collect(ddbs_open_dataset(f, spatial_filter = wake_wkb))
      expect_setequal(out_wkb$NAME, names_wake)
      unlink(f)
    }
  })

  it("skips row groups of a sorted native-geometry Parquet file", {
    conn <- ddbs_temp_conn()
    ddbs_load(conn, quiet = TRUE)
    DBI::dbExecute(conn, "
      CREATE TABLE pts AS
      SELECT range AS id, ST_Point(random() * 360 - 180, random() * 180 - 90)::GEOMETRY('EPSG:4326') AS geom
      FROM range(300000)
    ")
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(
      as_duckspatial_df(dplyr::tbl(conn, "pts")), f,
      sort = "hilbert", geoparquet_version = "v2", parquet_row_group_size = 30000, quiet = TRUE
    )

    ds <- ddbs_open_dataset(f, conn = conn, spatial_filter_box = c(10, 10, 15, 15))
    plan <- paste(DBI::dbGetQuery(conn, paste0(
      "EXPLAIN ANALYZE ", dbplyr::sql_render(dplyr::count(ds))
    ))[[2]], collapse = "\n")
    scanned <- as.integer(regmatches(plan, regexec("Row Groups Scanned: ([0-9]+) / ([0-9]+)", plan))[[1]][2:3])
    expect_lt(scanned[1], scanned[2])

    expect_equal(
      nrow(ddbs_collect(ds)),
      DBI::dbGetQuery(conn, "SELECT COUNT(*)::INT n FROM pts WHERE geom && ST_MakeEnvelope(10, 10, 15, 15)")$n
    )
  })

  it("uses the bounding-box column declared by GeoParquet 1.1 (covering)", {
    conn <- ddbs_temp_conn()
    ddbs_load(conn, quiet = TRUE)
    # Hilbert-sorted WKB points with a bbox column, as in Overture files.
    # Plain WKB has no geometry statistics: only the bbox column can skip
    # row groups
    src <- "
      SELECT i AS id, ST_AsWKB(g) AS geometry,
             struct_pack(xmin := ST_XMin(g), ymin := ST_YMin(g),
                         xmax := ST_XMax(g), ymax := ST_YMax(g)) AS bbox
      FROM (SELECT i, ST_Point((i % 300) / 3, (i // 300) / 3) AS g FROM range(90000) t(i))
      ORDER BY ST_Hilbert(g, ST_MakeBox2D(ST_Point(0, 0), ST_Point(100, 100)))
    "
    geo <- paste0(
      '{"version":"1.1.0","primary_column":"geometry","columns":{"geometry":',
      '{"encoding":"WKB","geometry_types":["Point"],"covering":{"bbox":{',
      '"xmin":["bbox","xmin"],"ymin":["bbox","ymin"],',
      '"xmax":["bbox","xmax"],"ymax":["bbox","ymax"]}}}}}'
    )
    f_cov <- tempfile(fileext = ".parquet")
    f_plain <- tempfile(fileext = ".parquet")
    on.exit(unlink(c(f_cov, f_plain)), add = TRUE)
    DBI::dbExecute(conn, glue::glue(
      "COPY ({src}) TO '{f_cov}' (FORMAT parquet, ROW_GROUP_SIZE 3000, KV_METADATA {{geo: '{geo}'}})"
    ))
    DBI::dbExecute(conn, glue::glue(
      "COPY (SELECT id, geometry FROM '{f_cov}') TO '{f_plain}' (FORMAT parquet, ROW_GROUP_SIZE 3000)"
    ))

    scanned <- function(ds) {
      plan <- paste(DBI::dbGetQuery(conn, paste0(
        "EXPLAIN ANALYZE ", dbplyr::sql_render(dplyr::count(ds))
      ))[[2]], collapse = "\n")
      as.integer(regmatches(plan, regexec("Row Groups Scanned: ([0-9]+) / ([0-9]+)", plan))[[1]][2:3])
    }
    circle <- DBI::dbGetQuery(conn, "SELECT ST_AsWKB(ST_Buffer(ST_Point(40.5, 40.5), 0.5)) w")$w[[1]]
    filters <- list(
      list(spatial_filter_box = c(40, 40, 41, 41)),
      list(spatial_filter = circle),
      list(spatial_filter = circle, spatial_filter_box = c(40, 40, 40.6, 41))
    )
    for (args in filters) {
      ds_cov <- do.call(ddbs_open_dataset, c(list(f_cov, conn = conn), args))
      ds_plain <- do.call(ddbs_open_dataset, c(list(f_plain, conn = conn), args))
      # bbox alone would keep extra rows: the exact filter must still apply
      ids <- sort(dplyr::pull(ds_cov, id))
      expect_gt(length(ids), 0)
      expect_identical(ids, sort(dplyr::pull(ds_plain, id)))
      expect_lt(scanned(ds_cov)[1], scanned(ds_cov)[2])
      expect_identical(scanned(ds_plain)[1], scanned(ds_plain)[2])
    }

    # union_by_name could give NULL bounds for files without the column
    ds <- ddbs_open_dataset(f_cov, conn = conn, spatial_filter_box = c(40, 40, 41, 41),
                            parquet_union_by_name = TRUE)
    expect_identical(scanned(ds)[1], scanned(ds)[2])
  })

  it("warns that the filters are ignored for DuckDB database files", {
    f <- tempfile(fileext = ".duckdb")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, layer = "nc", quiet = TRUE)
    expect_warning(ds <- ddbs_open_dataset(f, layer = "nc", spatial_filter_box = box), "ignored for DuckDB")
    ddbs_stop_conn(attr(ds, "source_conn"))
  })

  it("still accepts the deprecated gdal_* names, with a warning", {
    lifecycle::expect_deprecated(
      ds <- ddbs_open_dataset(nc_path, read_shp_mode = "GDAL", gdal_spatial_filter_box = box)
    )
    expect_setequal(ddbs_collect(ds)$NAME, names_box)
    lifecycle::expect_deprecated(
      ds <- ddbs_open_dataset(nc_path, read_shp_mode = "GDAL", gdal_spatial_filter = wake_wkb)
    )
    expect_setequal(ddbs_collect(ds)$NAME, names_wake)
    expect_error(
      suppressWarnings(ddbs_open_dataset(
        nc_path, read_shp_mode = "GDAL", gdal_spatial_filter_box = box, spatial_filter_box = box
      )),
      "not together"
    )
  })

  it("no longer accepts gdal_sequential_layer_scan", {
    expect_error(
      ddbs_open_dataset(nc_path, gdal_sequential_layer_scan = TRUE),
      "unused argument"
    )
  })
})

describe("ddbs_open_dataset() reader options", {
  nc_path <- system.file("shape/nc.shp", package = "sf")
  pq <- tempfile(fileext = ".parquet")
  ddbs_write_dataset(nc_ddbs, pq, quiet = TRUE)

  it("parquet_file_row_number adds the row number", {
    out <- ddbs_collect(ddbs_open_dataset(pq, parquet_file_row_number = TRUE))
    expect_equal(sort(out$file_row_number), 0:99)
  })

  it("parquet_filename adds the file name", {
    out <- ddbs_collect(ddbs_open_dataset(pq, parquet_filename = TRUE))
    expect_equal(unique(out$filename), pq)
  })

  it("parquet_hive_partitioning keeps the geometry", {
    ds <- ddbs_open_dataset(pq, parquet_hive_partitioning = FALSE)
    expect_s3_class(ds, "duckspatial_df")
    out <- ddbs_collect(ds)
    expect_equal(nrow(out), nrow(nc_sf))
    expect_s3_class(sf::st_geometry(out), "sfc")
  })

  it("parquet_union_by_name combines files with different columns", {
    dir <- withr::local_tempdir()
    ddbs_write_dataset(dplyr::select(nc_ddbs, NAME), file.path(dir, "a.parquet"), quiet = TRUE)
    ddbs_write_dataset(dplyr::select(nc_ddbs, FIPS), file.path(dir, "b.parquet"), quiet = TRUE)

    out <- ddbs_collect(ddbs_open_dataset(file.path(dir, "*.parquet"), parquet_union_by_name = TRUE))
    expect_true(all(c("NAME", "FIPS") %in% names(out)))
    expect_equal(nrow(out), 2 * nrow(nc_sf))
  })

  it("gdal_keep_wkb returns WKB that can be collected", {
    ds <- ddbs_open_dataset(nc_path, read_shp_mode = "GDAL", gdal_keep_wkb = TRUE)
    desc <- DBI::dbGetQuery(dbplyr::remote_con(ds), paste("DESCRIBE", dbplyr::remote_name(ds)))
    expect_equal(desc$column_type[desc$column_name == "wkb_geometry"], "BLOB")

    out <- ddbs_collect(ds)
    expect_s3_class(out, "sf")
    expect_equal(nrow(out), nrow(nc_sf))
    expect_true(all(diag(sf::st_equals(sf::st_geometry(out), sf::st_geometry(nc_sf), sparse = FALSE))))

    stream <- nanoarrow::as_nanoarrow_array_stream(ds)
    expect_equal(nrow(as.data.frame(stream)), nrow(nc_sf))
  })

  it("gdal_keep_wkb works with the spatial filters", {
    ds <- ddbs_open_dataset(nc_path, read_shp_mode = "GDAL", gdal_keep_wkb = TRUE,
                            spatial_filter_box = c(-80, 35, -78, 36))
    expect_equal(nrow(ddbs_collect(ds)), 24)
  })

  it("gdal_max_batch_size reads every row", {
    ds <- ddbs_open_dataset(nc_path, read_shp_mode = "GDAL", gdal_max_batch_size = 10L)
    expect_equal(nrow(ddbs_collect(ds)), nrow(nc_sf))
  })

  it("gdal_allowed_drivers restricts the GDAL drivers", {
    ds <- ddbs_open_dataset(nc_path, read_shp_mode = "GDAL", gdal_allowed_drivers = "ESRI Shapefile")
    expect_equal(nrow(ddbs_collect(ds)), nrow(nc_sf))
    expect_error(ddbs_open_dataset(nc_path, read_shp_mode = "GDAL", gdal_allowed_drivers = "GPKG"))
  })

  it("gdal_sibling_files is passed to ST_Read", {
    siblings <- paste0(sub("shp$", "", nc_path), c("dbf", "shx", "prj"))
    ds <- ddbs_open_dataset(nc_path, read_shp_mode = "GDAL", gdal_sibling_files = siblings)
    expect_equal(nrow(ddbs_collect(ds)), nrow(nc_sf))
  })
})
