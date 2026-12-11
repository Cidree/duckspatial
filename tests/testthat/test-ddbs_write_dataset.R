
testthat::skip_on_cran()

parquet_geo_crs_metadata <- function(conn, path) {
  path_sql <- as.character(DBI::dbQuoteString(conn, path))
  query <- paste0(
    "SELECT decode(value) AS geo ",
    "FROM parquet_kv_metadata(", path_sql, ") ",
    "WHERE decode(key) = 'geo' ",
    "LIMIT 1"
  )
  res <- DBI::dbGetQuery(conn, query)
  if (nrow(res) == 0) {
    return(NA_character_)
  }

  res$geo[[1]]
}

# Count the rows of a table in a DuckDB file, closing the connection that
# ddbs_open_dataset() opens for it (Windows keeps the file locked otherwise)
duckdb_layer_nrow <- function(path, layer) {
  ds <- ddbs_open_dataset(path, layer = layer)
  on.exit(ddbs_stop_conn(dbplyr::remote_con(ds)), add = TRUE)
  nrow(ddbs_collect(ds))
}

sf_read_parquet_or_null <- function(path) {
  tryCatch(
    sf::st_read(path, quiet = TRUE),
    error = function(e) NULL
  )
}

test_that("ddbs_write_dataset works for Parquet", {
  conn <- ddbs_temp_conn()
  path <- system.file("spatial/countries.geojson", package = "duckspatial")
  ds <- ddbs_open_dataset(path, conn = conn)

  tmp_file <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp_file), add = TRUE)
  expect_no_error(ddbs_write_dataset(ds, tmp_file, quiet = TRUE))
  expect_true(file.exists(tmp_file))

  # Verify reading back
  ds_back <- ddbs_open_dataset(tmp_file, conn = conn)
  expect_equal(dplyr::count(ds_back) |> dplyr::pull(n), 257) # Expect same count
})

test_that("ddbs_write_dataset works for GeoJSON (GDAL)", {
  conn <- ddbs_temp_conn()
  path <- system.file("spatial/countries.geojson", package = "duckspatial")
  ds <- ddbs_open_dataset(path, conn = conn)

  tmp_file <- tempfile(fileext = ".geojson")
  on.exit(unlink(tmp_file), add = TRUE)
  expect_no_error(ddbs_write_dataset(ds, tmp_file, quiet = TRUE))
  expect_true(file.exists(tmp_file))

  # Verify reading back
  ds_back <- ddbs_open_dataset(tmp_file, conn = conn)
  expect_equal(dplyr::count(ds_back) |> dplyr::pull(n), 257)
})


test_that("ddbs_write_dataset overwrite behavior", {
  conn <- ddbs_temp_conn()
  path <- system.file("spatial/countries.geojson", package = "duckspatial")
  ds <- ddbs_open_dataset(path, conn = conn)

  tmp_file <- tempfile(fileext = ".parquet")
  file.create(tmp_file) # Create empty file
  on.exit(unlink(tmp_file), add = TRUE)

  # Ensure file exists to genuinely test overwrite check
  expect_true(file.exists(tmp_file))

  # Should fail by default
  expect_error(ddbs_write_dataset(ds, tmp_file), "already exists")

  # Should succeed with overwrite=TRUE
  expect_no_error(ddbs_write_dataset(ds, tmp_file, overwrite = TRUE, quiet = TRUE))
  expect_gt(file.size(tmp_file), 0)
})

test_that("ddbs_write_dataset partitioning (Parquet)", {
  conn <- ddbs_temp_conn()
  path <- system.file("spatial/countries.geojson", package = "duckspatial")
  ds <- ddbs_open_dataset(path, conn = conn)

  # Add a dummy partition column
  ds_mod <- ds |> dplyr::mutate(part_col = dplyr::if_else(CNTR_NAME == 'Argentina', "AR", "Others"))

  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  tmp_file <- file.path(tmp_dir, "partitioned_countries.parquet")

  expect_no_error(
    ddbs_write_dataset(ds_mod, tmp_file, partitioning = "part_col", quiet = TRUE)
  )

  # Check directory structure
  # print(list.files(tmp_dir, recursive = TRUE))
  # print(list.dirs(tmp_dir))

  # Check if directory structure exists (Hive style)
  # Directories are created INSIDE the target path
  expect_true(dir.exists(file.path(tmp_file, "part_col=AR")))
  expect_true(dir.exists(file.path(tmp_file, "part_col=Others")))
})

test_that("ddbs_write_dataset auto-detects partitioning from grouped data", {
  path <- system.file("spatial/countries.geojson", package = "duckspatial")
  conn <- ddbs_temp_conn()

  ds <- ddbs_open_dataset(path, conn = conn)

  # Group the lazy table
  ds_grouped <- ds |> dplyr::group_by(CNTR_ID)

  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  tmp_file <- file.path(tmp_dir, "auto_partitioned.parquet")

  # Should use CNTR_ID for partitioning automatically
  expect_no_error(
    ddbs_write_dataset(ds_grouped, tmp_file, quiet = TRUE)
  )

  # Verify some partitions exist (CNTR_ID are 2-char codes)
  # Argentina is AR
  expect_true(dir.exists(file.path(tmp_file, "CNTR_ID=AR")))
})

test_that("ddbs_write_dataset validates non-spatial data for spatial format", {
  conn <- ddbs_temp_conn()
  df <- data.frame(a = 1:5, b = letters[1:5])

  tmp_file <- tempfile(fileext = ".geojson")

  expect_error(
    ddbs_write_dataset(df, tmp_file, gdal_driver = "GeoJSON", quiet = TRUE),
    "Input local data must be an 'sf' object"
  )
})

test_that("ddbs_write_dataset fails with plain local data.frame", {
  conn <- ddbs_temp_conn()

  df <- mtcars
  df$geometry <- "POLYGON((0 0, 1 1, 1 0, 0 0))" # Fake geometry column
  tmp_file <- tempfile(fileext = ".parquet")

  # Should fail because it's not an sf object
  expect_error(
    ddbs_write_dataset(df, tmp_file, quiet = TRUE),
    "Input local data must be an 'sf' object"
  )
})

test_that("ddbs_write_dataset fails with fake spatial DuckDB table (wrong type)", {
  conn <- ddbs_temp_conn()

  # Create a table with a column named 'geometry' but it's VARCHAR
  DBI::dbExecute(conn, "CREATE OR REPLACE TABLE fake_spatial AS SELECT 'POINT(0 0)'::VARCHAR AS geometry")
  data <- dplyr::tbl(conn, "fake_spatial")

  tmp_file <- tempfile(fileext = ".parquet")

  # Should fail because type is VARCHAR, not GEOMETRY
  expect_error(
    ddbs_write_dataset(data, tmp_file, quiet = TRUE),
    "does not contain a spatial column of type 'GEOMETRY'"
  )
})

test_that("ddbs_write_dataset CRS override works", {
  skip_if_not_installed("sf")
  conn <- ddbs_temp_conn()
  path <- system.file("spatial/countries.geojson", package = "duckspatial")
  ds <- ddbs_open_dataset(path, conn = conn)

  # Use helper with CRS override - helper passes through kwargs
  tmp_file <- ddbs_create_temp_spatial_file(ds, ext = "geojson", conn = conn, crs = "EPSG:3857")

  # Use sf to verify CRS metadata
  sf_obj <- sf::st_read(tmp_file, quiet = TRUE)
  expect_equal(sf::st_crs(sf_obj)$epsg, 3857)
})

test_that("ddbs_write_dataset works with local sf object", {
  skip_if_not_installed("sf")
  conn <- ddbs_temp_conn()

  # Create simple SF
  poly <- sf::st_sfc(sf::st_polygon(list(matrix(c(0,0, 1,0, 1,1, 0,1, 0,0), ncol=2, byrow=TRUE))))
  sf_obj <- sf::st_sf(id = 1, geometry = poly, crs = 4326)

  tmp_file <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp_file), add = TRUE)

  expect_no_error(ddbs_write_dataset(sf_obj, tmp_file, conn = conn, quiet = TRUE))

  # Read back
  ds_back <- ddbs_open_dataset(tmp_file, conn = conn)
  expect_equal(dplyr::count(ds_back) |> dplyr::pull(n), 1)
  expect_equal(ddbs_crs(ds_back)$epsg, 4326)

  sf_back <- sf_read_parquet_or_null(tmp_file)
  if (!is.null(sf_back)) {
    expect_equal(sf::st_crs(sf_back)$epsg, 4326)
  }
})

test_that("ddbs_write_dataset preserves local sf EPSG CRS in GeoParquet metadata", {
  skip_if_not_installed("sf")
  conn <- ddbs_temp_conn()

  coords <- matrix(
    c(0, 0, 1000000, 0, 1000000, 1000000, 0, 1000000, 0, 0),
    ncol = 2,
    byrow = TRUE
  )
  poly <- sf::st_sfc(sf::st_polygon(list(coords)), crs = 3857)
  sf_obj <- sf::st_sf(id = 1, geometry = poly)

  tmp_file <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp_file), add = TRUE)

  expect_no_error(ddbs_write_dataset(sf_obj, tmp_file, conn = conn, quiet = TRUE))

  crs_meta <- parquet_geo_crs_metadata(conn, tmp_file)
  expect_match(crs_meta, '"authority"\\s*:\\s*"EPSG"')
  expect_match(crs_meta, '"code"\\s*:\\s*"?3857"?')

  sf_back <- sf_read_parquet_or_null(tmp_file)
  if (!is.null(sf_back)) {
    expect_equal(sf::st_crs(sf_back)$epsg, 3857)
    expect_gt(unname(sf::st_bbox(sf_back)[["xmax"]]), 100000)
  }

  ds_back <- ddbs_open_dataset(tmp_file, conn = conn)
  expect_equal(ddbs_crs(ds_back)$epsg, 3857)
})

test_that("ddbs_write_dataset does not invent EPSG CRS metadata for local sf without CRS", {
  skip_if_not_installed("sf")
  conn <- ddbs_temp_conn()

  poly <- sf::st_sfc(sf::st_polygon(list(matrix(c(0,0, 1,0, 1,1, 0,1, 0,0), ncol=2, byrow=TRUE))))
  sf_obj <- sf::st_sf(id = 1, geometry = poly)

  tmp_file <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp_file), add = TRUE)

  expect_no_error(ddbs_write_dataset(sf_obj, tmp_file, conn = conn, quiet = TRUE))

  crs_meta <- parquet_geo_crs_metadata(conn, tmp_file)
  crs_text <- if (is.na(crs_meta)) "" else crs_meta
  expect_false(grepl("EPSG", crs_text, fixed = TRUE))
})

test_that("ddbs_write_dataset preserves local sf non-EPSG CRS in GeoParquet metadata", {
  skip_if_not_installed("sf")
  conn <- ddbs_temp_conn()

  crs <- sf::st_crs("+proj=laea +lat_0=52 +lon_0=10 +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs")
  expect_true(is.na(crs$epsg))

  poly <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0,0, 1,0, 1,1, 0,1, 0,0), ncol=2, byrow=TRUE))),
    crs = crs
  )
  sf_obj <- sf::st_sf(id = 1, geometry = poly)

  tmp_file <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp_file), add = TRUE)

  expect_no_warning(ddbs_write_dataset(sf_obj, tmp_file, conn = conn, quiet = TRUE))
  expect_true(file.exists(tmp_file))

  crs_meta <- parquet_geo_crs_metadata(conn, tmp_file)
  expect_false(is.na(crs_meta))
  expect_match(crs_meta, '"crs"\\s*:\\s*\\{')
  expect_match(crs_meta, '"type"\\s*:\\s*"ProjectedCRS"')

  path_sql <- as.character(DBI::dbQuoteString(conn, tmp_file))
  desc <- DBI::dbGetQuery(conn, paste0("DESCRIBE SELECT * FROM read_parquet(", path_sql, ")"))
  geom_type <- desc$column_type[desc$column_name == attr(sf_obj, "sf_column")]
  expect_true(grepl("^GEOMETRY\\('", geom_type))
  expect_true(grepl("ProjectedCRS", geom_type, fixed = TRUE))

  ds_back <- ddbs_open_dataset(tmp_file, conn = conn)
  ds_crs <- ddbs_crs(ds_back)
  expect_false(is.na(ds_crs))
  expect_true(is.na(ds_crs$epsg))

  sf_back <- sf_read_parquet_or_null(tmp_file)
  if (!is.null(sf_back)) {
    sf_crs <- sf::st_crs(sf_back)
    expect_false(is.na(sf_crs))
    expect_true(is.na(sf_crs$epsg))
  }
})

# Driver validation tests

test_that("ddbs_write_dataset validates invalid driver", {
  conn <- ddbs_temp_conn()
  path <- system.file("spatial/countries.geojson", package = "duckspatial")
  ds <- ddbs_open_dataset(path, conn = conn)

  tmp_file <- tempfile(fileext = ".fake")

  # Should error when specifying non-existent driver
  expect_error(
    ddbs_write_dataset(ds, tmp_file, gdal_driver = "NonExistentDriver", quiet = TRUE),
    "is not available on this system"
  )
})

describe("ddbs_write_dataset()", {
  it("writes to paths containing a single quote", {
    f <- file.path(tempdir(), "it's.parquet")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, quiet = TRUE)
    expect_equal(nrow(ddbs_collect(ddbs_open_dataset(f))), nrow(nc_sf))
  })
})

describe("ddbs_write_dataset() layer argument", {
  countries_path <- system.file("spatial/countries.geojson", package = "duckspatial")

  it("names the GeoPackage layer after the file when layer is NULL", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, quiet = TRUE)
    expect_equal(sf::st_layers(f)$name, tools::file_path_sans_ext(basename(f)))
  })

  it("uses layer as the GeoPackage layer name", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, layer = "counties", quiet = TRUE)
    expect_equal(sf::st_layers(f)$name, "counties")
  })

  it("sets the layer name for data opened with ddbs_open_dataset()", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    ds <- ddbs_open_dataset(countries_path)
    suppressMessages(ddbs_write_dataset(ds, f, layer = "countries_1", quiet = TRUE))
    expect_equal(sf::st_layers(f)$name, "countries_1")
    expect_equal(nrow(sf::st_read(f, quiet = TRUE)), nrow(ddbs_collect(ds)))
  })

  it("names the DuckDB table after the file when layer is NULL", {
    f <- tempfile(fileext = ".duckdb")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, quiet = TRUE)
    expect_equal(duckdb_layer_nrow(f, tools::file_path_sans_ext(basename(f))), nrow(nc_sf))
  })

  it("uses layer as the DuckDB table name", {
    f <- tempfile(fileext = ".duckdb")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, layer = "counties", quiet = TRUE)
    expect_equal(duckdb_layer_nrow(f, "counties"), nrow(nc_sf))
  })

  it("errors when layer and options$LAYER_NAME conflict", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    expect_error(
      ddbs_write_dataset(nc_ddbs, f, layer = "a", options = list(LAYER_NAME = "b"), quiet = TRUE),
      "Conflicting layer names"
    )
  })

  it("errors with an invalid layer", {
    f <- tempfile(fileext = ".gpkg")
    expect_error(ddbs_write_dataset(nc_ddbs, f, layer = 1, quiet = TRUE), "layer")
    expect_error(ddbs_write_dataset(nc_ddbs, f, layer = c("a", "b"), quiet = TRUE), "layer")
  })
})

describe("ddbs_write_dataset() multi-layer output", {
  layer_counts <- function(path) {
    l <- sf::st_layers(path)
    stats::setNames(l$features, l$name)
  }

  it("adds a second layer to an existing GeoPackage", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, layer = "nc_1", quiet = TRUE)
    ddbs_write_dataset(head(nc_ddbs, 10), f, layer = "nc_2", quiet = TRUE)
    expect_equal(layer_counts(f), c(nc_1 = nrow(nc_sf), nc_2 = 10))
  })

  it("errors on an existing layer without overwrite and keeps the file", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, layer = "nc_1", quiet = TRUE)
    ddbs_write_dataset(nc_ddbs, f, layer = "nc_2", quiet = TRUE)
    expect_error(
      ddbs_write_dataset(nc_ddbs, f, layer = "nc_2", quiet = TRUE),
      "already exists"
    )
    expect_equal(layer_counts(f), c(nc_1 = nrow(nc_sf), nc_2 = nrow(nc_sf)))
  })

  it("replaces only the target layer with overwrite = TRUE", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, layer = "nc_1", quiet = TRUE)
    ddbs_write_dataset(nc_ddbs, f, layer = "nc_2", quiet = TRUE)
    ddbs_write_dataset(head(nc_ddbs, 5), f, layer = "nc_2", overwrite = TRUE, quiet = TRUE)
    expect_equal(layer_counts(f), c(nc_1 = nrow(nc_sf), nc_2 = 5))
  })

  it("adds an sf layer to an existing GeoPackage and keeps its CRS", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, layer = "nc_1", quiet = TRUE)
    ddbs_write_dataset(nc_sf, f, layer = "nc_sf", quiet = TRUE)
    expect_equal(layer_counts(f), c(nc_1 = nrow(nc_sf), nc_sf = nrow(nc_sf)))
    expect_equal(sf::st_crs(sf::st_read(f, layer = "nc_sf", quiet = TRUE))$epsg, sf::st_crs(nc_sf)$epsg)
  })

  it("adds a second layer to an existing SQLite file", {
    f <- tempfile(fileext = ".sqlite")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, layer = "nc_1", quiet = TRUE)
    ddbs_write_dataset(head(nc_ddbs, 10), f, layer = "nc_2", quiet = TRUE)
    expect_equal(layer_counts(f), c(nc_1 = nrow(nc_sf), nc_2 = 10))
  })

  it("adds and replaces tables in an existing DuckDB file", {
    f <- tempfile(fileext = ".duckdb")
    on.exit(unlink(f), add = TRUE)
    suppressWarnings(suppressMessages({
      ddbs_write_dataset(nc_ddbs, f, layer = "nc_1", quiet = TRUE)
      ddbs_write_dataset(head(nc_ddbs, 10), f, layer = "nc_2", quiet = TRUE)
    }))
    expect_error(
      suppressWarnings(suppressMessages(ddbs_write_dataset(nc_ddbs, f, layer = "nc_2", quiet = TRUE))),
      "already exists"
    )
    suppressWarnings(suppressMessages(
      ddbs_write_dataset(head(nc_ddbs, 5), f, layer = "nc_2", overwrite = TRUE, quiet = TRUE)
    ))
    expect_equal(duckdb_layer_nrow(f, "nc_1"), nrow(nc_sf))
    expect_equal(duckdb_layer_nrow(f, "nc_2"), 5)
  })

  it("still errors for an existing single-layer file without overwrite", {
    f <- tempfile(fileext = ".geojson")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, quiet = TRUE)
    expect_error(ddbs_write_dataset(nc_ddbs, f, quiet = TRUE), "already exists")
  })
})

describe("ddbs_write_dataset() GeoParquet CRS", {

  it("keeps the CRS of a shapefile read with ST_ReadSHP", {
    conn <- ddbs_temp_conn()
    tmp_shp <- ddbs_create_temp_spatial_file(
      sf::st_transform(argentina_sf, 4258), ext = "shp", conn = conn
    )
    ds <- ddbs_open_dataset(tmp_shp, conn = conn)

    tmp_file <- tempfile(fileext = ".parquet")
    on.exit(unlink(tmp_file), add = TRUE)
    ddbs_write_dataset(ds, tmp_file, quiet = TRUE)

    expect_match(parquet_geo_crs_metadata(conn, tmp_file), '"crs"')
    expect_equal(ddbs_crs(ddbs_open_dataset(tmp_file, conn = conn))$epsg, 4258)
  })

  it("uses the duckspatial_df CRS when the column has none", {
    conn <- ddbs_temp_conn()
    DBI::dbExecute(conn, "CREATE TABLE no_crs AS SELECT 1 AS id, ST_Point(-3, 40) AS geom")
    ds <- as_duckspatial_df("no_crs", conn = conn, crs = "EPSG:4258")

    tmp_file <- tempfile(fileext = ".parquet")
    on.exit(unlink(tmp_file), add = TRUE)
    ddbs_write_dataset(ds, tmp_file, quiet = TRUE)

    expect_equal(ddbs_crs(ddbs_open_dataset(tmp_file, conn = conn))$epsg, 4258)
  })

  it("applies `crs` to duckspatial_df input without reprojecting", {
    conn <- ddbs_temp_conn()
    ds <- as_duckspatial_df(argentina_sf, conn = conn)

    tmp_file <- tempfile(fileext = ".parquet")
    on.exit(unlink(tmp_file), add = TRUE)
    ddbs_write_dataset(ds, tmp_file, crs = "EPSG:4258", quiet = TRUE)

    back <- ddbs_open_dataset(tmp_file, conn = conn)
    expect_equal(ddbs_crs(back)$epsg, 4258)
    expect_equal(
      sf::st_bbox(ddbs_collect(back)),
      sf::st_bbox(argentina_sf),
      ignore_attr = TRUE
    )
  })

  it("applies `crs` to sf input, with or without a CRS", {
    conn <- ddbs_temp_conn()
    no_crs <- argentina_sf
    sf::st_crs(no_crs) <- NA

    for (x in list(argentina_sf, no_crs)) {
      tmp_file <- tempfile(fileext = ".parquet")
      ddbs_write_dataset(x, tmp_file, conn = conn, crs = "EPSG:4258", quiet = TRUE)
      expect_equal(ddbs_crs(ddbs_open_dataset(tmp_file, conn = conn))$epsg, 4258)
      unlink(tmp_file)
    }
  })
})

describe("ddbs_write_dataset() options argument", {
  it("passes Parquet options such as COMPRESSION_LEVEL and PARQUET_VERSION", {
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    expect_no_error(ddbs_write_dataset(
      nc_ddbs, f,
      parquet_compression = "zstd",
      options = list(COMPRESSION_LEVEL = 22, PARQUET_VERSION = "v2"),
      quiet = TRUE
    ))
    conn <- ddbs_temp_conn()
    meta <- DBI::dbGetQuery(conn, paste0(
      "SELECT DISTINCT compression FROM parquet_metadata(",
      DBI::dbQuoteString(conn, f), ")"
    ))
    expect_equal(meta$compression, "ZSTD")
    expect_equal(nrow(ddbs_collect(ddbs_open_dataset(f))), nrow(nc_sf))
  })

  it("passes CSV options such as DELIMITER", {
    f <- tempfile(fileext = ".csv")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_ddbs, f, options = list(DELIMITER = ";"), quiet = TRUE)
    expect_match(readLines(f, n = 1), ";")
  })

  it("accepts several layer creation options", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    expect_no_error(ddbs_write_dataset(
      nc_ddbs, f,
      layer_creation_options = c("WRITE_BBOX=YES", "SPATIAL_INDEX=NO"),
      quiet = TRUE
    ))
    expect_equal(nrow(sf::st_read(f, quiet = TRUE)), nrow(nc_sf))
  })

  it("accepts character vectors in options", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    expect_no_error(ddbs_write_dataset(
      nc_ddbs, f,
      options = list(DATASET_CREATION_OPTIONS = c("VERSION=1.4", "ADD_GPKG_OGR_CONTENTS=YES")),
      quiet = TRUE
    ))
    expect_equal(nrow(sf::st_read(f, quiet = TRUE)), nrow(nc_sf))
  })

  it("warns that options are ignored for DuckDB database output", {
    f <- tempfile(fileext = ".duckdb")
    on.exit(unlink(f), add = TRUE)
    expect_warning(
      ddbs_write_dataset(nc_ddbs, f, options = list(COMPRESSION_LEVEL = 22), quiet = TRUE),
      "ignored"
    )
  })
})

describe("ddbs_write_dataset() geoparquet_version argument", {
  conn <- ddbs_temp_conn()

  parquet_geo_info <- function(path) {
    path_sql <- as.character(DBI::dbQuoteString(conn, path))
    geo <- parquet_geo_crs_metadata(conn, path)
    lt <- DBI::dbGetQuery(conn, paste0(
      "SELECT logical_type::VARCHAR AS lt FROM parquet_schema(", path_sql, ")"
    ))$lt
    list(
      version = if (is.na(geo)) NA_character_ else jsonlite::fromJSON(geo)$version,
      native = any(grepl("^GeometryType", lt))
    )
  }

  expected <- list(
    v1   = list(version = "1.0.0", native = FALSE),
    v2   = list(version = "2.0.0", native = TRUE),
    both = list(version = "1.0.0", native = TRUE),
    none = list(version = NA_character_, native = TRUE)
  )

  for (v in names(expected)) {
    local({
      v <- v
      it(paste0("writes GeoParquet '", v, "' and keeps the CRS"), {
        f <- tempfile(fileext = ".parquet")
        on.exit(unlink(f), add = TRUE)
        ddbs_write_dataset(nc_ddbs, f, geoparquet_version = v, quiet = TRUE)

        expect_equal(parquet_geo_info(f), expected[[v]])

        back <- ddbs_open_dataset(f, conn = conn)
        expect_equal(nrow(ddbs_collect(back)), nrow(nc_sf))
        expect_true(ddbs_crs(back) == sf::st_crs(nc_sf))
      })
    })
  }

  it("is case-insensitive and works with sf input", {
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    ddbs_write_dataset(nc_sf, f, geoparquet_version = "V2", quiet = TRUE)
    expect_equal(parquet_geo_info(f), expected$v2)
    expect_true(ddbs_crs(ddbs_open_dataset(f, conn = conn)) == sf::st_crs(nc_sf))
  })

  it("keeps a custom (non-EPSG) CRS with GeoParquet v2", {
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    custom <- sf::st_crs("+proj=laea +lat_0=40 +lon_0=-3 +datum=WGS84 +units=m")
    x <- sf::st_transform(nc_sf[1:5, ], custom)
    ddbs_write_dataset(x, f, geoparquet_version = "v2", quiet = TRUE)
    back <- ddbs_collect(ddbs_open_dataset(f, conn = conn))
    expect_true(sf::st_crs(back) == custom)
  })

  it("accepts a matching options$GEOPARQUET_VERSION", {
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    expect_no_error(ddbs_write_dataset(
      nc_ddbs, f, geoparquet_version = "v2",
      options = list(GEOPARQUET_VERSION = "V2"), quiet = TRUE
    ))
  })

  it("errors when geoparquet_version and options$GEOPARQUET_VERSION conflict", {
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    expect_error(
      ddbs_write_dataset(
        nc_ddbs, f, geoparquet_version = "v2",
        options = list(GEOPARQUET_VERSION = "V1"), quiet = TRUE
      ),
      "Conflicting GeoParquet versions"
    )
    expect_false(file.exists(f))
  })

  it("errors with an invalid geoparquet_version", {
    f <- tempfile(fileext = ".parquet")
    expect_error(ddbs_write_dataset(nc_ddbs, f, geoparquet_version = "v1.1", quiet = TRUE), "geoparquet_version")
    expect_error(ddbs_write_dataset(nc_ddbs, f, geoparquet_version = 2, quiet = TRUE), "geoparquet_version")
    expect_error(ddbs_write_dataset(nc_ddbs, f, geoparquet_version = c("v1", "v2"), quiet = TRUE), "geoparquet_version")
  })

  it("warns that geoparquet_version is ignored for other formats", {
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    expect_warning(
      ddbs_write_dataset(nc_ddbs, f, geoparquet_version = "v2", quiet = TRUE),
      "ignored"
    )
    expect_true(file.exists(f))
  })
})

# Hilbert keys of a Parquet file, in file order (NULL for NULL/empty geometries)
parquet_hilbert_keys <- function(conn, path) {
  p <- as.character(DBI::dbQuoteString(conn, path))
  desc <- DBI::dbGetQuery(conn, paste0("DESCRIBE SELECT * FROM read_parquet(", p, ")"))
  g <- as.character(DBI::dbQuoteIdentifier(conn, desc$column_name[grepl("^GEOMETRY", desc$column_type)][1]))
  DBI::dbGetQuery(conn, paste0(
    "SELECT CASE WHEN ST_IsEmpty(", g, ") THEN NULL ELSE ST_Hilbert(", g,
    ", (SELECT ST_Extent(ST_Extent_Agg(", g, ")) FROM read_parquet(", p, "))) END AS h ",
    "FROM read_parquet(", p, ")"
  ))$h
}

# non-decreasing keys, NULL keys last
is_hilbert_sorted <- function(h) {
  !is.unsorted(h[!is.na(h)]) && identical(is.na(h), sort(is.na(h)))
}

describe("ddbs_write_dataset() sort argument", {
  conn <- ddbs_temp_conn()
  ddbs_load(conn, quiet = TRUE)

  it("writes duckspatial_df and sf input in Hilbert order", {
    f_raw <- tempfile(fileext = ".parquet")
    f_ddbs <- tempfile(fileext = ".parquet")
    f_sf <- tempfile(fileext = ".parquet")
    on.exit(unlink(c(f_raw, f_ddbs, f_sf)), add = TRUE)

    ddbs_write_dataset(nc_ddbs, f_raw, quiet = TRUE)
    ddbs_write_dataset(nc_ddbs, f_ddbs, sort = "hilbert", quiet = TRUE)
    ddbs_write_dataset(nc_sf, f_sf, sort = "Hilbert", quiet = TRUE)

    # the input is not already in Hilbert order, so the test is meaningful
    expect_false(is_hilbert_sorted(parquet_hilbert_keys(conn, f_raw)))
    expect_true(is_hilbert_sorted(parquet_hilbert_keys(conn, f_ddbs)))
    expect_true(is_hilbert_sorted(parquet_hilbert_keys(conn, f_sf)))
    expect_setequal(ddbs_collect(ddbs_open_dataset(f_ddbs, conn = conn))$FIPS, nc_sf$FIPS)
  })

  it("sorts a non-deterministic lazy query (source read once)", {
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    x <- nc_ddbs |> dplyr::slice_sample(n = 50)
    ddbs_write_dataset(x, f, sort = "hilbert", quiet = TRUE)
    h <- parquet_hilbert_keys(conn, f)
    expect_length(h, 50)
    expect_true(is_hilbert_sorted(h))
  })

  it("places NULL and empty geometries last", {
    f <- tempfile(fileext = ".parquet")
    on.exit(unlink(f), add = TRUE)
    DBI::dbExecute(conn, paste(
      "CREATE OR REPLACE TABLE sort_nulls AS SELECT * FROM (VALUES",
      "(1, ST_Point(10, 10)::GEOMETRY('EPSG:4326')), (2, NULL::GEOMETRY('EPSG:4326')),",
      "(3, 'POINT EMPTY'::GEOMETRY('EPSG:4326')), (4, ST_Point(0, 0)::GEOMETRY('EPSG:4326'))) v(id, geom)"
    ))
    ddbs_write_dataset(dplyr::tbl(conn, "sort_nulls"), f, sort = "hilbert", quiet = TRUE)
    out <- DBI::dbGetQuery(conn, paste0("SELECT id FROM read_parquet(", DBI::dbQuoteString(conn, f), ")"))
    expect_equal(out$id[1:2], c(4L, 1L))
    expect_setequal(out$id[3:4], c(2L, 3L))
  })

  it("warns that sort is ignored for other formats and multi-file writes", {
    f <- tempfile(fileext = ".csv")
    on.exit(unlink(f), add = TRUE)
    expect_warning(ddbs_write_dataset(nc_ddbs, f, sort = "hilbert", quiet = TRUE), "ignored")
    expect_true(file.exists(f))

    d <- tempfile()
    dir.create(d)
    on.exit(unlink(d, recursive = TRUE), add = TRUE)
    expect_warning(
      ddbs_write_dataset(nc_ddbs, file.path(d, "parts.parquet"), sort = "hilbert",
                         partitioning = "SID74", quiet = TRUE),
      "ignored"
    )
    expect_warning(
      ddbs_write_dataset(nc_ddbs, file.path(d, "split.parquet"), sort = "hilbert",
                         options = list(file_size_bytes = "1MB"), quiet = TRUE),
      "ignored"
    )
  })

  it("errors with an invalid sort", {
    f <- tempfile(fileext = ".parquet")
    expect_error(ddbs_write_dataset(nc_ddbs, f, sort = "zorder", quiet = TRUE), "sort")
    expect_error(ddbs_write_dataset(nc_ddbs, f, sort = TRUE, quiet = TRUE), "sort")
    expect_false(file.exists(f))
  })
})
describe("ddbs_write_dataset() GDAL writes on Windows", {
  threads_of <- function(conn) {
    as.integer(DBI::dbGetQuery(conn, "SELECT current_setting('threads') AS t")$t)
  }

  it("uses a single thread only on Windows with duckdb >= 2.0.0", {
    expect_true(duckspatial:::gdal_write_single_thread("windows", package_version("2.0.0")))
    expect_true(duckspatial:::gdal_write_single_thread("windows", package_version("2.1.0")))
    expect_false(duckspatial:::gdal_write_single_thread("windows", package_version("1.5.6")))
    expect_false(duckspatial:::gdal_write_single_thread("unix", package_version("2.0.1")))
  })

  it("writes and restores the thread count when single-threaded", {
    conn <- ddbs_temp_conn()
    DBI::dbExecute(conn, "SET threads = 3")
    x <- as_duckspatial_df(nc_sf, conn = conn)
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)

    seen <- NULL
    local_mocked_bindings(
      gdal_write_single_thread = function(...) TRUE,
      gdal_add_layer = function(...) stop("unused")
    )
    real_set_threads <- duckspatial:::set_duckdb_threads
    trace_threads <- function(conn, threads) {
      restore <- real_set_threads(conn, threads)
      seen <<- threads_of(conn)
      restore
    }
    local_mocked_bindings(set_duckdb_threads = trace_threads)

    ddbs_write_dataset(x, f, conn = conn, quiet = TRUE)
    expect_equal(seen, 1L)
    expect_equal(threads_of(conn), 3L)
    expect_equal(nrow(sf::st_read(f, quiet = TRUE)), nrow(nc_sf))
  })

  it("restores the thread count when the write fails", {
    conn <- ddbs_temp_conn()
    DBI::dbExecute(conn, "SET threads = 3")
    x <- as_duckspatial_df(nc_sf, conn = conn)
    local_mocked_bindings(gdal_write_single_thread = function(...) TRUE)
    bad <- file.path(tempfile(), "missing_dir", "out.gpkg")
    expect_error(ddbs_write_dataset(x, bad, conn = conn, quiet = TRUE))
    expect_equal(threads_of(conn), 3L)
  })

  it("does not change the thread count otherwise", {
    conn <- ddbs_temp_conn()
    DBI::dbExecute(conn, "SET threads = 3")
    x <- as_duckspatial_df(nc_sf, conn = conn)
    f <- tempfile(fileext = ".gpkg")
    on.exit(unlink(f), add = TRUE)
    local_mocked_bindings(
      gdal_write_single_thread = function(...) FALSE,
      set_duckdb_threads = function(...) stop("should not be called")
    )
    expect_no_error(ddbs_write_dataset(x, f, conn = conn, quiet = TRUE))
    expect_equal(threads_of(conn), 3L)
  })
})

