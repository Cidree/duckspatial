testthat::skip_on_cran()
testthat::skip_if_not_installed("duckdb", minimum_version = "1.5.1")
testthat::skip_if_not_installed("sf")

test_that("duckdb geometry type preserves authority and custom CRS literals", {
  conn <- ddbs_temp_conn()

  expect_equal(
    duckspatial:::duckdb_geometry_type(conn, "EPSG:4326"),
    "GEOMETRY('EPSG:4326')"
  )
  expect_equal(duckspatial:::duckdb_geometry_type(conn, NA), "GEOMETRY")

  custom <- "+proj=lcc +lat_0=49 +lon_0=-95 +lat_1=49 +lat_2=77 +datum=NAD83"
  literal <- duckspatial:::crs_to_duckdb_literal(custom)
  expect_equal(literal$kind, "wkt")
  expect_match(
    duckspatial:::duckdb_geometry_type(conn, custom),
    "^GEOMETRY\\('PROJCRS",
    perl = TRUE
  )
})

test_that("ddbs_create_conn persists native CRS metadata in v1.5 storage", {
  db_path <- tempfile(fileext = ".duckdb")
  on.exit(unlink(db_path), add = TRUE)

  conn <- ddbs_create_conn(db_path)
  expect_equal(attr(conn, "duckspatial_storage_mode"), "v2.0.0")
  expect_equal(attr(conn, "duckspatial_storage"), "v2.0.0+")
  on.exit(
    suppressWarnings(try(ddbs_stop_conn(conn), silent = TRUE)),
    add = TRUE
  )
  ddbs_write_table(conn, points_sf[1:3, ], "points", quiet = TRUE)
  ddbs_stop_conn(conn)

  conn2 <- ddbs_create_conn(db_path)
  expect_equal(attr(conn2, "duckspatial_storage_mode"), "v2.0.0")
  expect_equal(attr(conn2, "duckspatial_storage"), "v2.0.0+")
  on.exit(
    suppressWarnings(try(ddbs_stop_conn(conn2), silent = TRUE)),
    add = TRUE
  )
  ds <- as_duckspatial_df("points", conn = conn2)
  geom_col <- attr(ds, "sf_column")

  expect_equal(sf::st_crs(ds)$epsg, 4326)
  expect_false(is.na(duckspatial:::read_native_crs(conn2, "points", geom_col)))
  expect_true(is.na(duckspatial:::get_column_comment(
    conn2,
    "points",
    geom_col
  )))
})

test_that("v1.0.0 storage (Legacy Compatibility) writes and reads CRS column comments", {
  db_path <- tempfile(fileext = ".duckdb")
  on.exit(unlink(db_path), add = TRUE)

  conn <- ddbs_create_conn(db_path, duckdb_storage_version = "v1.0.0")
  expect_equal(attr(conn, "duckspatial_storage_mode"), "legacy")
  on.exit(
    suppressWarnings(try(ddbs_stop_conn(conn), silent = TRUE)),
    add = TRUE
  )
  ddbs_write_table(conn, points_sf[1:3, ], "points", quiet = TRUE)
  geom_col <- get_geom_name(conn, "points")

  comment <- duckspatial:::get_column_comment(conn, "points", geom_col)
  expect_match(comment, "\"duckspatial\"", fixed = TRUE)
  expect_equal(sf::st_crs(ddbs_crs("points", conn = conn))$epsg, 4326)
  ddbs_stop_conn(conn)

  conn2 <- ddbs_create_conn(db_path, duckdb_storage_version = "v1.0.0")
  expect_equal(attr(conn2, "duckspatial_storage_mode"), "legacy")
  on.exit(
    suppressWarnings(try(ddbs_stop_conn(conn2), silent = TRUE)),
    add = TRUE
  )
  expect_equal(sf::st_crs(ddbs_crs("points", conn = conn2))$epsg, 4326)
})

test_that("ddbs_write_dataset writes native DuckDB database files", {
  db_path <- tempfile(fileext = ".duckdb")
  on.exit(unlink(db_path), add = TRUE)

  expect_no_error(
    ddbs_write_dataset(
      points_sf[1:3, ],
      db_path,
      layer = "points",
      quiet = TRUE
    )
  )

  ds <- ddbs_open_dataset(db_path, layer = "points")
  on.exit(
    suppressWarnings(try(
      ddbs_stop_conn(attr(ds, "source_conn")),
      silent = TRUE
    )),
    add = TRUE
  )

  expect_s3_class(ds, "duckspatial_df")
  expect_equal(dplyr::count(ds) |> dplyr::pull(n), 3)
  expect_equal(sf::st_crs(ds)$epsg, 4326)
})

test_that("ddbs_write_dataset v1.0.0 DuckDB output (Legacy Compatibility) writes CRS column comments", {
  db_path <- tempfile(fileext = ".duckdb")
  on.exit(unlink(db_path), add = TRUE)

  expect_no_error(
    ddbs_write_dataset(
      points_sf[1:3, ],
      db_path,
      layer = "points",
      duckdb_storage_version = "v1.0.0",
      quiet = TRUE
    )
  )

  conn <- ddbs_create_conn(db_path, duckdb_storage_version = "v1.0.0")
  expect_equal(attr(conn, "duckspatial_storage_mode"), "legacy")
  on.exit(
    suppressWarnings(try(ddbs_stop_conn(conn), silent = TRUE)),
    add = TRUE
  )

  geom_col <- get_geom_name(conn, "points")
  comment <- duckspatial:::get_column_comment(conn, "points", geom_col)

  expect_match(comment, "\"duckspatial\"", fixed = TRUE)
  expect_equal(sf::st_crs(ddbs_crs("points", conn = conn))$epsg, 4326)
  ddbs_stop_conn(conn)

  expect_no_warning({
    ds <- ddbs_open_dataset(db_path, layer = "points")
  })
  on.exit(
    suppressWarnings(try(
      ddbs_stop_conn(attr(ds, "source_conn")),
      silent = TRUE
    )),
    add = TRUE
  )
  expect_equal(sf::st_crs(ds)$epsg, 4326)
})

test_that("custom proj4 CRS round-trips through native and comment metadata", {
  custom_crs <- paste(
    "+proj=lcc +lat_0=49 +lon_0=-95 +lat_1=49 +lat_2=77",
    "+datum=NAD83 +units=m +no_defs"
  )
  custom_points <- sf::st_sf(
    id = 1:2,
    geom = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(c(1000, 1000)),
      crs = custom_crs
    )
  )

  native_db <- tempfile(fileext = ".duckdb")
  compat_db <- tempfile(fileext = ".duckdb")
  on.exit(unlink(c(native_db, compat_db)), add = TRUE)

  native_conn <- ddbs_create_conn(native_db)
  on.exit(
    suppressWarnings(try(ddbs_stop_conn(native_conn), silent = TRUE)),
    add = TRUE
  )
  ddbs_write_table(native_conn, custom_points, "pts", quiet = TRUE)
  ddbs_stop_conn(native_conn)

  native_conn2 <- ddbs_create_conn(native_db)
  on.exit(
    suppressWarnings(try(ddbs_stop_conn(native_conn2), silent = TRUE)),
    add = TRUE
  )
  native_crs <- ddbs_crs("pts", conn = native_conn2)
  expect_true(duckspatial:::crs_equal(native_crs, sf::st_crs(custom_crs)))
  expect_false(is.na(duckspatial:::read_native_crs(native_conn2, "pts", "geom")))

  compat_conn <- ddbs_create_conn(compat_db, duckdb_storage_version = "v1.0.0")
  on.exit(
    suppressWarnings(try(ddbs_stop_conn(compat_conn), silent = TRUE)),
    add = TRUE
  )
  ddbs_write_table(compat_conn, custom_points, "pts", quiet = TRUE)
  ddbs_stop_conn(compat_conn)

  compat_conn2 <- ddbs_create_conn(compat_db, duckdb_storage_version = "v1.0.0")
  on.exit(
    suppressWarnings(try(ddbs_stop_conn(compat_conn2), silent = TRUE)),
    add = TRUE
  )
  compat_crs <- ddbs_crs("pts", conn = compat_conn2)
  expect_true(duckspatial:::crs_equal(compat_crs, sf::st_crs(custom_crs)))
  expect_true(is.na(duckspatial:::read_native_crs(compat_conn2, "pts", "geom")))
  expect_match(
    duckspatial:::get_column_comment(compat_conn2, "pts", "geom"),
    "\"wkt2_2019\"",
    fixed = TRUE
  )
})


test_that("crs_to_duckdb_literal returns EPSG authority literals for EPSG-backed CRSs", {
  epsg_inputs <- list(
    4326, 3857, 32617, 4267, 2264, "EPSG:4326", "WGS84",
    sf::st_crs(4326)$wkt, sf::st_crs(2264)$wkt,
    sf::st_crs(sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE))
  )
  for (x in epsg_inputs) {
    expect_equal(
      duckspatial:::crs_to_duckdb_literal(x),
      list(literal = paste0("EPSG:", sf::st_crs(x)$epsg), kind = "authority")
    )
  }
})

test_that("crs_to_duckdb_literal keeps non-EPSG authorities, WKT and NA unchanged", {
  expect_equal(
    duckspatial:::crs_to_duckdb_literal("OGC:CRS84"),
    list(literal = "OGC:CRS84", kind = "authority")
  )
  expect_equal(
    duckspatial:::crs_to_duckdb_literal("ESRI:54009"),
    list(literal = "ESRI:54009", kind = "authority")
  )

  custom <- "+proj=lcc +lat_1=33 +lat_2=45 +lat_0=39 +lon_0=-96 +datum=NAD83 +units=m +no_defs"
  expect_equal(
    duckspatial:::crs_to_duckdb_literal(custom),
    list(literal = sf::st_crs(custom)$wkt, kind = "wkt")
  )

  expect_equal(
    duckspatial:::crs_to_duckdb_literal(NA),
    list(literal = NA_character_, kind = "none")
  )
  expect_equal(
    duckspatial:::crs_to_duckdb_literal(NULL),
    list(literal = NA_character_, kind = "none")
  )
})

describe("CRS of declared GEOMETRY('<crs>') columns", {
  conn <- ddbs_temp_conn()
  DBI::dbExecute(conn, "CREATE TABLE empty_crs (g GEOMETRY('EPSG:3857'))")
  DBI::dbExecute(conn, "CREATE TABLE null_crs (g GEOMETRY('EPSG:4326'))")
  DBI::dbExecute(conn, "INSERT INTO null_crs VALUES (NULL)")
  DBI::dbExecute(conn, "CREATE TABLE null_first (g GEOMETRY('EPSG:4326'))")
  DBI::dbExecute(conn, "INSERT INTO null_first VALUES (NULL), (ST_Point(8, 50))")
  DBI::dbExecute(conn, "CREATE TABLE untyped (g GEOMETRY)")

  it("is read from a table with no rows", {
    expect_equal(ddbs_crs("empty_crs", conn = conn)$epsg, 3857L)
  })

  it("is read from a table with only NULL geometries", {
    expect_equal(ddbs_crs("null_crs", conn = conn)$epsg, 4326L)
  })

  it("is read when the first row is NULL", {
    expect_equal(ddbs_crs("null_first", conn = conn)$epsg, 4326L)
  })

  it("is read through a view", {
    DBI::dbExecute(conn, "CREATE VIEW empty_view AS SELECT * FROM empty_crs")
    expect_equal(ddbs_crs("empty_view", conn = conn)$epsg, 3857L)
  })

  it("keeps a custom CRS on an empty table", {
    custom <- sf::st_crs("+proj=lcc +lat_1=33 +lat_2=45 +lat_0=39 +lon_0=-96 +datum=NAD83 +units=m")
    DBI::dbExecute(conn, paste0(
      "CREATE TABLE custom_empty (g ", duckspatial:::duckdb_geometry_type(conn, custom), ")"
    ))
    expect_true(duckspatial:::crs_equal(ddbs_crs("custom_empty", conn = conn), custom))
  })

  it("is NA for an untyped column with no rows", {
    expect_true(is.na(suppressWarnings(ddbs_crs("untyped", conn = conn))))
  })

  it("parses declared types, including quotes and no CRS", {
    parse <- duckspatial:::ddbs_crs_from_geometry_type
    expect_equal(parse("GEOMETRY('EPSG:25830')")$epsg, 25830L)
    expect_true(sf::st_crs(parse("GEOMETRY('OGC:CRS84')")) == sf::st_crs("OGC:CRS84"))
    expect_true(is.na(parse("GEOMETRY")))
    expect_true(is.na(parse("BLOB")))
    expect_true(is.na(parse(NA_character_)))
    expect_true(is.na(parse(c("GEOMETRY('EPSG:4326')", "GEOMETRY"))))
  })
})
