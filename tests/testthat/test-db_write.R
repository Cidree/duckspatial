# skip tests on CRAN
skip_if(Sys.getenv("TEST_ONE") != "")
testthat::skip_on_cran()
testthat::skip_if_not_installed("duckdb")
skip_if_not_installed("sf")

# 0. Test ddbs_temp_conn helper ----
test_that("ddbs_temp_conn creates valid auto-closing connection", {
  # Test that connection is valid
  conn <- ddbs_temp_conn()
  expect_true(DBI::dbIsValid(conn))
  
  # Test that connection works
  result <- DBI::dbGetQuery(conn, "SELECT 1 AS test")
  expect_equal(result$test, 1)
})

test_that("ddbs_temp_conn auto-closes on function exit", {
  # Create a helper function that uses ddbs_temp_conn
  get_conn_status <- function() {
    conn <- ddbs_temp_conn()
    # Return the connection object so we can check it after func exits
    conn
  }
  
  # Call the function - connection should be closed after it returns
  returned_conn <- get_conn_status()
  
  # Connection should be invalid (closed) after function returned
  expect_false(DBI::dbIsValid(returned_conn))
})

# create duckdb connection
conn_test <- duckspatial::ddbs_create_conn()

# 1. Basic functionality with sf objects ----
test_that("ddbs_write_table writes an sf object to a new table", {
  # Write the points_sf data to a new table
  table_name <- "test_points_write"
  expect_true(ddbs_write_table(conn_test, points_sf, table_name, overwrite = TRUE))

  # Verify the table exists
  all_tables <- DBI::dbListTables(conn_test)
  expect_true(table_name %in% all_tables)

  # Verify the content
  result <- ddbs_read_table(conn_test, table_name)
  expect_s3_class(result, "sf")
  expect_equal(nrow(result), nrow(points_sf))
  expect_equal(sf::st_crs(result), sf::st_crs(points_sf))
})

test_that("ddbs_write_table respects the overwrite argument", {
  table_name <- "test_overwrite"
  # Write initial data
  ddbs_write_table(conn_test, points_sf, table_name, overwrite = TRUE)

  # Expect an error when trying to overwrite without permission
  expect_error(
    ddbs_write_table(conn_test, points_sf, table_name, overwrite = FALSE),
    "already present"
  )

  # Overwrite with new data (countries_sf)
  expect_true(ddbs_write_table(conn_test, countries_sf, table_name, overwrite = TRUE))

  # Verify the new data is in the table
  result <- ddbs_read_table(conn_test, table_name)
  expect_equal(nrow(result), nrow(countries_sf))
})

test_that("ddbs_write_table handles different geometry types", {
  # Create some test data with different geometry types
  line <- sf::st_as_sfc("LINESTRING(0 0, 1 1)") |>
    sf::st_sf(id = 1, geom = _)
  polygon <- sf::st_as_sfc("POLYGON((0 0, 1 0, 1 1, 0 1, 0 0))") |>
    sf::st_sf(id = 1, geom = _)

  # Write LINESTRING
  table_line <- "test_line"
  ddbs_write_table(conn_test, line, table_line, overwrite = TRUE)
  result_line <- ddbs_read_table(conn_test, table_line)
  expect_s3_class(result_line, "sf")
  expect_equal(sf::st_geometry_type(result_line) |> as.character(), "LINESTRING")

  # Write POLYGON
  table_polygon <- "test_polygon"
  ddbs_write_table(conn_test, polygon, table_polygon, overwrite = TRUE)
  result_polygon <- ddbs_read_table(conn_test, table_polygon)
  expect_s3_class(result_polygon, "sf")
  expect_equal(sf::st_geometry_type(result_polygon) |> as.character(), "POLYGON")
})

test_that("ddbs_write_table stores CRS information correctly", {
  table_name <- "test_crs_storage"
  ddbs_write_table(conn_test, points_sf, table_name, overwrite = TRUE)

  # Query the crs
  crs_info <- DBI::dbGetQuery(
    conn_test, 
    glue::glue("SELECT ST_CRS(geometry) FROM {table_name} LIMIT 1")
  ) |> as.character()
  expect_equal(crs_info, "EPSG:4326")
})

# 2. Writing from file paths ----
test_that("ddbs_write_table can write from a .geojson file path", {
  file_path <- system.file("spatial/countries.geojson", package = "duckspatial")
  table_name <- "countries_from_file_write"

  expect_true(ddbs_write_table(conn_test, file_path, table_name, overwrite = TRUE))

  # Verify table exists and has content
  all_tables <- DBI::dbListTables(conn_test)
  expect_true(table_name %in% all_tables)
  count <- DBI::dbGetQuery(conn_test, glue::glue("SELECT COUNT(*) FROM {table_name}"))
  expect_gt(count[[1]], 0)

  # Verify CRS is stored
  crs_info <- DBI::dbGetQuery(
    conn_test, 
    glue::glue("SELECT ST_CRS(geom) FROM {table_name} LIMIT 1")
  ) |> as.character()
  expect_true(!is.na(crs_info) && nchar(crs_info) > 0)
})

# 3. Edge cases and errors ----
test_that("ddbs_write_table handles sf objects with no CRS", {
  points_no_crs <- points_sf
  sf::st_crs(points_no_crs) <- NA
  table_name <- "test_no_crs"

  ddbs_write_table(conn_test, points_no_crs, table_name, overwrite = TRUE)

  # Check that the crs_duckspatial column does NOT exist
  # Because we skip creating it when CRS is missing
  crs <- DBI::dbGetQuery(
    conn_test,
    "SELECT ST_CRS(geometry) as crs FROM test_no_crs LIMIT 1;"
  )$crs
  expect_true(is.na(crs))
})

test_that("ddbs_write_table respects temp_view = TRUE", {
  table_name <- "test_temp_view_write"
  
  # Write with temp_view = TRUE
  expect_true(ddbs_write_table(conn_test, points_sf, table_name, temp_view = TRUE, overwrite = TRUE))
  
  # The requested name should be queryable through the typed temp view
  all_tables <- DBI::dbListTables(conn_test)
  expect_true(table_name %in% all_tables)

  # The raw Arrow view is hidden behind the typed SQL view
  arrow_views <- duckdb::duckdb_list_arrow(conn_test)
  expect_true(paste0("__raw_", table_name) %in% arrow_views)
  
  # Should be readable
  result <- ddbs_read_table(conn_test, table_name)
  expect_s3_class(result, "sf")
  expect_equal(nrow(result), nrow(points_sf))
})

# Disconnect
duckdb::dbDisconnect(conn_test)

# 4. New functionality: duckspatial_df and existing CRS columns ----
test_that("ddbs_write_table can write a duckspatial_df object", {
  conn_new <- ddbs_temp_conn()
  
  # Create a duckspatial_df
  ddbs_write_table(conn_new, points_sf, "points_source", overwrite = TRUE)
  df_lazy <- ddbs_read_table(conn_new, "points_source") |>
    as_duckspatial_df()
  
  table_name <- "points_from_lazy"
  
  # This should now work (previously failed with "Expected string vector of length 1")
  expect_true(ddbs_write_table(conn_new, df_lazy, table_name, overwrite = TRUE))
  
  # Verify result
  result <- ddbs_read_table(conn_new, table_name)
  expect_equal(nrow(result), nrow(points_sf))
  expect_equal(sf::st_crs(result), sf::st_crs(points_sf))
})


test_that("ddbs_write_table throws error for unsupported input", {
  conn_new <- ddbs_temp_conn()
  
  expect_error(
    ddbs_write_table(conn_new, list(a = 1), "bad_input"),
    "must be an .*sf.* object"
  )
})

test_that("ddbs_write_table with temp_view=TRUE works for duckspatial_df", {
  conn_new <- ddbs_temp_conn()
  
  # Create a duckspatial_df first
  ddbs_write_table(conn_new, points_sf, "points_src", overwrite = TRUE)
  df_lazy <- ddbs_read_table(conn_new, "points_src") |>
    as_duckspatial_df()
  
  view_name <- "points_lazy_view"
  
  # This should work with temp_view = TRUE
  expect_true(ddbs_write_table(conn_new, df_lazy, view_name, temp_view = TRUE, overwrite = TRUE))
  
  # Verify the typed view was created and backed by a hidden raw Arrow view
  all_tables <- DBI::dbListTables(conn_new)
  expect_true(view_name %in% all_tables)

  arrow_views <- duckdb::duckdb_list_arrow(conn_new)
  expect_true(paste0("__raw_", view_name) %in% arrow_views)
  
  # Should be queryable
  result <- ddbs_read_table(conn_new, view_name)
  expect_equal(nrow(result), nrow(points_sf))
})

test_that("ddbs_write_table on a parquet path errors without a CRS warning (#166)", {
  conn_new <- ddbs_temp_conn()
  parquet_path <- tempfile(fileext = ".parquet")
  ddbs_write_dataset(points_sf, parquet_path, quiet = TRUE)
  on.exit(unlink(parquet_path), add = TRUE)

  expect_no_warning(
    expect_error(ddbs_write_table(conn_new, parquet_path, "pq", quiet = TRUE), "parquet")
  )
})


# 5. Fast write paths (sf register + CTAS, same-connection CTAS) ----
describe("ddbs_write_table() sf fast path", {

  it("keeps column types, row order, CRS and geometry", {
    conn <- ddbs_temp_conn()
    x <- points_sf[1:50, ]
    x$chr <- rep(c("a", NA), 25)
    x$fac <- factor(rep(c("lo", "hi"), 25))
    x$dt  <- as.Date("2020-01-01") + 0:49
    x$ts  <- as.POSIXct("2021-05-01 12:00:00", tz = "UTC") + 0:49
    x$lg  <- rep(c(TRUE, FALSE), 25)
    x$ord <- 50:1

    ddbs_write_table(conn, x, "types_t", quiet = TRUE)

    cols <- DBI::dbGetQuery(conn, "DESCRIBE types_t")
    types <- stats::setNames(cols$column_type, cols$column_name)
    expect_equal(unname(types[c("chr", "fac", "dt", "ts", "lg", "ord")]),
                 c("VARCHAR", "ENUM('hi', 'lo')", "DATE", "TIMESTAMP", "BOOLEAN", "INTEGER"))
    expect_equal(unname(types["geometry"]), "GEOMETRY('EPSG:4326')")

    res <- DBI::dbGetQuery(conn, "SELECT ord, chr, ST_AsWKB(geometry) AS wkb FROM types_t")
    expect_equal(res$ord, x$ord)
    expect_equal(res$chr, x$chr)
    expect_equal(lapply(res$wkb, as.raw),
                 lapply(sf::st_as_binary(sf::st_geometry(x)), as.raw))
  })

  it("writes mixed XYZ / XY / EMPTY geometries", {
    conn <- ddbs_temp_conn()
    mixed <- sf::st_sf(
      id = 1:4,
      geometry = sf::st_sfc(
        sf::st_point(c(1, 2, 3)), sf::st_point(c(1, 2)), sf::st_point(),
        sf::st_linestring(matrix(c(0.5, 1.5, 0.5, 1.5), 2)),
        crs = 4326
      )
    )
    expect_true(ddbs_write_table(conn, mixed, "mixed", quiet = TRUE))
    wkt <- DBI::dbGetQuery(conn, "SELECT ST_AsText(geometry) AS t FROM mixed ORDER BY id")$t
    expect_equal(wkt, c("POINT Z (1 2 3)", "POINT (1 2)", "POINT EMPTY",
                        "LINESTRING (0.5 0.5, 1.5 1.5)"))
  })

  it("handles integer coordinates, missing CRS and zero rows", {
    conn <- ddbs_temp_conn()
    int_sf <- sf::st_sf(id = 1:2, geometry = sf::st_sfc(sf::st_point(1:2), sf::st_point(3:4), crs = 4326))
    ddbs_write_table(conn, int_sf, "int_t", quiet = TRUE)
    expect_equal(DBI::dbGetQuery(conn, "SELECT ST_AsText(geometry) t FROM int_t ORDER BY id")$t,
                 c("POINT (1 2)", "POINT (3 4)"))

    no_crs <- sf::st_set_crs(points_sf[1:5, ], NA)
    expect_message(ddbs_write_table(conn, no_crs, "no_crs_t"), "No CRS")
    expect_true(is.na(sf::st_crs(ddbs_read_table(conn, "no_crs_t", quiet = TRUE))))

    ddbs_write_table(conn, points_sf[0, ], "zero_t", quiet = TRUE)
    expect_equal(DBI::dbGetQuery(conn, "SELECT count(*) n FROM zero_t")$n, 0)
    cols <- DBI::dbGetQuery(conn, "DESCRIBE zero_t")
    expect_equal(cols$column_type[cols$column_name == "geometry"], "GEOMETRY('EPSG:4326')")
  })

  it("writes to a schema-qualified name given as 'schema.table'", {
    conn <- ddbs_temp_conn()
    DBI::dbExecute(conn, "CREATE SCHEMA s1")
    expect_true(ddbs_write_table(conn, nc_sf, "s1.nc", quiet = TRUE))
    expect_equal(DBI::dbGetQuery(conn, "SELECT count(*) n FROM s1.nc")$n, nrow(nc_sf))
    expect_equal(DBI::dbGetQuery(conn, "SELECT ST_CRS(geometry) c FROM s1.nc LIMIT 1")$c, "EPSG:4267")
  })

  it("does not leave a partial table behind when the geometry cannot be written", {
    conn <- ddbs_temp_conn()
    curve <- sf::st_sf(id = 1, geometry = sf::st_as_sfc("CIRCULARSTRING(0 0, 1 1, 2 0)", crs = 4326))
    expect_error(ddbs_write_table(conn, curve, "curve_t", quiet = TRUE))
    expect_false("curve_t" %in% DBI::dbListTables(conn))
  })
})

describe("ddbs_write_table() same-connection lazy input", {

  it("materializes a filtered/mutated pipeline in-database with types and CRS", {
    withr::local_options(duckspatial.verbosity = "debug")
    conn <- ddbs_temp_conn()
    ddbs_write_table(conn, nc_sf, "nc_src", quiet = TRUE)
    lazy <- as_duckspatial_df("nc_src", conn = conn) |>
      dplyr::filter(AREA > 0.1) |>
      dplyr::mutate(area2 = AREA * 2)

    expect_message(ddbs_write_table(conn, lazy, "nc_out"), "successfully imported")

    out <- ddbs_read_table(conn, "nc_out", quiet = TRUE)
    expect_equal(nrow(out), sum(nc_sf$AREA > 0.1))
    expect_equal(out$area2, out$AREA * 2)
    expect_equal(sf::st_crs(out)$epsg, 4267L)
    cols <- DBI::dbGetQuery(conn, "DESCRIBE nc_out")
    expect_equal(cols$column_type[cols$column_name == "CRESS_ID"], "INTEGER")

    expect_error(ddbs_write_table(conn, lazy, "nc_out", quiet = TRUE), "already present")
  })

  it("can overwrite the table it reads from", {
    withr::local_options(duckspatial.verbosity = "debug")
    conn <- ddbs_temp_conn()
    ddbs_write_table(conn, nc_sf, "nc_self", quiet = TRUE)
    lazy <- as_duckspatial_df("nc_self", conn = conn) |> dplyr::filter(AREA > 0.1)

    expect_message(
      ddbs_write_table(conn, lazy, "nc_self", overwrite = TRUE),
      "dropped"
    )
    expect_equal(DBI::dbGetQuery(conn, "SELECT count(*) n FROM nc_self")$n, sum(nc_sf$AREA > 0.1))
    expect_equal(DBI::dbGetQuery(conn, "SELECT ST_CRS(geometry) c FROM nc_self LIMIT 1")$c, "EPSG:4267")
  })

  it("keeps a CRS that is only known from the R metadata", {
    conn <- ddbs_temp_conn()
    ddbs_write_table(conn, sf::st_set_crs(nc_sf, NA), "nc_nocrs", quiet = TRUE)
    lazy <- as_duckspatial_df(dplyr::tbl(conn, "nc_nocrs"), crs = sf::st_crs(nc_sf))

    ddbs_write_table(conn, lazy, "nc_crs", quiet = TRUE)
    expect_equal(DBI::dbGetQuery(conn, "SELECT ST_CRS(geometry) c FROM nc_crs LIMIT 1")$c, "EPSG:4267")
  })

  it("writes the legacy CRS comment on legacy-storage connections", {
    path <- tempfile(fileext = ".duckdb")
    conn <- suppressWarnings(ddbs_create_conn(path, duckdb_storage_version = "v1.0.0"))
    on.exit({ ddbs_stop_conn(conn); unlink(path) }, add = TRUE)
    ddbs_write_table(conn, nc_sf, "nc_legacy", quiet = TRUE)
    lazy <- as_duckspatial_df("nc_legacy", conn = conn) |> dplyr::filter(AREA > 0.1)

    ddbs_write_table(conn, lazy, "nc_legacy_out", quiet = TRUE)
    cmt <- DBI::dbGetQuery(conn, "SELECT comment FROM duckdb_columns() WHERE table_name = 'nc_legacy_out' AND column_name = 'geometry'")$comment
    expect_match(cmt, "duckspatial")
    expect_equal(sf::st_crs(ddbs_read_table(conn, "nc_legacy_out", quiet = TRUE))$epsg, 4267L)
  })
})

test_that("ddbs_write_table handles quoted geometry names and views (audit A9, A18)", {
  conn <- ddbs_create_conn()
  on.exit(ddbs_stop_conn(conn), add = TRUE)

  ## geometry column name that needs quoting
  p <- nc_sf[1:3, "NAME"]
  names(p)[names(p) == "geometry"] <- "my geom"
  sf::st_geometry(p) <- "my geom"
  expect_true(ddbs_write_table(conn, p, "p_geom", quiet = TRUE))

  ## overwriting a view
  ddbs_register_table(conn, nc_sf, "nc_view", quiet = TRUE)
  expect_true(ddbs_write_table(conn, nc_sf, "nc_view", overwrite = TRUE, quiet = TRUE))
})

describe("ddbs_write_table()", {
  it("quotes the table name for same-connection lazy writes", {
    conn <- ddbs_create_conn()
    on.exit(ddbs_stop_conn(conn), add = TRUE)
    ddbs_write_table(conn, nc_sf, "nc", quiet = TRUE)
    lazy <- dplyr::filter(as_duckspatial_df("nc", conn), AREA > 0.1)
    expect_true(ddbs_write_table(conn, lazy, "my-table", quiet = TRUE))
    expect_true(DBI::dbExistsTable(conn, "my-table"))
  })
})


# Schema-qualified `name` (#196) ----
describe("schema-qualified `name`", {

  it(".ddbs_assert_name() accepts table, schema.table and c(schema, table)", {
    expect_no_error(.ddbs_assert_name(NULL))
    expect_no_error(.ddbs_assert_name("tbl"))
    expect_no_error(.ddbs_assert_name("main.tbl"))
    expect_no_error(.ddbs_assert_name(c("main", "tbl")))
  })

  it(".ddbs_assert_name() rejects invalid values", {
    expect_error(.ddbs_assert_name(c("a", "b", "c")), "length-two")
    expect_error(.ddbs_assert_name(1))
    expect_error(.ddbs_assert_name(NA_character_))
    expect_error(.ddbs_assert_name(c("main", NA)))
    expect_error(.ddbs_assert_name(character(0)))
  })

  it(".ddbs_assert_name() keeps other arguments scalar", {
    expect_error(.ddbs_assert_name(c("a", "b"), "mode"), "single character")
    expect_error(.ddbs_assert_name(c("a", "b"), allow_schema = FALSE))
  })

  it("ddbs_create_schema() rejects a length-two name", {
    conn <- ddbs_create_conn()
    on.exit(ddbs_stop_conn(conn), add = TRUE)
    expect_error(ddbs_create_schema(conn, c("a", "b")), "single character")
  })

  it("writes and reads tables with c(schema, table)", {
    withr::local_options(duckspatial.verbosity = "debug")
    conn <- ddbs_create_conn()
    on.exit(ddbs_stop_conn(conn), add = TRUE)
    ddbs_create_schema(conn, "s1", quiet = TRUE)

    expect_true(ddbs_write_table(conn, nc_sf, c("s1", "nc_w"), quiet = TRUE))
    expect_true(ddbs_buffer(nc_sf, 1, conn = conn, name = c("s1", "nc_buf"), quiet = TRUE))

    tbls <- DBI::dbGetQuery(
      conn,
      "SELECT table_name FROM information_schema.tables WHERE table_schema = 's1'"
    )$table_name
    expect_setequal(tbls, c("nc_w", "nc_buf"))

    res <- ddbs_read_table(conn, c("s1", "nc_w"), quiet = TRUE)
    expect_s3_class(res, "sf")
    expect_equal(nrow(res), nrow(nc_sf))
    expect_equal(sf::st_crs(res)$epsg, 4267L)

    expect_message(ddbs_read_table(conn, c("s1", "nc_buf")), "s1.nc_buf")
  })
})


# ddbs_write_table(sort = ) ----

# Hilbert keys of a table, in storage order (NULL for NULL/empty geometries)
table_hilbert_keys <- function(conn, name) {
  desc <- DBI::dbGetQuery(conn, paste0("DESCRIBE ", name))
  g <- as.character(DBI::dbQuoteIdentifier(conn, desc$column_name[grepl("^GEOMETRY", desc$column_type)][1]))
  DBI::dbGetQuery(conn, paste0(
    "SELECT CASE WHEN ST_IsEmpty(", g, ") THEN NULL ELSE ST_Hilbert(", g,
    ", (SELECT ST_Extent(ST_Extent_Agg(", g, ")) FROM ", name, ")) END AS h ",
    "FROM ", name, " ORDER BY rowid"
  ))$h
}

# non-decreasing keys, NULL keys last
is_hilbert_sorted_tbl <- function(h) {
  !is.unsorted(h[!is.na(h)]) && identical(is.na(h), sort(is.na(h)))
}

describe("ddbs_write_table() sort argument", {
  conn <- ddbs_temp_conn()
  ddbs_load(conn, quiet = TRUE)
  nc_path <- system.file("shape/nc.shp", package = "sf")

  ddbs_write_table(conn, nc_sf, "nc_unsorted", quiet = TRUE)

  it("keeps the input order by default (so the other tests are meaningful)", {
    expect_false(is_hilbert_sorted_tbl(table_hilbert_keys(conn, "nc_unsorted")))
  })

  it("sorts sf input and keeps CRS and rows", {
    expect_true(ddbs_write_table(conn, nc_sf, "nc_sf_sorted", sort = "Hilbert", quiet = TRUE))
    expect_true(is_hilbert_sorted_tbl(table_hilbert_keys(conn, "nc_sf_sorted")))
    res <- ddbs_read_table(conn, "nc_sf_sorted", quiet = TRUE)
    expect_setequal(res$FIPS, nc_sf$FIPS)
    expect_equal(sf::st_crs(res)$epsg, 4267L)
  })

  it("sorts a lazy table on the same connection", {
    x <- dplyr::tbl(conn, "nc_unsorted")
    ddbs_write_table(conn, x, "nc_same_sorted", sort = "hilbert", quiet = TRUE)
    expect_true(is_hilbert_sorted_tbl(table_hilbert_keys(conn, "nc_same_sorted")))
    expect_equal(DBI::dbGetQuery(conn, "SELECT COUNT(*) n FROM nc_same_sorted")$n, nrow(nc_sf))
  })

  it("sorts a duckspatial_df from another connection", {
    ddbs_write_table(conn, nc_ddbs, "nc_cross_sorted", sort = "hilbert", quiet = TRUE)
    expect_true(is_hilbert_sorted_tbl(table_hilbert_keys(conn, "nc_cross_sorted")))
    expect_equal(DBI::dbGetQuery(conn, "SELECT COUNT(*) n FROM nc_cross_sorted")$n, nrow(nc_sf))
  })

  it("keeps GEOMETRY and CRS of a plain tbl from another connection", {
    other <- ddbs_temp_conn()
    ddbs_load(other, quiet = TRUE)
    ddbs_write_table(other, nc_sf, "nc_other", quiet = TRUE)
    DBI::dbWriteTable(other, "plain_other", data.frame(id = 1:3))
    x <- dplyr::tbl(other, "nc_other")

    suppressWarnings({
      ddbs_write_table(conn, x, "nc_tbl_cross", quiet = TRUE)
      ddbs_write_table(conn, x, "nc_tbl_cross_sorted", sort = "hilbert", quiet = TRUE)
      ddbs_write_table(conn, dplyr::tbl(other, "plain_other"), "plain_cross", quiet = TRUE)
    })

    for (tbl_name in c("nc_tbl_cross", "nc_tbl_cross_sorted")) {
      desc <- DBI::dbGetQuery(conn, glue::glue("DESCRIBE {tbl_name}"))
      expect_match(desc$column_type[desc$column_name == "geometry"], "^GEOMETRY")
      expect_equal(ddbs_crs(conn, tbl_name)$epsg, 4267L)
    }
    expect_true(is_hilbert_sorted_tbl(table_hilbert_keys(conn, "nc_tbl_cross_sorted")))
    expect_equal(DBI::dbGetQuery(conn, "SELECT COUNT(*) n FROM nc_tbl_cross_sorted")$n, nrow(nc_sf))
    expect_equal(DBI::dbGetQuery(conn, "SELECT id FROM plain_cross ORDER BY id")$id, 1:3)
  })

  it("sorts a file input", {
    ddbs_write_table(conn, nc_path, "nc_file_sorted", sort = "hilbert", quiet = TRUE)
    expect_true(is_hilbert_sorted_tbl(table_hilbert_keys(conn, "nc_file_sorted")))
  })

  it("places NULL and empty geometries last", {
    DBI::dbExecute(conn, paste(
      "CREATE OR REPLACE TABLE wt_nulls AS SELECT * FROM (VALUES",
      "(1, ST_Point(10, 10)::GEOMETRY('EPSG:4326')), (2, NULL::GEOMETRY('EPSG:4326')),",
      "(3, 'POINT EMPTY'::GEOMETRY('EPSG:4326')), (4, ST_Point(0, 0)::GEOMETRY('EPSG:4326'))) v(id, geom)"
    ))
    ddbs_write_table(conn, dplyr::tbl(conn, "wt_nulls"), "wt_nulls_sorted", sort = "hilbert", quiet = TRUE)
    out <- DBI::dbGetQuery(conn, "SELECT id FROM wt_nulls_sorted ORDER BY rowid")
    expect_equal(out$id[1:2], c(4L, 1L))
    expect_setequal(out$id[3:4], c(2L, 3L))
  })

  it("warns that sort is ignored with temp_view = TRUE", {
    expect_warning(
      ddbs_write_table(conn, nc_sf, "nc_view", temp_view = TRUE, sort = "hilbert", quiet = TRUE),
      "ignored"
    )
  })

  it("errors with an invalid sort and writes nothing", {
    expect_error(ddbs_write_table(conn, nc_sf, "nc_bad", sort = "zorder", quiet = TRUE), "sort")
    expect_error(ddbs_write_table(conn, nc_sf, "nc_bad", sort = TRUE, quiet = TRUE), "sort")
    expect_false("nc_bad" %in% ddbs_list_tables(conn)$table_name)
  })
})


# ddbs_write_table(index = ) ----

describe("ddbs_write_table() index argument", {
  conn <- ddbs_temp_conn()
  ddbs_load(conn, quiet = TRUE)

  indexes <- function(table) {
    DBI::dbGetQuery(conn, glue::glue(
      "SELECT index_name FROM duckdb_indexes() WHERE table_name = '{table}'"
    ))$index_name
  }

  it("does not create an index by default", {
    ddbs_write_table(conn, nc_sf, "nc_noidx", quiet = TRUE)
    expect_length(indexes("nc_noidx"), 0)
  })

  it("creates an R-tree index for sf input, also when sorted", {
    ddbs_write_table(conn, nc_sf, "nc_idx", index = TRUE, quiet = TRUE)
    expect_equal(indexes("nc_idx"), "nc_idx_geometry_rtree")
    ddbs_write_table(conn, nc_sf, "nc_idx_sorted", sort = "hilbert", index = TRUE, quiet = TRUE)
    expect_equal(indexes("nc_idx_sorted"), "nc_idx_sorted_geometry_rtree")
  })

  it("creates the index for lazy input on the same and on another connection", {
    ddbs_write_table(conn, dplyr::tbl(conn, "nc_noidx"), "nc_same", index = TRUE, quiet = TRUE)
    expect_equal(indexes("nc_same"), "nc_same_geometry_rtree")
    ddbs_write_table(conn, nc_ddbs, "nc_cross", index = TRUE, quiet = TRUE)
    expect_equal(indexes("nc_cross"), "nc_cross_geom_rtree")
  })

  it("creates the index for file input", {
    nc_path <- system.file("shape/nc.shp", package = "sf")
    ddbs_write_table(conn, nc_path, "nc_file", index = TRUE, quiet = TRUE)
    expect_equal(indexes("nc_file"), "nc_file_geom_rtree")
  })

  it("re-creates the index with overwrite = TRUE", {
    ddbs_write_table(conn, nc_sf, "nc_idx", index = TRUE, overwrite = TRUE, quiet = TRUE)
    expect_equal(indexes("nc_idx"), "nc_idx_geometry_rtree")
  })

  it("indexes every geometry column", {
    DBI::dbExecute(conn, "
      CREATE TABLE two_geoms AS
      SELECT 1 AS id,
             ST_SetCRS(ST_Point(1, 2), 'EPSG:4326') AS geom_a,
             ST_SetCRS(ST_Point(3, 4), 'EPSG:4326') AS geom_b
    ")
    ## CRS auto-detection warns for a table with two geometry columns
    suppressWarnings(
      ddbs_write_table(conn, dplyr::tbl(conn, "two_geoms"), "two_geoms_idx", index = TRUE, quiet = TRUE)
    )
    expect_setequal(indexes("two_geoms_idx"), c("two_geoms_idx_geom_a_rtree", "two_geoms_idx_geom_b_rtree"))
  })

  it("warns that index is ignored with temp_view = TRUE", {
    expect_warning(
      ddbs_write_table(conn, nc_sf, "nc_view_idx", temp_view = TRUE, index = TRUE, quiet = TRUE),
      "ignored"
    )
  })

  it("errors with a non-logical index and writes nothing", {
    expect_error(ddbs_write_table(conn, nc_sf, "nc_bad", index = "yes", quiet = TRUE), "index")
    expect_false("nc_bad" %in% ddbs_list_tables(conn)$table_name)
  })
})
