# skip tests on CRAN because they take too much time
skip_if(Sys.getenv("TEST_ONE") != "")
testthat::skip_on_cran()
testthat::skip_if_not_installed("duckdb")


# helpers --------------------------------------------------------------

# create duckdb connection
conn_test <- duckspatial::ddbs_create_conn()

# helper function
tester <- function(x = points_sf,
                   y = argentina_sf,
                   predicate = "intersects",
                   conn = NULL,
                   name = NULL,
                   distance = NULL,
                   mode = "sf",
                   overwrite = FALSE,
                   quiet = FALSE) {
    ddbs_filter(
        x = x,
        y = y,
        predicate = predicate,
        conn = conn,
        name = name,
        distance = distance,
        mode = mode,
        overwrite = overwrite,
        quiet = quiet
    )
}


# expected behavior --------------------------------------------------------------


testthat::test_that("expected behavior", {

    # option 1: passing sf objects
    output1 <- tester(
        x = points_sf,
        y = argentina_sf,
        predicate = "intersects"
    )

    testthat::expect_true(is(output1 , 'sf'))

    # option 2: passing the names of tables in a duckdb db, returing sf
    # write sf to duckdb
    ddbs_write_table(conn_test, points_sf, "points", overwrite = TRUE)
    ddbs_write_table(conn_test, argentina_sf, "argentina", overwrite = TRUE)

    # spatial filter
    output2 <- tester(
        conn = conn_test,
        x = "points",
        y = "argentina",
        predicate = "intersects"
    )

    testthat::expect_true(is(output2 , 'sf'))

    # option 3: passing the names of tables in a duckdb db, creating new table in db
    output3 <- tester(
        conn = conn_test,
        x = "points",
        y = "argentina",
        predicate = "intersects",
        name = "filter_result",
        overwrite = TRUE
    )

    testthat::expect_true(output3)

    ddbs_read_table(conn = conn_test, name = "filter_result")


    # show and suppress messages
    testthat::expect_no_message( tester() )


})


testthat::test_that("error if table already exists", {

    # write table for the 1st time
    testthat::expect_true(tester(x = "points",
                                    y = "argentina",
                                    conn = conn_test,
                                    name = 'banana_filter',
                                    overwrite = FALSE)
                             )

    # expected error if overwrite = FALSE
    testthat::expect_error(tester(x = "points",
                                    y = "argentina",
                                    conn = conn_test,
                                    name = 'banana_filter',
                                    overwrite = FALSE))

    # overwrite table
    testthat::expect_true(tester(x = "points",
                                    y = "argentina",
                                    conn = conn_test,
                                    name = 'banana_filter',
                                    overwrite = TRUE))


})

# expected errors --------------------------------------------------------------

testthat::test_that("errors with incorrect input", {

    testthat::expect_error(tester(x = 999))
    testthat::expect_error(tester(y = 999))
    testthat::expect_error(tester(predicate = 999))
    testthat::expect_error(tester(conn = 999))
    testthat::expect_error(tester(overwrite = 999))
    testthat::expect_error(tester(quiet = 999))

    testthat::expect_error(tester(x = "999", conn = conn_test))
    testthat::expect_error(tester(y = "999", conn = conn_test))

    testthat::expect_error(tester(conn = conn_test, name = c('banana', 'banana', 'banana')))


    })



# duckspatial_df inputs --------------------------------------------------------

testthat::test_that("ddbs_filter works with duckspatial_df inputs", {
  argentina_path <- system.file("spatial/argentina.geojson", package = "duckspatial")
  
  # Create a distinct connection for this test to avoid interference
  conn <- ddbs_temp_conn()
  
  # Load as duckspatial_df
  argentina_ds <- ddbs_open_dataset(argentina_path, conn = conn)
  
  # Create points as sf
  points_small_sf <- sf::st_as_sf(
    data.frame(id = 1:5, x = c(-60, -60, 0, 0, 0), y = c(-34, -34, 0, 0, 0)), 
    coords = c("x", "y"), 
    crs = 4326
  )
  
  # Register points to the same connection as a duckspatial_df
  ddbs_write_table(conn, points_small_sf, "test_points_filter")
  points_ds <- ddbs_read_table(conn, "test_points_filter")
  
  # 1. duckspatial_df x duckspatial_df
  result1 <- ddbs_filter(points_ds, argentina_ds, predicate = "intersects")
  expect_s3_class(result1, "duckspatial_df")
  expect_true(nrow(dplyr::collect(result1)) >= 0)
  
  # 2. duckspatial_df x sf
  result2 <- ddbs_filter(points_ds, argentina_sf, predicate = "intersects")
  expect_s3_class(result2, "duckspatial_df")
  
  # 3. sf x duckspatial_df
  withr::with_options(list(duckspatial.mode = "sf"), {
      r_sf <- ddbs_filter(points_small_sf, argentina_ds, predicate = "intersects")
      expect_s3_class(r_sf, "sf")
  })
})

# predicates -------------------------------------------------------------------

testthat::test_that("ddbs_filter works with different predicates", {
  # Polygon: square (0,0) to (10,10)
  p1 <- sf::st_polygon(list(matrix(c(0,0, 10,0, 10,10, 0,10, 0,0), ncol=2, byrow=TRUE)))
  poly_sf <- sf::st_sf(id = 1, geometry = sf::st_sfc(p1), crs=4326)
  
  # Points: inside (5,5), edge (0,0), outside (20,20)
  pts <- matrix(c(5,5, 0,0, 20,20), ncol=2, byrow=TRUE)
  pts_sf <- sf::st_sf(id = 1:3, geometry = sf::st_sfc(lapply(1:3, function(i) sf::st_point(pts[i,]))), crs=4326)
  
  res_within <- ddbs_filter(pts_sf, poly_sf, predicate = "within") |> dplyr::collect()
  expect_true(1 %in% res_within$id)
  expect_false(3 %in% res_within$id)
  
  res_disjoint <- ddbs_filter(pts_sf, poly_sf, predicate = "disjoint") |> dplyr::collect()
  expect_true(3 %in% res_disjoint$id)
  expect_false(1 %in% res_disjoint$id)
  
  # ST_DWithin
  res_dwithin <- ddbs_filter(pts_sf, pts_sf[1, ], predicate = "dwithin", distance = 15000000) |> dplyr::collect()
  expect_true(3 %in% res_dwithin$id)

})

# output parameters ------------------------------------------------------------

testthat::test_that("ddbs_filter respects mode parameter", {
  result_sf <- ddbs_filter(points_sf, argentina_sf, mode = "sf")
  expect_s3_class(result_sf, "sf")
  
  result_ds <- ddbs_filter(points_sf, argentina_sf, mode = "duckspatial")
  expect_s3_class(result_ds, "duckspatial_df")
})

# error handling ---------------------------------------------------------------

testthat::test_that("ddbs_filter throws error on CRS mismatch", {
  points_3857 <- sf::st_transform(points_sf[1:10,], 3857)
  
  expect_error(
    ddbs_filter(points_3857, argentina_sf),
    "Coordinates Reference System"
  )
})

testthat::test_that("dwithin fails in non-point geometries", {
  expect_error(ddbs_filter(pts_sf, poly_sf, predicate = "dwithin", distance = 100))
})

# row preservation (#156) ------------------------------------------------------

testthat::test_that("ddbs_filter keeps genuine duplicate rows of x (#156)", {
  pts <- sf::st_as_sf(
    data.frame(id = c(1, 1, 3, 4), X = c(-79, -79, -80, -78), Y = c(35.5, 35.5, 36, 35)),
    coords = c("X", "Y"), crs = sf::st_crs(nc_sf)
  )
  expected <- sf::st_filter(pts, nc_sf)$id

  expect_equal(ddbs_filter(pts, nc_sf, mode = "sf", quiet = TRUE)$id, expected)
  expect_equal(dplyr::collect(ddbs_filter(pts, nc_sf, quiet = TRUE))$id, expected)

  ddbs_filter(pts, nc_sf, conn = conn_test, name = "filter_dups", overwrite = TRUE, quiet = TRUE)
  expect_equal(ddbs_read_table(conn_test, "filter_dups", quiet = TRUE)$id, expected)
})

testthat::test_that("ddbs_filter preserves the row order of x (#156)", {
  nc_3857 <- sf::st_transform(nc_sf, 3857)
  bb <- sf::st_bbox(nc_3857)
  withr::with_seed(42, {
    pts <- sf::st_as_sf(
      data.frame(id = 1:500, X = runif(500, bb[1], bb[3]), Y = runif(500, bb[2], bb[4])),
      coords = c("X", "Y"), crs = 3857
    )
  })

  expect_equal(
    ddbs_filter(pts, nc_3857, mode = "sf", quiet = TRUE)$id,
    sf::st_filter(pts, nc_3857)$id
  )
})

testthat::test_that("ddbs_filter returns a row once when it matches several y features (#156)", {
  pt <- sf::st_as_sf(data.frame(id = 1, X = 0, Y = 0), coords = c("X", "Y"), crs = 3857)
  polys <- sf::st_as_sf(
    data.frame(pid = 1:2),
    geometry = sf::st_buffer(sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 0)), crs = 3857), 5)
  )

  expect_equal(nrow(ddbs_filter(pt, polys, mode = "sf", quiet = TRUE)), 1L)
})

testthat::test_that("ddbs_filter matches sf::st_filter for several predicates and input types (spatial join)", {
  nc_3857 <- sf::st_transform(nc_sf, 3857)
  bb <- sf::st_bbox(nc_3857)
  withr::with_seed(42, {
    pts <- sf::st_as_sf(
      data.frame(id = 1:500, X = runif(500, bb[1], bb[3]), Y = runif(500, bb[2], bb[4])),
      coords = c("X", "Y"), crs = 3857
    )
  })
  bufs <- sf::st_buffer(pts[1:50, ], 20000)
  pts_d <- as_duckspatial_df(pts)
  bufs_d <- as_duckspatial_df(bufs)

  ## intersects and within, sf and duckspatial_df inputs
  expected <- sf::st_filter(pts, bufs)$id
  expect_equal(ddbs_filter(pts, bufs, mode = "sf", quiet = TRUE)$id, expected)
  expect_equal(ddbs_filter(pts_d, bufs_d, mode = "sf", quiet = TRUE)$id, expected)
  expect_equal(dplyr::collect(ddbs_filter(pts_d, bufs_d, quiet = TRUE))$id, expected)
  expect_equal(
    ddbs_filter(pts, bufs, predicate = "within", mode = "sf", quiet = TRUE)$id,
    sf::st_filter(pts, bufs, .predicate = sf::st_within)$id
  )

  ## polygons filtered by polygons (touches), and lazy dplyr input
  expect_equal(
    ddbs_filter(nc_3857[1:60, ], nc_3857[30:100, ], predicate = "touches", mode = "sf", quiet = TRUE)$NAME,
    sf::st_filter(nc_3857[1:60, ], nc_3857[30:100, ], .predicate = sf::st_touches)$NAME
  )
  lazy_pts <- dplyr::filter(pts_d, id > 250)
  expect_equal(
    dplyr::collect(ddbs_filter(lazy_pts, bufs_d, quiet = TRUE))$id,
    sf::st_filter(pts[pts$id > 250, ], bufs)$id
  )

  ## dwithin in a projected CRS
  expect_equal(
    ddbs_filter(pts, bufs, predicate = "dwithin", distance = 5000, mode = "sf", quiet = TRUE)$id,
    sf::st_filter(pts, bufs, .predicate = sf::st_is_within_distance, dist = 5000)$id
  )

  ## no matches
  far <- sf::st_as_sf(data.frame(id = 1:3, X = 0, Y = 0), coords = c("X", "Y"), crs = 3857)
  expect_equal(nrow(ddbs_filter(far, bufs, mode = "sf", quiet = TRUE)), 0L)
  expect_equal(nrow(dplyr::collect(ddbs_filter(far, bufs, quiet = TRUE))), 0L)
})


describe("ddbs_filter() bounding-box pre-filter", {
  conn <- ddbs_temp_conn()
  ddbs_load(conn, quiet = TRUE)

  ## a 3x3 grid of points; y is the square [1, 2] x [1, 2]
  grid <- sf::st_as_sf(
    expand.grid(X = 0:2, Y = 0:2) |> transform(id = seq_len(9)),
    coords = c("X", "Y"), crs = 3857
  )
  square <- sf::st_as_sf(
    data.frame(id = 1),
    geometry = sf::st_as_sfc("POLYGON ((1 1, 2 1, 2 2, 1 2, 1 1))", crs = 3857)
  )

  it("keeps features on the edge of y's bounding box", {
    expect_equal(
      ddbs_filter(grid, square, mode = "sf", quiet = TRUE)$id,
      sf::st_filter(grid, square)$id
    )
    expect_equal(
      ddbs_filter(grid, square, predicate = "touches", mode = "sf", quiet = TRUE)$id,
      sf::st_filter(grid, square, .predicate = sf::st_touches)$id
    )
  })

  it("is not applied to disjoint and dwithin, which match outside y's extent", {
    expect_equal(
      ddbs_filter(grid, square, predicate = "disjoint", mode = "sf", quiet = TRUE)$id,
      sf::st_filter(grid, square, .predicate = sf::st_disjoint)$id
    )
    expect_equal(
      ddbs_filter(grid, square, predicate = "dwithin", distance = 1, mode = "sf", quiet = TRUE)$id,
      sf::st_filter(grid, square, .predicate = sf::st_is_within_distance, dist = 1)$id
    )
    expect_identical(bbox_prefilter_sql(conn, "ST_Disjoint", "geom", list(query_name = "t"), "geom"), "")
    expect_identical(bbox_prefilter_sql(conn, "ST_DWithin", "geom", list(query_name = "t"), "geom"), "")
  })

  it("is skipped when y has no geometry", {
    DBI::dbExecute(conn, "CREATE TABLE y_null AS SELECT NULL::GEOMETRY AS geom")
    expect_identical(
      bbox_prefilter_sql(conn, "ST_Intersects", "geom", list(query_name = "y_null"), "geom"),
      ""
    )
    empty_y <- square[0, ]
    expect_equal(nrow(ddbs_filter(grid, empty_y, mode = "sf", quiet = TRUE)), 0L)
  })

  it("lets DuckDB skip row groups of a Hilbert-sorted table through a view", {
    DBI::dbExecute(conn, "
      CREATE TABLE pts_raw AS
      SELECT range AS id, ST_Point(random() * 360 - 180, random() * 180 - 90)::GEOMETRY('EPSG:4326') AS geom
      FROM range(500000)
    ")
    ddbs_write_table(conn, dplyr::tbl(conn, "pts_raw"), "pts_sorted", sort = "hilbert", quiet = TRUE)
    DBI::dbExecute(conn, "CREATE TEMP VIEW pts_view AS SELECT * FROM pts_sorted")
    DBI::dbExecute(conn, "CREATE TABLE box AS SELECT ST_MakeEnvelope(10, 10, 15, 15)::GEOMETRY('EPSG:4326') AS geom")

    prefilter <- bbox_prefilter_sql(conn, "ST_Intersects", "geom", list(query_name = "box"), "geom")
    expect_match(prefilter, "ST_Intersects_Extent")
    plan <- paste(DBI::dbGetQuery(conn, paste0(
      "EXPLAIN ANALYZE SELECT COUNT(*) FROM pts_view", prefilter
    ))[[2]], collapse = "\n")
    scanned <- as.integer(regmatches(plan, regexec("Row Groups Scanned: ([0-9]+) / ([0-9]+)", plan))[[1]][2:3])
    expect_lt(scanned[1], scanned[2])

    ## and the result is the same as the plain spatial filter
    x <- as_duckspatial_df(dplyr::tbl(conn, "pts_view"))
    y <- as_duckspatial_df(dplyr::tbl(conn, "box"))
    expect_equal(
      nrow(ddbs_filter(x, y, mode = "sf", quiet = TRUE)),
      DBI::dbGetQuery(conn, "SELECT COUNT(*)::INT n FROM pts_raw WHERE ST_Intersects(geom, ST_MakeEnvelope(10, 10, 15, 15))")$n
    )
  })

  ddbs_stop_conn(conn)
})


describe("ddbs_filter() on a Parquet scan (#234)", {
  conn <- ddbs_temp_conn()
  ddbs_load(conn, quiet = TRUE)

  ## Hilbert-sorted points in small row groups, as native GeoParquet v2
  DBI::dbExecute(conn, "
    CREATE TABLE pq_raw AS
    SELECT range::INT AS id, ST_Point(random() * 360 - 180, random() * 180 - 90)::GEOMETRY('EPSG:4326') AS geom
    FROM range(20000)
  ")
  path <- tempfile(fileext = ".parquet")
  DBI::dbExecute(conn, glue::glue("
    COPY (SELECT * FROM pq_raw ORDER BY ST_Hilbert(geom, ST_Extent(ST_MakeEnvelope(-180, -90, 180, 90))))
    TO '{path}' (FORMAT parquet, ROW_GROUP_SIZE 2048, GEOPARQUET_VERSION 'V2')
  "))
  pts <- ddbs_open_dataset(path, conn = conn)
  pts_sf <- ddbs_collect(pts)

  ## a single, non-rectangular polygon (Argentina) and several features
  arg <- argentina_sf[, 0]
  several <- countries_sf[, 0]

  expected <- function(y, pred) {
    sf_pred <- get(paste0("st_", pred), asNamespace("sf"))
    sort(sf::st_filter(pts_sf, y, .predicate = sf_pred)$id)
  }

  it("is only recorded for a plain Parquet scan", {
    expect_type(attr(pts, "parquet_scan"), "list")
    expect_match(attr(pts, "parquet_scan")$scan, "^read_parquet\\(")
    boxed <- ddbs_open_dataset(path, conn = conn, spatial_filter_box = c(0, 0, 10, 10))
    expect_null(attr(boxed, "parquet_scan"))
    expect_null(attr(nc_ddbs, "parquet_scan"))
  })

  it("gives the same rows as the JOIN path for intersects-family predicates", {
    for (pred in c("intersects", "within", "covered_by")) {
      res <- ddbs_filter(pts, arg, predicate = pred, mode = "sf", quiet = TRUE)
      expect_equal(sort(res$id), expected(arg, pred), info = pred)
    }
    ## duckspatial_df and name outputs
    expect_equal(sort(dplyr::pull(ddbs_filter(pts, arg, quiet = TRUE), id)), expected(arg, "intersects"))
    ddbs_filter(pts, arg, conn = conn, name = "pq_out", quiet = TRUE)
    expect_equal(sort(DBI::dbGetQuery(conn, "SELECT id FROM pq_out")$id), expected(arg, "intersects"))
  })

  it("keeps the order of the Parquet rows", {
    res <- ddbs_filter(pts, arg, mode = "sf", quiet = TRUE)
    expect_equal(res$id, pts_sf$id[pts_sf$id %in% res$id])
  })

  it("puts the filter on the scan, so DuckDB skips row groups", {
    src <- parquet_scan_filter_sql(conn, pts, .ddbs_get_query_list(pts, conn), "geom", ddbs_crs(pts), "ST_Intersects",
                                   .ddbs_get_query_list(arg, conn), "geometry")
    expect_match(src, "read_parquet\\(.*WHERE ST_Intersects")
    plan <- paste(DBI::dbGetQuery(conn, paste("EXPLAIN ANALYZE SELECT COUNT(*) FROM", src))[[2]], collapse = "\n")
    scanned <- as.integer(regmatches(plan, regexec("Row Groups Scanned: ([0-9]+) / ([0-9]+)", plan))[[1]][2:3])
    expect_lt(scanned[1], scanned[2])
  })

  it("falls back to the JOIN path when it does not apply", {
    y_list <- .ddbs_get_query_list(arg, conn)
    ## several features in y
    expect_null(parquet_scan_filter_sql(conn, pts, .ddbs_get_query_list(pts, conn), "geom", ddbs_crs(pts), "ST_Intersects",
                                        .ddbs_get_query_list(several, conn), "geometry"))
    ## predicates that match outside y
    for (pred in c("ST_Disjoint", "ST_DWithin", "ST_Intersects_Extent")) {
      expect_null(parquet_scan_filter_sql(conn, pts, .ddbs_get_query_list(pts, conn), "geom", ddbs_crs(pts), pred, y_list, "geometry"))
    }
    ## x transformed with dplyr
    pts_f <- dplyr::filter(pts, id > 100)
    expect_null(parquet_scan_filter_sql(conn, pts_f, .ddbs_get_query_list(pts_f, conn), "geom", ddbs_crs(pts), "ST_Intersects", y_list, "geometry"))

    ## results are still right on these paths
    expect_equal(
      sort(ddbs_filter(pts, several, mode = "sf", quiet = TRUE)$id),
      expected(several, "intersects")
    )
    expect_equal(
      sort(ddbs_filter(pts_f, arg, mode = "sf", quiet = TRUE)$id),
      setdiff(expected(arg, "intersects"), 0:100)
    )
    expect_equal(
      sort(ddbs_filter(pts, arg, predicate = "disjoint", mode = "sf", quiet = TRUE)$id),
      expected(arg, "disjoint")
    )
  })

  it("keeps a CRS given when opening", {
    pts_crs <- ddbs_open_dataset(path, conn = conn, crs = "EPSG:4258")
    expect_true(attr(pts_crs, "parquet_scan")$crs_wrapped)
    arg_4258 <- sf::st_set_crs(sf::st_set_crs(arg, NA), 4258)
    res <- ddbs_filter(pts_crs, arg_4258, quiet = TRUE)
    expect_equal(ddbs_crs(res), sf::st_crs("EPSG:4258"))
    expect_equal(sort(dplyr::pull(res, id)), expected(arg, "intersects"))
  })

  ddbs_stop_conn(conn)
})
