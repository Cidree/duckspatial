
# 0. Set up --------------------------------------------------------------

## skip tests on CRAN because they take too much time
skip_if(Sys.getenv("TEST_ONE") != "")
testthat::skip_on_cran()
testthat::skip_if_not_installed("duckdb")

## create duckdb connection
conn_test <- duckspatial::ddbs_create_conn()
conn_test_2 <- duckspatial::ddbs_create_conn()

## write data in the database
ddbs_write_table(conn_test, points_sf, "points")
ddbs_write_table(conn_test, argentina_ddbs, "argentina")
ddbs_write_table(conn_test_2, argentina_ddbs, "argentina")


# 1. ddbs_predicate ------------------------------------------------------

## 1.1. Expected behaviour ----------

## expected behaviour
## - CHECK 1.1: combination of sf/ddbs/duckdb table work
## - CHECK 1.2: all predicates work
## - CHECK 1.3: conn_x and conn_y work
## - CHECK 1.4: sparse returns a matrix
## - CHECK 1.5: returns same as SF
## - CHECK 1.6: id_x and id_y work
## - CHECK 2.1: Combination of inputs / missing arguments
## - CHECK 2.2: other errors
describe("ddbs_predicate()", {
  
  ### EXPECTED BEHAVIOUR
  
  describe("expected behavior", {
    
    it("works on all format combinations (sf, duckspatial_df, DuckDB table)", {
      output_sf_sf       <- ddbs_predicate(points_sf, argentina_sf)
      output_ddbs_sf     <- ddbs_predicate(points_ddbs, argentina_sf) |> collect()
      output_sf_ddbs     <- ddbs_predicate(points_sf, argentina_ddbs) |> collect()
      output_ddbs_ddbs   <- ddbs_predicate(points_ddbs, argentina_ddbs) |> collect()
      output_conn_sf     <- ddbs_predicate("points", argentina_sf, conn = conn_test) |> collect()
      output_sf_conn     <- ddbs_predicate(points_sf, "argentina", conn = conn_test) |> collect()
      output_conn_conn   <- ddbs_predicate("points", "argentina", conn = conn_test) |> collect()
      
      expect_s3_class(output_sf_sf, "tbl_duckdb_connection")
      expect_equal(collect(output_sf_sf), output_ddbs_sf)
      expect_equal(output_ddbs_sf, output_sf_ddbs)
      expect_equal(output_ddbs_sf, output_ddbs_ddbs)
      expect_equal(output_ddbs_sf, output_conn_sf)
      expect_equal(output_ddbs_sf, output_sf_conn)
      expect_equal(output_ddbs_sf, output_conn_conn)
    })
    
    it("warns when mixing DuckDB table with duckspatial_df from different connections", {
      expect_warning(ddbs_predicate("points", argentina_ddbs, conn = conn_test))
      expect_warning(ddbs_predicate(points_ddbs, "argentina", conn = conn_test))
    })
    
    it("returns cells in x-by-y order with mode sf for asymmetric inputs (#155)", {
      x <- sf::st_as_sf(data.frame(X = c(0, 10, 20), Y = 0), coords = c("X", "Y"), crs = 3857)
      b <- sf::st_buffer(x[2:3, ], 1)

      expect_equal(
        ddbs_intersects(x, b, mode = "sf", sparse = FALSE),
        sf::st_intersects(x, b, sparse = FALSE),
        ignore_attr = TRUE
      )

      ## larger input, so DuckDB processes the cross join in parallel
      withr::with_seed(42, {
        x_big <- sf::st_as_sf(data.frame(X = runif(500, 0, 1e5), Y = runif(500, 0, 1e5)), coords = c("X", "Y"), crs = 3857)
        y_big <- sf::st_buffer(sf::st_as_sf(data.frame(X = runif(50, 0, 1e5), Y = runif(50, 0, 1e5)), coords = c("X", "Y"), crs = 3857), 5000)
      })
      expect_equal(
        lapply(ddbs_intersects(x_big, y_big, mode = "sf"), as.integer),
        lapply(sf::st_intersects(x_big, y_big), as.integer)
      )
      expect_equal(
        lapply(ddbs_within(x_big, y_big, mode = "sf"), as.integer),
        lapply(sf::st_within(x_big, y_big), as.integer)
      )
    })

    it("works with intersects predicate", {
      output_predicate <- ddbs_predicate(countries_sf, argentina_sf, predicate = "intersects") |> collect()
      output_function  <- ddbs_intersects(countries_sf, argentina_sf) |> collect()
      
      expect_equal(output_predicate, output_function)
    })
    
    it("works with covers predicate", {
      output_predicate <- ddbs_predicate(countries_sf, argentina_sf, predicate = "covers") |> collect()
      output_function  <- ddbs_covers(countries_sf, argentina_sf) |> collect()
      
      expect_equal(output_predicate, output_function)
    })
    
    it("works with touches predicate", {
      output_predicate <- ddbs_predicate(countries_sf, argentina_sf, predicate = "touches") |> collect()
      output_function  <- ddbs_touches(countries_sf, argentina_sf) |> collect()
      
      expect_equal(output_predicate, output_function)
    })
    
    it("works with disjoint predicate", {
      output_predicate <- ddbs_predicate(countries_sf, argentina_sf, predicate = "disjoint") |> collect()
      output_function  <- ddbs_disjoint(countries_sf, argentina_sf) |> collect()
      
      expect_equal(output_predicate, output_function)
    })
    
    it("works with within predicate", {
      output_predicate <- ddbs_predicate(countries_sf, argentina_sf, predicate = "within") |> collect()
      output_function  <- ddbs_within(countries_sf, argentina_sf) |> collect()
      
      expect_equal(output_predicate, output_function)
    })
    
    it("works with contains predicate", {
      output_predicate <- ddbs_predicate(countries_sf, argentina_sf, predicate = "contains") |> collect()
      output_function  <- ddbs_contains(countries_sf, argentina_sf) |> collect()
      
      expect_equal(output_predicate, output_function)
    })
    
    it("works with overlaps predicate", {
      output_predicate <- ddbs_predicate(countries_sf, argentina_sf, predicate = "overlaps") |> collect()
      output_function  <- ddbs_overlaps(countries_sf, argentina_sf) |> collect()
      
      expect_equal(output_predicate, output_function)
    })
    
    it("works with covered_by predicate", {
      output_predicate <- ddbs_predicate(countries_sf, argentina_sf, predicate = "covered_by") |> collect()
      output_function  <- ddbs_covered_by(countries_sf, argentina_sf) |> collect()
      
      expect_equal(output_predicate, output_function)
    })
    
    it("works with intersects_extent predicate", {
      output_predicate <- ddbs_predicate(countries_sf, argentina_sf, predicate = "intersects_extent") |> collect()
      output_function  <- ddbs_intersects_extent(countries_sf, argentina_sf) |> collect()
      
      expect_equal(output_predicate, output_function)
    })
    
    it("works with contains_properly predicate", {
      output_predicate <- ddbs_predicate(countries_sf, argentina_sf, predicate = "contains_properly") |> collect()
      output_function  <- ddbs_contains_properly(countries_sf, argentina_sf) |> collect()
      
      expect_equal(output_predicate, output_function)
    })
    
    it("works with within_properly predicate", {
      output_predicate <- ddbs_predicate(countries_sf, argentina_sf, predicate = "within_properly") |> collect()
      output_function  <- ddbs_within_properly(countries_sf, argentina_sf) |> collect()
      
      expect_equal(output_predicate, output_function)
    })
    
    it("works with dwithin predicate", {
      point_sf <- ddbs_collect(points_ddbs)[1, ]
      output_predicate <- ddbs_predicate(point_sf, points_ddbs, predicate = "dwithin", distance = 100) |> collect()
      output_function  <- ddbs_is_within_distance(point_sf, points_ddbs, distance = 100) |> collect()
      
      expect_equal(output_predicate, output_function)
    })
    
    it("supports conn_x and conn_y for different connections", {
      expect_warning(ddbs_predicate("points", "argentina", conn_x = conn_test, conn_y = conn_test_2))
      
      output_different_conn <- suppressWarnings(ddbs_predicate("points", "argentina", conn_x = conn_test, conn_y = conn_test_2)) |> collect()
      output_same_result    <- ddbs_predicate(points_sf, argentina_sf) |> collect()
      
      expect_equal(output_different_conn, output_same_result)
    })

    it("returns a wide table when sparse = FALSE and mode = 'duckspatial'", {
      output_sparse <- ddbs_predicate(points_ddbs, argentina_ddbs, sparse = FALSE)

      expect_equal(
        nrow(collect(output_sparse)),
        nrow(ddbs_collect(points_ddbs))
      )

      expect_equal(
        ncol(collect(output_sparse)) - 1, #remove x_id
        nrow(ddbs_collect(argentina_ddbs))
      )

      expect_equal(
        names(collect(output_sparse)),
        c("id_x", "1")
      )
      
    })

    it("returns a long table when sparse = FALSE and mode = 'duckspatial'", {
      output_sparse <- ddbs_predicate(points_ddbs, argentina_ddbs)

      expect_equal(ncol(collect(output_sparse)), 2)

      expect_equal(
        names(collect(output_sparse)),
        c("id_x", "id_y")
      )
      
    })
    
    it("returns matrix when sparse = FALSE and mode = 'sf'", {
      output_sparse <- ddbs_predicate(points_ddbs, argentina_ddbs, sparse = FALSE, mode = "sf")
      expect_true(inherits(output_sparse, "matrix"))
    })
    
    it("returns same results as sf when sparse = FALSE for covers", {
      output_ddbs <- ddbs_covers(countries_sf, argentina_sf, sparse = FALSE, mode = "sf")
      output_sf   <- sf::st_covers(countries_sf, argentina_sf, sparse = FALSE)
      
      expect_equal(output_ddbs, output_sf)
    })
    
    it("returns same results as sf when sparse = FALSE for touches", {
      output_ddbs <- ddbs_touches(countries_sf, argentina_sf, sparse = FALSE, mode = "sf")
      output_sf   <- sf::st_touches(countries_sf, argentina_sf, sparse = FALSE)
      
      expect_equal(output_ddbs, output_sf)
    })
    
    it("returns same results as sf when sparse = FALSE for disjoint", {
      output_ddbs <- ddbs_disjoint(countries_sf, argentina_sf, sparse = FALSE, mode = "sf")
      output_sf   <- sf::st_disjoint(countries_sf, argentina_sf, sparse = FALSE)
      
      expect_equal(output_ddbs, output_sf)
    })
    
    it("returns same results as sf when sparse = FALSE for within", {
      output_ddbs <- ddbs_within(countries_sf, argentina_sf, sparse = FALSE, mode = "sf")
      output_sf   <- sf::st_within(countries_sf, argentina_sf, sparse = FALSE)
      
      expect_equal(output_ddbs, output_sf)
    })
    
    it("returns same results as sf when sparse = FALSE for contains", {
      output_ddbs <- ddbs_contains(countries_sf, argentina_sf, sparse = FALSE, mode = "sf")
      output_sf   <- sf::st_contains(countries_sf, argentina_sf, sparse = FALSE)
      
      expect_equal(output_ddbs, output_sf)
    })
    
    it("returns same results as sf when sparse = FALSE for overlaps", {
      output_ddbs <- ddbs_overlaps(countries_sf, argentina_sf, sparse = FALSE, mode = "sf")
      output_sf   <- sf::st_overlaps(countries_sf, argentina_sf, sparse = FALSE)
      
      expect_equal(output_ddbs, output_sf)
    })
    
    it("returns same results as sf when sparse = FALSE for covered_by", {
      output_ddbs <- ddbs_covered_by(countries_sf, argentina_sf, sparse = FALSE, mode = "sf")
      output_sf   <- sf::st_covered_by(countries_sf, argentina_sf, sparse = FALSE)
      
      expect_equal(output_ddbs, output_sf)
    })
    
    it("returns same results as sf when sparse = FALSE for intersects_extent", {
      output_ddbs <- ddbs_intersects_extent(countries_sf, argentina_sf, sparse = FALSE, mode = "sf")
      output_sf   <- sf::st_intersects(countries_sf, argentina_sf, sparse = FALSE)
      
      expect_equal(output_ddbs, output_sf)
    })
    
    it("returns same results as sf when sparse = FALSE for contains_properly", {
      output_ddbs <- ddbs_contains_properly(countries_sf, argentina_sf, sparse = FALSE, mode = "sf")
      output_sf   <- sf::st_contains_properly(countries_sf, argentina_sf, sparse = FALSE)
      
      expect_equal(output_ddbs, output_sf)
    })
    
    it("supports id_x parameter to name output list elements", {
      output <- ddbs_predicate(countries_sf, argentina_sf, "touches", id_x = "CNTR_ID", mode = "sf")
      
      expect_equal(names(output), countries_sf$CNTR_ID)
      expect_equal(output[[2]], 1)
    })
    
    it("supports id_y parameter to use custom IDs in results", {
      output <- ddbs_predicate(countries_sf, argentina_sf, "touches", id_y = "CNTR_ID", mode = "sf")
      
      expect_null(names(output))
      expect_equal(output[[2]], "AR")
    })
    
    it("supports both id_x and id_y parameters together", {
      output <- ddbs_predicate(countries_sf, argentina_sf, "touches", id_x = "CNTR_ID", id_y = "CNTR_ID", mode = "sf")

      expect_equal(names(output), countries_sf$CNTR_ID)
      expect_equal(output[[2]], "AR")
    })

    it("works with equals predicate", {
      output_predicate <- ddbs_predicate(countries_sf, argentina_sf, predicate = "equals") |> collect()
      output_function  <- ddbs_equals(countries_sf, argentina_sf) |> collect()

      expect_equal(output_predicate, output_function)
    })

    it("returns same results as sf when sparse = FALSE for equals", {
      output_ddbs <- ddbs_equals(countries_sf, argentina_sf, sparse = FALSE, mode = "sf")
      output_sf   <- sf::st_equals(countries_sf, argentina_sf, sparse = FALSE)

      expect_equal(output_ddbs, output_sf)
    })

    it("correctly identifies identical geometries", {
      result_ddbs <- ddbs_equals(argentina_sf, argentina_sf, sparse = FALSE, mode = "sf")
      result_sf   <- sf::st_equals(argentina_sf, argentina_sf, sparse = FALSE)

      expect_equal(result_ddbs, result_sf)
    })

    it("writes the result to `name` and returns TRUE invisibly (#202)", {
      conn <- ddbs_create_conn()
      on.exit(ddbs_stop_conn(conn), add = TRUE)

      ref <- collect(ddbs_predicate(points_ddbs, argentina_ddbs))

      expect_invisible(
        res <- ddbs_predicate(points_sf, argentina_sf, conn = conn, name = "pred_long")
      )
      expect_true(res)
      expect_true("pred_long" %in% DBI::dbListTables(conn))
      expect_equal(
        DBI::dbGetQuery(conn, "SELECT * FROM pred_long ORDER BY id_x, id_y"),
        as.data.frame(dplyr::arrange(ref, id_x, id_y)),
        ignore_attr = TRUE
      )

      ## dense output
      ddbs_predicate(points_sf, argentina_sf, conn = conn, name = "pred_wide", sparse = FALSE)
      wide <- DBI::dbGetQuery(conn, "SELECT * FROM pred_wide")
      expect_equal(names(wide), c("id_x", "1"))
      expect_equal(nrow(wide), nrow(points_sf))
    })

    it("honours `overwrite`, `quiet` and schema-qualified `name` (#202)", {
      withr::local_options(duckspatial.verbosity = "debug")
      conn <- ddbs_create_conn()
      on.exit(ddbs_stop_conn(conn), add = TRUE)
      ddbs_create_schema(conn, "s1", quiet = TRUE)

      ddbs_predicate(points_sf, argentina_sf, conn = conn, name = "pred")
      expect_error(ddbs_predicate(points_sf, argentina_sf, conn = conn, name = "pred"))
      expect_message(
        ddbs_predicate(points_sf, argentina_sf, conn = conn, name = "pred",
                       overwrite = TRUE, quiet = FALSE)
      )
      expect_no_message(
        ddbs_predicate(points_sf, argentina_sf, conn = conn, name = "pred",
                       overwrite = TRUE, quiet = TRUE)
      )

      expect_true(ddbs_predicate(points_sf, argentina_sf, conn = conn, name = c("s1", "pred")))
      n <- DBI::dbGetQuery(conn, "SELECT count(*) AS n FROM s1.pred")$n
      expect_equal(n, DBI::dbGetQuery(conn, "SELECT count(*) AS n FROM main.pred")$n)
    })
  })

  ### EXPECTED ERRORS
  
  describe("errors", {

    it("requires x and y to be points", {
      expect_error(
        ddbs_predicate(points_sf, argentina_ddbs, predicate = "dwithin", distance = 100)
      )
      expect_error(
        ddbs_predicate(points_sf, ddbs_transform(rivers_ddbs, 4326), predicate = "dwithin", distance = 100)
      )
    })
    
    it("requires both x and y arguments", {
      expect_error(ddbs_predicate(argentina_ddbs))
      expect_error(ddbs_predicate(y = argentina_ddbs))
    })
    
    it("requires connection when using table names", {
      expect_error(ddbs_predicate("argentina", conn = NULL))
    })
    
    it("validates predicate argument", {
      expect_error(ddbs_predicate(argentina_ddbs, points_sf, predicate = "intersect_this"))
    })
    
    it("validates sparse argument type", {
      expect_error(ddbs_predicate(argentina_ddbs, points_sf, sparse = "TRUE"))
    })
    
    it("validates distance argument type for dwithin", {
      expect_error(ddbs_is_within_distance(argentina_ddbs, distance = "many kilometers"))
      expect_error(ddbs_is_within_distance(points_sf, points_sf, distance = "1) OR (1=1"), "distance")
      expect_error(ddbs_is_within_distance(points_sf, points_sf, distance = c(1, 2)), "distance")
      expect_error(ddbs_is_within_distance(points_sf, points_sf, distance = -1), "distance")
    })
    
    it("validates x argument type", {
      expect_error(ddbs_predicate(x = 999))
      expect_error(ddbs_predicate(x = "999", points_sf, conn = conn_test))
    })
    
    it("validates conn argument type", {
      expect_error(ddbs_predicate(argentina_ddbs, points_sf, conn = 999))
    })

    it("validates conn_x argument type", {
      expect_error(ddbs_predicate(argentina_ddbs, "points", conn_y = 999))
    })

    it("validates conn_y argument type", {
      expect_error(ddbs_predicate("argentina", points_sf, conn_x = 999))
    })
    
    it("validates overwrite argument type", {
      expect_error(ddbs_predicate(argentina_ddbs, points_sf, overwrite = 999))
    })
    
    it("requires name to be single character string", {
      expect_error(ddbs_predicate(argentina_ddbs, points_sf, conn = conn_test, name = c('banana', 'banana', 'banana')))
    })
  })
})

## stop connection
ddbs_stop_conn(conn_test)


# CRS units handling (#161) ------------------------------------------------

describe("dwithin CRS units handling (#161)", {

  pts_ft <- suppressWarnings(sf::st_centroid(sf::st_transform(nc_sf[1:10, ], 2264)))

  it("uses CRS units for projected non-metre CRSs, as sf", {
    expect_no_warning(
      res <- ddbs_is_within_distance(pts_ft, pts_ft, distance = 100000, mode = "sf")
    )
    expect_equal(
      lapply(res, as.integer),
      lapply(sf::st_is_within_distance(pts_ft, pts_ft, dist = 100000), as.integer)
    )
  })

  it("aborts for dwithin without CRS, but other predicates still work", {
    no_crs <- sf::st_set_crs(pts_ft, NA)
    expect_error(ddbs_is_within_distance(no_crs, no_crs, distance = 1), "ddbs_set_crs")
    expect_no_error(ddbs_intersects(no_crs, no_crs, mode = "sf"))
  })
})


# Spatial join (performance audit #4, #5) -----------------------------------

describe("predicates use a spatial join and match sf", {

  ## asymmetric fixtures in a projected CRS: overlapping subsets of nc
  ## (touching neighbours, equal rows, covers/within), random points, and
  ## lines across the counties (crosses)
  nc_3857 <- sf::st_transform(nc_sf, 3857)
  polys_x <- nc_3857[1:60, ]
  polys_y <- nc_3857[30:100, ]
  bb <- sf::st_bbox(nc_3857)
  withr::with_seed(42, {
    pts <- sf::st_as_sf(
      data.frame(id = 1:500, X = runif(500, bb[1], bb[3]), Y = runif(500, bb[2], bb[4])),
      coords = c("X", "Y"), crs = 3857
    )
    lines <- sf::st_sf(
      lid = 1:20,
      geometry = sf::st_sfc(lapply(1:20, function(i) {
        sf::st_linestring(cbind(runif(2, bb[1], bb[3]), runif(2, bb[2], bb[4])))
      }), crs = 3857)
    )
  })
  bufs <- sf::st_buffer(pts[1:50, ], 20000)

  expect_same_as_sf <- function(ddbs_fun, sf_fun, x, y) {
    expect_equal(
      lapply(ddbs_fun(x, y, mode = "sf"), as.integer),
      lapply(sf_fun(x, y), as.integer)
    )
    expect_equal(
      ddbs_fun(x, y, mode = "sf", sparse = FALSE),
      sf_fun(x, y, sparse = FALSE),
      ignore_attr = TRUE
    )
  }

  it("matches sf for every predicate, sparse and dense", {
    expect_same_as_sf(ddbs_intersects, sf::st_intersects, pts, bufs)
    expect_same_as_sf(ddbs_within,     sf::st_within,     pts, bufs)
    expect_same_as_sf(ddbs_disjoint,   sf::st_disjoint,   pts, bufs)
    expect_same_as_sf(ddbs_contains,   sf::st_contains,   bufs, pts)
    expect_same_as_sf(ddbs_covers,     sf::st_covers,     polys_x, polys_y)
    expect_same_as_sf(ddbs_covered_by, sf::st_covered_by, polys_x, polys_y)
    expect_same_as_sf(ddbs_equals,     sf::st_equals,     polys_x, polys_y)
    expect_same_as_sf(ddbs_touches,    sf::st_touches,    polys_x, polys_y)
    expect_same_as_sf(ddbs_overlaps,   sf::st_overlaps,   polys_x, bufs)
    expect_same_as_sf(ddbs_crosses,    sf::st_crosses,    lines, polys_y)
  })

  it("matches sf for is_within_distance in a projected CRS", {
    expect_equal(
      lapply(ddbs_is_within_distance(pts, bufs, distance = 5000, mode = "sf"), as.integer),
      lapply(sf::st_is_within_distance(pts, bufs, dist = 5000), as.integer)
    )
    expect_equal(
      ddbs_is_within_distance(pts, bufs, distance = 5000, mode = "sf", sparse = FALSE),
      sf::st_is_within_distance(pts, bufs, dist = 5000, sparse = FALSE),
      ignore_attr = TRUE
    )
  })

  it("matches sf with duckspatial_df inputs", {
    expect_equal(
      lapply(ddbs_intersects(as_duckspatial_df(pts), as_duckspatial_df(bufs), mode = "sf"), as.integer),
      lapply(sf::st_intersects(pts, bufs), as.integer)
    )
  })

  it("returns empty vectors and an all-FALSE matrix when nothing matches", {
    far <- sf::st_as_sf(data.frame(id = 1:3, X = 0, Y = 0), coords = c("X", "Y"), crs = 3857)

    res_sparse <- ddbs_intersects(far, bufs, mode = "sf")
    expect_length(res_sparse, 3)
    expect_true(all(lengths(res_sparse) == 0))

    res_dense <- ddbs_intersects(far, bufs, mode = "sf", sparse = FALSE)
    expect_equal(dim(res_dense), c(3, 50))
    expect_false(any(res_dense))
  })

  it("keeps id_x and id_y aligned with the rows", {
    withr::with_seed(1, {
      pts$xid  <- sample(sprintf("x %03d", 1:500))
      bufs$yid <- sample(sprintf("y %03d", 1:50))
    })
    res <- ddbs_intersects(pts, bufs, mode = "sf", id_x = "xid", id_y = "yid")
    ref <- sf::st_intersects(pts, bufs)

    expect_equal(names(res), pts$xid)
    expect_equal(unname(lengths(res)), lengths(ref))
    ## rows with no match keep integer(0); matched rows carry the y ids
    has_match <- lengths(ref) > 0
    expect_equal(unname(res)[has_match], lapply(ref, function(ind) bufs$yid[ind])[has_match])
  })

  it("returns a dense table in duckspatial mode that equals the sf dense matrix", {
    res <- ddbs_intersects(pts, bufs, sparse = FALSE) |> dplyr::collect()
    ref <- sf::st_intersects(pts, bufs, sparse = FALSE)

    expect_equal(res$id_x, seq_len(500))
    expect_equal(names(res)[-1], as.character(seq_len(50)))
    expect_equal(unname(as.matrix(res[, -1])), ref, ignore_attr = TRUE)
    ## rows of x with no match are present and all FALSE
    expect_true(any(rowSums(ref) == 0))
    expect_equal(rowSums(as.matrix(res[, -1])), unname(rowSums(ref)))
  })

  it("gives FALSE (not NA) for SQL NULL geometries in the dense sf matrix", {
    conn <- ddbs_create_conn()
    on.exit(ddbs_stop_conn(conn))
    DBI::dbExecute(conn, "CREATE TABLE null_x AS SELECT 1 AS i, ST_Point(0, 0) AS geometry UNION ALL SELECT 2, NULL")
    DBI::dbExecute(conn, "CREATE TABLE null_y AS SELECT 1 AS j, ST_Point(0, 0) AS geometry")

    res <- ddbs_intersects("null_x", "null_y", conn = conn, mode = "sf", sparse = FALSE)
    expect_equal(res, matrix(c(TRUE, FALSE), nrow = 2), ignore_attr = TRUE)
    expect_equal(lapply(ddbs_intersects("null_x", "null_y", conn = conn, mode = "sf"), as.integer), list(1L, integer(0)))
  })
})

test_that("dwithin uses [lon, lat] axis order on geographic CRS (#109)", {
  ## 1 degree of longitude at lat 60 is ~55.6 km; flipped axes give ~111 km
  pts <- sf::st_as_sf(data.frame(lon = c(0, 1), lat = c(60, 60)),
                      coords = c("lon", "lat"), crs = 4326)
  near <- ddbs_predicate(pts[1, ], pts[2, ], predicate = "dwithin", distance = 80000, mode = "sf")
  far  <- ddbs_predicate(pts[1, ], pts[2, ], predicate = "dwithin", distance = 50000, mode = "sf")
  expect_equal(lengths(near), 1L)
  expect_equal(lengths(far), 0L)
 })
 
test_that("geographic dwithin aborts cleanly on non-POINT input (audit B2)", {
  expect_error(
    ddbs_predicate(countries_sf[1:2, ], countries_sf[1:2, ], predicate = "dwithin",
                   distance = 1000, mode = "sf"),
    "only support POINT"
  )
})

test_that("dwithin without `distance` warns that it uses distance = 0", {
  expect_warning(
    ddbs_predicate(points_sf[1:3, ], points_sf[1:3, ], predicate = "dwithin", mode = "sf"),
    "distance = 0"
  )
  expect_warning(
    ddbs_join(points_sf[1:3, ], points_sf[1:3, ], join = "dwithin", mode = "sf"),
    "distance = 0"
  )
})

test_that("dense predicates work when id_y values contain quotes", {
  pts <- sf::st_as_sf(data.frame(id = c("a", "b"), x = c(0, 5), y = c(0, 5)),
                      coords = c("x", "y"), crs = 4326)
  pol <- sf::st_as_sf(
    data.frame(nm = c("Cote d'Ivoire", 'say "hi"')),
    geometry = sf::st_sfc(sf::st_buffer(sf::st_point(c(0, 0)), 1),
                          sf::st_buffer(sf::st_point(c(5, 5)), 1)),
    crs = 4326
  )
  out <- ddbs_intersects(pts, pol, id_x = "id", id_y = "nm", sparse = FALSE) |>
    dplyr::collect() |>
    dplyr::arrange(id_x)
  expect_equal(names(out), c("id_x", "Cote d'Ivoire", 'say "hi"'))
  expect_equal(out[["Cote d'Ivoire"]], c(TRUE, FALSE))
  expect_equal(out[['say "hi"']], c(FALSE, TRUE))
})
