# 0. Set up --------------------------------------------------------------

## skip tests on CRAN because they take too much time
skip_if(Sys.getenv("TEST_ONE") != "")
testthat::skip_on_cran()
testthat::skip_if_not_installed("duckdb")

## create duckdb connection
conn_test <- duckspatial::ddbs_create_conn()

## known point set (projected CRS, planar units):
## - group "a": 3 points 1 unit apart + 1 isolated point (noise for eps = 1.5)
## - group "b": 4 points 1 unit apart
clust_sf <- sf::st_as_sf(
  data.frame(
    id  = 1:8,
    grp = rep(c("a", "b"), each = 4),
    x   = c(0, 1, 2, 50, 100, 101, 102, 103),
    y   = 0
  ),
  coords = c("x", "y"),
  crs = 3035
)
clust_ddbs <- as_duckspatial_df(clust_sf)

## write data in the database
duckspatial::ddbs_write_table(conn_test, clust_sf, "clust")


# 1. ddbs_cluster_dbscan -------------------------------------------------

## expected behaviour for inherits(x, "sf" / "duckspatial_df" / "character")
## - returns duckspatial_df by default, integer vector with mode sf
## - writes tables, shows/suppresses messages
## - correct clusters and noise, CRS kept, row order kept, `by` partitions
## Check that errors work
describe("ddbs_cluster_dbscan()", {

  ### EXPECTED BEHAVIOUR - SF INPUT

  describe("expected behavior on sf input", {

    it("returns a duckspatial_df by default", {
      output <- ddbs_cluster_dbscan(clust_sf, eps = 1.5, min_points = 2)
      expect_s3_class(output, "duckspatial_df")
      expect_true("cluster_id" %in% colnames(output))
    })

    it("returns an integer vector with mode sf", {
      output <- ddbs_cluster_dbscan(clust_sf, eps = 1.5, min_points = 2, mode = "sf")
      expect_type(output, "integer")
      expect_length(output, nrow(clust_sf))
    })

    it("writes tables to the database", {
      output <- ddbs_cluster_dbscan(clust_sf, 1.5, 2, conn = conn_test, name = "db_sf_tbl")
      expect_true(output)
      expect_true("cluster_id" %in% DBI::dbListFields(conn_test, "db_sf_tbl"))
    })

    it("shows and suppresses messages correctly", {
      withr::local_options(duckspatial.verbosity = "debug")
      expect_no_message(ddbs_cluster_dbscan(clust_sf, 1.5, 2))
      expect_message(ddbs_cluster_dbscan(clust_sf, 1.5, 2, conn = conn_test, name = "db_sf_tbl2"))

      expect_no_message(ddbs_cluster_dbscan(clust_sf, 1.5, 2, quiet = TRUE))
      expect_no_message(ddbs_cluster_dbscan(clust_sf, 1.5, 2, conn = conn_test, name = "db_sf_tbl3", quiet = TRUE))
    })

    it("computes clusters and noise correctly", {
      output <- ddbs_cluster_dbscan(clust_sf, eps = 1.5, min_points = 2, mode = "sf")
      expect_equal(output, c(0L, 0L, 0L, NA, 1L, 1L, 1L, 1L))
    })

    it("marks everything as noise when min_points is too high", {
      output <- ddbs_cluster_dbscan(clust_sf, eps = 1.5, min_points = 10, mode = "sf")
      expect_true(all(is.na(output)))
    })

    it("restarts cluster ids within each group with by", {
      output <- ddbs_cluster_dbscan(clust_sf, eps = 1.5, min_points = 2, by = "grp", mode = "sf")
      expect_equal(output, c(0L, 0L, 0L, NA, 0L, 0L, 0L, 0L))
    })

    it("uses the custom new_column name", {
      output <- ddbs_cluster_dbscan(clust_sf, 1.5, 2, new_column = "cl") |> ddbs_collect()
      expect_true("cl" %in% names(output))
      expect_false("cluster_id" %in% names(output))
    })

    it("keeps the CRS, attributes and row order", {
      output <- ddbs_cluster_dbscan(clust_sf, 1.5, 2) |> ddbs_collect()
      expect_equal(sf::st_crs(output), sf::st_crs(clust_sf))
      expect_equal(output$id, clust_sf$id)
      expect_equal(output$grp, clust_sf$grp)
    })

    it("materializes data correctly (st_as_sf, collect, ddbs_collect)", {
      output <- ddbs_cluster_dbscan(clust_sf, 1.5, 2)

      output_sf      <- output |> st_as_sf()
      output_collect <- output |> collect()
      output_ddbs    <- output |> ddbs_collect()

      expect_identical(output_sf, output_collect)
      expect_identical(output_collect, output_ddbs)
      expect_s3_class(output_sf, "sf")
    })

    it("produces identical results for vector and column outputs", {
      output_vec    <- ddbs_cluster_dbscan(clust_sf, 1.5, 2, mode = "sf")
      output_column <- ddbs_cluster_dbscan(clust_sf, 1.5, 2) |> ddbs_collect()
      expect_equal(output_vec, output_column$cluster_id)
    })
  })

  ### EXPECTED BEHAVIOUR - DUCKSPATIAL_DF INPUT

  describe("expected behavior on duckspatial_df input", {

    it("returns a duckspatial_df by default", {
      output <- ddbs_cluster_dbscan(clust_ddbs, 1.5, 2)
      expect_s3_class(output, "duckspatial_df")
    })

    it("returns an integer vector with mode sf", {
      output <- ddbs_cluster_dbscan(clust_ddbs, 1.5, 2, mode = "sf")
      expect_equal(output, c(0L, 0L, 0L, NA, 1L, 1L, 1L, 1L))
    })

    it("warns when creating table from different connections", {
      expect_warning(ddbs_cluster_dbscan(clust_ddbs, 1.5, 2, conn = conn_test, name = "db_ddbs_tbl"))
    })

    it("works on polygons (nc)", {
      output <- ddbs_cluster_dbscan(nc_ddbs, eps = 0, min_points = 2, mode = "sf")
      expect_length(output, nrow(nc_sf))
      expect_true(any(!is.na(output)))
    })
  })

  ### EXPECTED BEHAVIOUR - DUCKDB TABLE INPUT

  describe("expected behavior on DuckDB table input", {

    it("returns a duckspatial_df by default", {
      output <- ddbs_cluster_dbscan("clust", 1.5, 2, conn = conn_test)
      expect_s3_class(output, "duckspatial_df")
    })

    it("returns correct ids with mode sf", {
      output <- ddbs_cluster_dbscan("clust", 1.5, 2, conn = conn_test, mode = "sf")
      expect_equal(output, c(0L, 0L, 0L, NA, 1L, 1L, 1L, 1L))
    })

    it("writes tables to the database", {
      expect_true(ddbs_cluster_dbscan("clust", 1.5, 2, conn = conn_test, name = "db_tbl_tbl"))
    })

    it("shows and suppresses messages correctly", {
      withr::local_options(duckspatial.verbosity = "debug")
      expect_message(ddbs_cluster_dbscan("clust", 1.5, 2, conn = conn_test, name = "db_tbl_tbl2"))
      expect_no_message(ddbs_cluster_dbscan("clust", 1.5, 2, conn = conn_test, name = "db_tbl_tbl3", quiet = TRUE))
    })
  })

  ### EXPECTED ERRORS

  describe("errors", {

    it("errors if overwrite = FALSE and table already exists", {
      ddbs_cluster_dbscan(clust_sf, 1.5, 2, conn = conn_test, name = "dup_db_tbl")
      expect_error(ddbs_cluster_dbscan(clust_sf, 1.5, 2, conn = conn_test, name = "dup_db_tbl"))
      expect_true(ddbs_cluster_dbscan(clust_sf, 1.5, 2, conn = conn_test, name = "dup_db_tbl", overwrite = TRUE))
    })

    it("errors on invalid x type", {
      expect_error(ddbs_cluster_dbscan(999, 1.5, 2))
      expect_error(ddbs_cluster_dbscan(TRUE, 1.5, 2))
    })

    it("requires conn when x is a table name", {
      expect_error(ddbs_cluster_dbscan("clust", 1.5, 2))
    })

    it("errors on a non-existent table", {
      expect_error(ddbs_cluster_dbscan("no_such_table", 1.5, 2, conn = conn_test))
    })

    it("errors on invalid eps and min_points", {
      expect_error(ddbs_cluster_dbscan(clust_sf, -1, 2), "eps")
      expect_error(ddbs_cluster_dbscan(clust_sf, "a", 2), "eps")
      expect_error(ddbs_cluster_dbscan(clust_sf, c(1, 2), 2), "eps")
      expect_error(ddbs_cluster_dbscan(clust_sf, 1.5, 0), "min_points")
      expect_error(ddbs_cluster_dbscan(clust_sf, 1.5, 2.5), "min_points")
    })

    it("errors on invalid by", {
      expect_error(ddbs_cluster_dbscan(clust_sf, 1.5, 2, by = 1), "by")
      expect_error(ddbs_cluster_dbscan(clust_sf, 1.5, 2, by = "nope"), "nope")
    })

    it("errors on invalid arguments", {
      expect_error(ddbs_cluster_dbscan(clust_sf, 1.5, 2, overwrite = "yes"))
      expect_error(ddbs_cluster_dbscan(clust_sf, 1.5, 2, quiet = "yes"))
      expect_error(ddbs_cluster_dbscan(clust_sf, 1.5, 2, new_column = c("a", "b")))
      expect_error(ddbs_cluster_dbscan(clust_sf, 1.5, 2, conn = conn_test, name = c("a", "b", "b")))
    })
  })
})


# 2. ddbs_cluster_kmeans -------------------------------------------------

describe("ddbs_cluster_kmeans()", {

  ### EXPECTED BEHAVIOUR - SF INPUT

  describe("expected behavior on sf input", {

    it("returns a duckspatial_df by default", {
      output <- ddbs_cluster_kmeans(clust_sf, k = 2)
      expect_s3_class(output, "duckspatial_df")
      expect_true("cluster_id" %in% colnames(output))
    })

    it("returns an integer vector with mode sf", {
      output <- ddbs_cluster_kmeans(clust_sf, k = 2, mode = "sf")
      expect_type(output, "integer")
      expect_length(output, nrow(clust_sf))
    })

    it("writes tables to the database", {
      expect_true(ddbs_cluster_kmeans(clust_sf, 2, conn = conn_test, name = "km_sf_tbl"))
    })

    it("shows and suppresses messages correctly", {
      withr::local_options(duckspatial.verbosity = "debug")
      expect_no_message(ddbs_cluster_kmeans(clust_sf, 2))
      expect_message(ddbs_cluster_kmeans(clust_sf, 2, conn = conn_test, name = "km_sf_tbl2"))

      expect_no_message(ddbs_cluster_kmeans(clust_sf, 2, quiet = TRUE))
      expect_no_message(ddbs_cluster_kmeans(clust_sf, 2, conn = conn_test, name = "km_sf_tbl3", quiet = TRUE))
    })

    it("separates two well-separated groups", {
      output <- ddbs_cluster_kmeans(clust_sf[-4, ], k = 2, mode = "sf")
      expect_equal(output, c(0L, 0L, 0L, 1L, 1L, 1L, 1L))
    })

    it("returns k distinct ids, and fewer when k > n", {
      expect_length(unique(ddbs_cluster_kmeans(clust_sf, k = 3, mode = "sf")), 3)
      output <- ddbs_cluster_kmeans(clust_sf, k = 20, mode = "sf")
      expect_true(length(unique(output)) <= nrow(clust_sf))
      expect_false(anyNA(output))
    })

    it("restarts cluster ids within each group with by", {
      output <- ddbs_cluster_kmeans(clust_sf, k = 1, by = "grp", mode = "sf")
      expect_equal(output, rep(0L, 8))
    })

    it("is deterministic", {
      expect_identical(
        ddbs_cluster_kmeans(points_sf, k = 5, mode = "sf"),
        ddbs_cluster_kmeans(points_sf, k = 5, mode = "sf")
      )
    })

    it("keeps the CRS, attributes and row order", {
      output <- ddbs_cluster_kmeans(clust_sf, 2) |> ddbs_collect()
      expect_equal(sf::st_crs(output), sf::st_crs(clust_sf))
      expect_equal(output$id, clust_sf$id)
    })

    it("produces identical results for vector and column outputs", {
      output_vec    <- ddbs_cluster_kmeans(clust_sf, 2, mode = "sf")
      output_column <- ddbs_cluster_kmeans(clust_sf, 2) |> ddbs_collect()
      expect_equal(output_vec, output_column$cluster_id)
    })
  })

  ### EXPECTED BEHAVIOUR - DUCKSPATIAL_DF INPUT

  describe("expected behavior on duckspatial_df input", {

    it("returns a duckspatial_df by default", {
      expect_s3_class(ddbs_cluster_kmeans(clust_ddbs, 2), "duckspatial_df")
    })

    it("warns when creating table from different connections", {
      expect_warning(ddbs_cluster_kmeans(clust_ddbs, 2, conn = conn_test, name = "km_ddbs_tbl"))
    })

    it("works on polygons (nc) and keeps row order", {
      output <- ddbs_cluster_kmeans(nc_ddbs, k = 4) |> ddbs_collect()
      expect_equal(output$NAME, nc_sf$NAME)
      expect_length(unique(output$cluster_id), 4)
    })
  })

  ### EXPECTED BEHAVIOUR - DUCKDB TABLE INPUT

  describe("expected behavior on DuckDB table input", {

    it("returns a duckspatial_df by default", {
      expect_s3_class(ddbs_cluster_kmeans("clust", 2, conn = conn_test), "duckspatial_df")
    })

    it("writes tables to the database", {
      expect_true(ddbs_cluster_kmeans("clust", 2, conn = conn_test, name = "km_tbl_tbl"))
    })
  })

  ### EXPECTED ERRORS

  describe("errors", {

    it("errors if overwrite = FALSE and table already exists", {
      ddbs_cluster_kmeans(clust_sf, 2, conn = conn_test, name = "dup_km_tbl")
      expect_error(ddbs_cluster_kmeans(clust_sf, 2, conn = conn_test, name = "dup_km_tbl"))
    })

    it("errors on invalid x type", {
      expect_error(ddbs_cluster_kmeans(999, 2))
    })

    it("requires conn when x is a table name", {
      expect_error(ddbs_cluster_kmeans("clust", 2))
    })

    it("errors on a non-existent table", {
      expect_error(ddbs_cluster_kmeans("no_such_table", 2, conn = conn_test))
    })

    it("errors on invalid k", {
      expect_error(ddbs_cluster_kmeans(clust_sf, 0), "k")
      expect_error(ddbs_cluster_kmeans(clust_sf, 2.5), "k")
      expect_error(ddbs_cluster_kmeans(clust_sf, "a"), "k")
      expect_error(ddbs_cluster_kmeans(clust_sf, c(1, 2)), "k")
    })

    it("errors on invalid by", {
      expect_error(ddbs_cluster_kmeans(clust_sf, 2, by = "nope"), "nope")
    })

    it("errors on invalid arguments", {
      expect_error(ddbs_cluster_kmeans(clust_sf, 2, overwrite = "yes"))
      expect_error(ddbs_cluster_kmeans(clust_sf, 2, quiet = "yes"))
      expect_error(ddbs_cluster_kmeans(clust_sf, 2, conn = conn_test, name = c("a", "b", "b")))
    })
  })
})


# 3. Clean up -------------------------------------------------------------

duckspatial::ddbs_stop_conn(conn_test)
