
# 0. Set up --------------------------------------------------------------

## skip tests on CRAN because they take too much time
skip_if(Sys.getenv("TEST_ONE") != "")
testthat::skip_on_cran()
testthat::skip_if_not_installed("duckdb")

## create duckdb connection
conn_test <- duckspatial::ddbs_create_conn()

## write data
duckspatial::ddbs_write_table(conn_test, countries_sf, "countries")


# 1. ddbs_boundary() -------------------------------------------------------

## - CHECK 1.1: works on all formats
## - CHECK 1.2: ddbs returns different outputs (duckspatial_df, geoarrow, sf, tbl)
## - CHECK 1.3: messages work
## - CHECK 1.4: writting a table works
## - CHECK 1.5: geometry type should be line
## - CHECK 2.1: general errors
describe("ddbs_boundary()", {

  ### EXPECTED BEHAVIOR -------------------------------------------------

  describe("expected behavior", {

    it("works on all input formats", {
      output_ddbs <- ddbs_boundary(countries_ddbs)
      output_sf   <- ddbs_boundary(countries_sf)
      output_conn <- ddbs_boundary("countries", conn = conn_test)

      expect_s3_class(output_ddbs, "duckspatial_df")
      expect_equal(nrow(ddbs_collect(output_ddbs)), nrow(countries_sf))
      expect_equal(ddbs_collect(output_ddbs), ddbs_collect(output_sf))
      expect_equal(ddbs_collect(output_ddbs), ddbs_collect(output_conn))
    })

    it("returns different output formats", {
      output_sf_fmt <- ddbs_boundary(countries_ddbs, mode = "sf")
      expect_s3_class(output_sf_fmt, "sf")
    })

    it("shows and suppresses messages correctly", {
      withr::local_options(duckspatial.verbosity = "debug")
      expect_no_message(ddbs_boundary(countries_ddbs))
      expect_message(ddbs_boundary("countries", conn = conn_test, name = "boundary"))
      expect_message(ddbs_boundary("countries", conn = conn_test, name = "boundary", overwrite = TRUE))
      expect_true(ddbs_boundary("countries", conn = conn_test, name = "boundary2"))

      expect_no_message(ddbs_boundary(countries_ddbs, quiet = TRUE))
      expect_no_message(ddbs_boundary("countries", conn = conn_test, name = "boundary", overwrite = TRUE, quiet = TRUE))
    })

    it("writes tables correctly to DuckDB", {
      output_tbl <- ddbs_read_table(conn_test, "boundary")
      expect_equal(
        ddbs_collect(ddbs_boundary(countries_ddbs))$geometry,
        output_tbl$geometry
      )
    })

    it("produces LINESTRING / MULTILINESTRING geometry", {
      geom_type <- sf::st_geometry_type(ddbs_collect(ddbs_boundary(countries_ddbs))) |> as.character()
      expect_in(geom_type, c("LINESTRING", "MULTILINESTRING"))
    })
  })

  ### ERRORS

  describe("errors", {

    it("requires a valid connection when using table name", {
      expect_error(ddbs_boundary("countries", conn = NULL))
    })

    it("validates x argument type", {
      expect_error(ddbs_boundary(x = 999))
      expect_error(ddbs_boundary(x = "999", conn = conn_test))
    })

    it("validates conn argument type", {
      expect_error(ddbs_boundary(countries_ddbs, conn = 999))
    })

    it("validates new_column argument type", {
      expect_error(ddbs_boundary(countries_ddbs, new_column = 999))
    })

    it("validates overwrite argument type", {
      expect_error(ddbs_boundary(countries_ddbs, overwrite = 999))
    })

    it("validates quiet argument type", {
      expect_error(ddbs_boundary(countries_ddbs, quiet = 999))
    })

    it("requires name to be a single character string", {
      expect_error(ddbs_boundary(countries_ddbs, conn = conn_test, name = c('banana', 'banana', 'banana')))
    })
  })
})


# 2. ddbs_envelope() -------------------------------------------------------

## - CHECK 1.1: works on all formats
## - CHECK 1.2: ddbs returns different outputs (duckspatial_df, geoarrow, sf, tbl)
## - CHECK 1.3: messages work
## - CHECK 1.4: writting a table works
## - CHECK 1.5: geometry type should be polygon
## - CHECK 1.6: by_feature works as expected
## - CHECK 1.7: extent should be the same as input
## - CHECK 2.1: specific errors
## - CHECK 2.2: general errors
describe("ddbs_envelope()", {

  ### EXPECTED BEHAVIOR -------------------------------------------------

  describe("expected behavior", {

    it("works on all input formats", {
      output_ddbs <- ddbs_envelope(countries_ddbs)
      output_sf   <- ddbs_envelope(countries_sf)
      output_conn <- ddbs_envelope("countries", conn = conn_test)

      expect_s3_class(output_ddbs, "duckspatial_df")
      expect_equal(ddbs_collect(output_ddbs), ddbs_collect(output_sf))
      expect_equal(ddbs_collect(output_ddbs), ddbs_collect(output_conn))
    })

    it("returns different output formats", {
      output_sf_fmt <- ddbs_envelope(countries_ddbs, mode = "sf")
      expect_s3_class(output_sf_fmt, "sf")
    })

    it("shows and suppresses messages correctly", {
      withr::local_options(duckspatial.verbosity = "debug")
      expect_no_message(ddbs_envelope(countries_ddbs))
      expect_message(ddbs_envelope("countries", conn = conn_test, name = "envelope"))
      expect_message(ddbs_envelope("countries", conn = conn_test, name = "envelope", overwrite = TRUE))
      expect_true(ddbs_envelope("countries", conn = conn_test, name = "envelope2"))

      expect_no_message(ddbs_envelope(countries_ddbs, quiet = TRUE))
      expect_no_message(ddbs_envelope("countries", conn = conn_test, name = "envelope", overwrite = TRUE, quiet = TRUE))
    })

    it("writes tables correctly to DuckDB", {
      output_tbl <- ddbs_read_table(conn_test, "envelope")
      expect_equal(
        ddbs_collect(ddbs_envelope(countries_ddbs))$geometry,
        output_tbl$geometry
      )
    })

    it("produces POLYGON / MULTIPOLYGON geometry", {
      geom_type <- sf::st_geometry_type(ddbs_collect(ddbs_envelope(countries_ddbs))) |> as.character()
      expect_in(geom_type, c("POLYGON", "MULTIPOLYGON"))
    })

    it("respects by_feature argument", {
      bf_false <- ddbs_envelope(countries_sf, by_feature = FALSE) |> ddbs_collect()
      bf_true  <- ddbs_envelope(countries_sf, by_feature = TRUE) |> ddbs_collect()

      expect_equal(nrow(bf_false), 1)
      expect_equal(nrow(bf_true), nrow(countries_sf))
    })

    it("produces the same extent as input", {
      output <- ddbs_envelope(countries_ddbs)
      extent_output <- ddbs_bbox(output)
      extent_input  <- ddbs_bbox(countries_ddbs)

      expect_equal(extent_output, extent_input)
    })

  })

  ### ERRORS ------------------------------------------------------------

  describe("errors", {

    it("validates by_feature argument", {
      expect_error(ddbs_envelope(countries_ddbs, by_feature = "TRUE"))
    })

    it("requires a valid connection when using table name", {
      expect_error(ddbs_envelope("countries", conn = NULL))
    })

    it("validates x argument type", {
      expect_error(ddbs_envelope(x = 999))
      expect_error(ddbs_envelope(x = "999", conn = conn_test))
    })

    it("validates conn argument type", {
      expect_error(ddbs_envelope(countries_ddbs, conn = 999))
    })

    it("validates new_column argument type", {
      expect_error(ddbs_envelope(countries_ddbs, new_column = 999))
    })

    it("validates overwrite argument type", {
      expect_error(ddbs_envelope(countries_ddbs, overwrite = 999))
    })

    it("validates quiet argument type", {
      expect_error(ddbs_envelope(countries_ddbs, quiet = 999))
    })

    it("requires name to be a single character string", {
      expect_error(ddbs_envelope(countries_ddbs, conn = conn_test, name = c('banana', 'banana', 'banana')))
    })
  })
})



# 3. ddbs_bbox() ---------------------------------------------------------

## - CHECK 1.1: works on all formats
## - CHECK 1.2: messages work
## - CHECK 1.3: writting a table works
## - CHECK 1.4: by_feature works as expected
## - CHECK 2.1: specific errors
## - CHECK 2.2: general errors
describe("ddbs_bbox()", {

  ### EXPECTED BEHAVIOR -------------------------------------------------

  describe("expected behavior", {

    it("works on all input formats", {
      output_ddbs <- ddbs_bbox(countries_ddbs)
      output_sf   <- ddbs_bbox(countries_sf)
      output_conn <- ddbs_bbox("countries", conn = conn_test)

      expect_s3_class(output_ddbs, "bbox")
      expect_equal(output_ddbs, output_sf)
      expect_equal(output_ddbs, output_conn)
    })

    it("all output formats work", {
      output_bbox    <- ddbs_bbox(countries_ddbs)
      output_tbl_db  <- ddbs_bbox(countries_ddbs, by_feature = TRUE)
      output_bbox_sf <- ddbs_bbox(countries_ddbs, mode = "sf")
      output_tbl_sf  <- ddbs_bbox(countries_ddbs, by_feature = TRUE, mode = "sf")
      
      expect_s3_class(output_bbox, "bbox")
      expect_s3_class(output_tbl_db, "tbl_duckdb_connection")
      expect_s3_class(output_bbox_sf, "bbox")
      expect_s3_class(output_tbl_sf, "data.frame")

    })

    it("shows and suppresses messages correctly", {
      withr::local_options(duckspatial.verbosity = "debug")
      expect_no_message(ddbs_bbox(countries_ddbs))
      expect_message(ddbs_bbox("countries", conn = conn_test, name = "bbox"))
      expect_message(ddbs_bbox("countries", conn = conn_test, name = "bbox", overwrite = TRUE))
      expect_true(ddbs_bbox("countries", conn = conn_test, name = "bbox2"))

      expect_no_message(ddbs_bbox(countries_ddbs, quiet = TRUE))
      expect_no_message(ddbs_bbox("countries", conn = conn_test, name = "bbox", overwrite = TRUE, quiet = TRUE))
    })

    it("writes tables correctly to DuckDB", {
      output_tbl <- DBI::dbReadTable(conn_test, "bbox")
      expect_equal(
        ddbs_bbox(countries_ddbs, mode = "sf") |> as.numeric(), 
        as.numeric(output_tbl)
      )
    })

    it("same results as sf package", {
      output_ddbs <- ddbs_bbox(countries_ddbs)
      output_sf <- ddbs_bbox(countries_sf)

      expect_equal(output_ddbs, output_sf)
    })

  })

  ### ERRORS ------------------------------------------------------------

  describe("errors", {

    it("validates by_feature argument", {
      expect_error(ddbs_bbox(countries_ddbs, by_feature = "TRUE"))
    })

    it("requires a valid connection when using table name", {
      expect_error(ddbs_bbox("countries", conn = NULL))
    })

    it("validates x argument type", {
      expect_error(ddbs_bbox(x = 999))
      expect_error(ddbs_bbox(x = "999", conn = conn_test))
    })

    it("validates conn argument type", {
      expect_error(ddbs_bbox(countries_ddbs, conn = 999))
    })

    it("validates new_column argument type", {
      expect_error(ddbs_bbox(countries_ddbs, new_column = 999))
    })

    it("validates overwrite argument type", {
      expect_error(ddbs_bbox(countries_ddbs, overwrite = 999))
    })

    it("validates quiet argument type", {
      expect_error(ddbs_bbox(countries_ddbs, quiet = 999))
    })

    it("requires name to be a single character string", {
      expect_error(ddbs_bbox(countries_ddbs, conn = conn_test, name = c('banana', 'banana', 'banana')))
    })
  })
})


# 4. ddbs_make_envelope() ------------------------------------------------

## - CHECK 1.1: returns a single-row duckspatial_df
## - CHECK 1.2: returns different output formats
## - CHECK 1.3: messages work
## - CHECK 1.4: writing a table works
## - CHECK 1.5: produced geometry has the expected bbox
## - CHECK 1.6: geometry type is POLYGON
## - CHECK 2.1: validates coordinate arguments
## - CHECK 2.2: general errors

describe("ddbs_make_envelope()", {

  describe("expected behavior", {

    it("returns a single-row duckspatial_df", {
      output <- ddbs_make_envelope(0, 0, 10, 10)
      expect_s3_class(output, "duckspatial_df")
      expect_equal(nrow(ddbs_collect(output)), 1L)
    })

    it("returns different output formats", {
      output_sf_fmt <- ddbs_make_envelope(0, 0, 10, 10, mode = "sf")
      expect_s3_class(output_sf_fmt, "sf")
    })

    it("shows and suppresses messages correctly", {
      withr::local_options(duckspatial.verbosity = "debug")
      expect_no_message(ddbs_make_envelope(0, 0, 10, 10))
      expect_message(ddbs_make_envelope(0, 0, 10, 10, conn = conn_test, name = "make_envelope"))
      expect_message(ddbs_make_envelope(0, 0, 10, 10, conn = conn_test, name = "make_envelope", overwrite = TRUE))
      expect_true(ddbs_make_envelope(0, 0, 10, 10, conn = conn_test, name = "make_envelope2"))

      expect_no_message(ddbs_make_envelope(0, 0, 10, 10, quiet = TRUE))
      expect_no_message(ddbs_make_envelope(0, 0, 10, 10, conn = conn_test, name = "make_envelope", overwrite = TRUE, quiet = TRUE))
    })

    it("writes tables correctly to DuckDB", {
      output_tbl <- ddbs_read_table(conn_test, "make_envelope")
      expect_equal(
        ddbs_collect(ddbs_make_envelope(0, 0, 10, 10))$geometry,
        output_tbl$geometry
      )
    })

    it("produces a POLYGON geometry", {
      geom_type <- sf::st_geometry_type(ddbs_collect(ddbs_make_envelope(0, 0, 10, 10))) |> as.character()
      expect_equal(geom_type, "POLYGON")
    })

    it("bbox of result matches the input coordinates", {
      bbox_out <- ddbs_bbox(ddbs_make_envelope(-10, -20, 30, 40))
      expect_equal(as.numeric(bbox_out), c(-10, -20, 30, 40))
    })

  })

  describe("errors", {

    it("requires numeric coordinate arguments", {
      expect_error(ddbs_make_envelope("a", 0, 10, 10))
      expect_error(ddbs_make_envelope(0, "b", 10, 10))
      expect_error(ddbs_make_envelope(0, 0, "c", 10))
      expect_error(ddbs_make_envelope(0, 0, 10, "d"))
    })

    it("validates conn argument type", {
      expect_error(ddbs_make_envelope(0, 0, 10, 10, conn = 999))
    })

    it("validates overwrite argument type", {
      expect_error(ddbs_make_envelope(0, 0, 10, 10, overwrite = 999))
    })

    it("validates quiet argument type", {
      expect_error(ddbs_make_envelope(0, 0, 10, 10, quiet = 999))
    })

    it("requires name to be a single character string", {
      expect_error(ddbs_make_envelope(0, 0, 10, 10, conn = conn_test, name = c("a", "b", "b")))
    })

    it("errors on unexpected arguments", {
      expect_error(ddbs_make_envelope(0, 0, 10, 10, new_column = 999))
    })

  })

})


# 5. ddbs_minimum_rotated_rectangle() ------------------------------------

## - CHECK 1.1: works on all formats
## - CHECK 1.2: returns different output formats
## - CHECK 1.3: messages work
## - CHECK 1.4: writing a table works
## - CHECK 1.5: geometry type is POLYGON
## - CHECK 1.6: result bbox encloses the input bbox
## - CHECK 2.1: general errors

describe("ddbs_minimum_rotated_rectangle()", {

  describe("expected behavior", {

    it("works on all input formats", {
      output_ddbs <- ddbs_minimum_rotated_rectangle(countries_ddbs)
      output_sf   <- ddbs_minimum_rotated_rectangle(countries_sf)
      output_conn <- ddbs_minimum_rotated_rectangle("countries", conn = conn_test)

      expect_s3_class(output_ddbs, "duckspatial_df")
      expect_equal(nrow(ddbs_collect(output_ddbs)), nrow(countries_sf))
      expect_equal(ddbs_collect(output_ddbs), ddbs_collect(output_sf))
      expect_equal(ddbs_collect(output_ddbs), ddbs_collect(output_conn))
    })

    it("returns different output formats", {
      output_sf_fmt <- ddbs_minimum_rotated_rectangle(countries_ddbs, mode = "sf")
      expect_s3_class(output_sf_fmt, "sf")
    })

    it("shows and suppresses messages correctly", {
      withr::local_options(duckspatial.verbosity = "debug")
      expect_no_message(ddbs_minimum_rotated_rectangle(countries_ddbs))
      expect_message(ddbs_minimum_rotated_rectangle("countries", conn = conn_test, name = "min_rect"))
      expect_message(ddbs_minimum_rotated_rectangle("countries", conn = conn_test, name = "min_rect", overwrite = TRUE))
      expect_true(ddbs_minimum_rotated_rectangle("countries", conn = conn_test, name = "min_rect2"))

      expect_no_message(ddbs_minimum_rotated_rectangle(countries_ddbs, quiet = TRUE))
      expect_no_message(ddbs_minimum_rotated_rectangle("countries", conn = conn_test, name = "min_rect", overwrite = TRUE, quiet = TRUE))
    })

    it("writes tables correctly to DuckDB", {
      output_tbl <- ddbs_read_table(conn_test, "min_rect")
      expect_equal(
        ddbs_collect(ddbs_minimum_rotated_rectangle(countries_ddbs))$geometry,
        output_tbl$geometry
      )
    })

    it("produces POLYGON geometry", {
      geom_type <- sf::st_geometry_type(ddbs_collect(ddbs_minimum_rotated_rectangle(argentina_ddbs))) |> as.character()
      expect_equal(geom_type, "POLYGON")
    })

    it("result bounding box encloses the input bounding box", {
      result_bbox <- ddbs_bbox(ddbs_minimum_rotated_rectangle(argentina_ddbs))
      input_bbox  <- ddbs_bbox(argentina_ddbs)

      expect_lte(result_bbox[["xmin"]], input_bbox[["xmin"]])
      expect_gte(result_bbox[["xmax"]], input_bbox[["xmax"]])
      expect_lte(result_bbox[["ymin"]], input_bbox[["ymin"]])
      expect_gte(result_bbox[["ymax"]], input_bbox[["ymax"]])
    })

  })

  describe("errors", {

    it("requires a valid connection when using table name", {
      expect_error(ddbs_minimum_rotated_rectangle("countries", conn = NULL))
    })

    it("validates x argument type", {
      expect_error(ddbs_minimum_rotated_rectangle(x = 999))
      expect_error(ddbs_minimum_rotated_rectangle(x = "999", conn = conn_test))
    })

    it("validates conn argument type", {
      expect_error(ddbs_minimum_rotated_rectangle(countries_ddbs, conn = 999))
    })

    it("validates overwrite argument type", {
      expect_error(ddbs_minimum_rotated_rectangle(countries_ddbs, overwrite = 999))
    })

    it("validates quiet argument type", {
      expect_error(ddbs_minimum_rotated_rectangle(countries_ddbs, quiet = 999))
    })

    it("requires name to be a single character string", {
      expect_error(ddbs_minimum_rotated_rectangle(countries_ddbs, conn = conn_test, name = c("a", "b", "b")))
    })

    it("errors on unexpected arguments", {
      expect_error(ddbs_minimum_rotated_rectangle(countries_ddbs, new_column = 999))
    })

  })

})


# 6. ddbs_expand() -------------------------------------------------------

## - CHECK 1.1: works on all formats
## - CHECK 1.2: returns different output formats
## - CHECK 1.3: messages work
## - CHECK 1.4: writing a table works
## - CHECK 1.5: geometry type is POLYGON and number of rows is kept
## - CHECK 1.6: bbox is expanded by `distance` in every direction
## - CHECK 2.1: specific errors
## - CHECK 2.2: general errors

describe("ddbs_expand()", {

  describe("expected behavior", {

    it("works on all input formats", {
      output_ddbs <- ddbs_expand(countries_ddbs, distance = 1)
      output_sf   <- ddbs_expand(countries_sf, distance = 1)
      output_conn <- ddbs_expand("countries", distance = 1, conn = conn_test)

      expect_s3_class(output_ddbs, "duckspatial_df")
      expect_equal(nrow(ddbs_collect(output_ddbs)), nrow(countries_sf))
      expect_equal(ddbs_collect(output_ddbs), ddbs_collect(output_sf))
      expect_equal(ddbs_collect(output_ddbs), ddbs_collect(output_conn))
    })

    it("returns different output formats", {
      output_sf_fmt <- ddbs_expand(countries_ddbs, distance = 1, mode = "sf")
      expect_s3_class(output_sf_fmt, "sf")
    })

    it("shows and suppresses messages correctly", {
      withr::local_options(duckspatial.verbosity = "debug")
      expect_no_message(ddbs_expand(countries_ddbs, distance = 1))
      expect_message(ddbs_expand("countries", distance = 1, conn = conn_test, name = "expand"))
      expect_message(ddbs_expand("countries", distance = 1, conn = conn_test, name = "expand", overwrite = TRUE))
      expect_true(ddbs_expand("countries", distance = 1, conn = conn_test, name = "expand2"))

      expect_no_message(ddbs_expand(countries_ddbs, distance = 1, quiet = TRUE))
      expect_no_message(ddbs_expand("countries", distance = 1, conn = conn_test, name = "expand", overwrite = TRUE, quiet = TRUE))
    })

    it("writes tables correctly to DuckDB", {
      output_tbl <- ddbs_read_table(conn_test, "expand")
      expect_equal(
        ddbs_collect(ddbs_expand(countries_ddbs, distance = 1))$geometry,
        output_tbl$geometry
      )
    })

    it("produces POLYGON geometry", {
      geom_type <- sf::st_geometry_type(ddbs_collect(ddbs_expand(countries_ddbs, distance = 1))) |> as.character()
      expect_true(all(geom_type == "POLYGON"))
    })

    it("expands the bounding box by distance in every direction", {
      square_sf <- sf::st_sf(
        id       = 1L,
        geometry = sf::st_sfc(sf::st_polygon(list(
          rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0))
        ))),
        crs = 4326
      )

      bbox_out <- ddbs_bbox(ddbs_expand(square_sf, distance = 1))
      expect_equal(as.numeric(bbox_out), c(-1, -1, 2, 2))

      bbox_in  <- ddbs_bbox(argentina_ddbs)
      bbox_out <- ddbs_bbox(ddbs_expand(argentina_ddbs, distance = 0.5))
      expect_equal(as.numeric(bbox_out), as.numeric(bbox_in) + c(-0.5, -0.5, 0.5, 0.5))
    })

    it("preserves the CRS", {
      output <- ddbs_expand(countries_ddbs, distance = 1)
      expect_equal(ddbs_crs(output), ddbs_crs(countries_ddbs))
    })

  })

  describe("errors", {

    it("requires a numeric distance", {
      expect_error(ddbs_expand(countries_ddbs))
      expect_error(ddbs_expand(countries_ddbs, distance = "1"))
    })

    it("requires a valid connection when using table name", {
      expect_error(ddbs_expand("countries", distance = 1, conn = NULL))
    })

    it("validates x argument type", {
      expect_error(ddbs_expand(x = 999, distance = 1))
      expect_error(ddbs_expand(x = "999", distance = 1, conn = conn_test))
    })

    it("validates conn argument type", {
      expect_error(ddbs_expand(countries_ddbs, distance = 1, conn = 999))
    })

    it("validates overwrite argument type", {
      expect_error(ddbs_expand(countries_ddbs, distance = 1, overwrite = 999))
    })

    it("validates quiet argument type", {
      expect_error(ddbs_expand(countries_ddbs, distance = 1, quiet = 999))
    })

    it("requires name to be a single character string", {
      expect_error(ddbs_expand(countries_ddbs, distance = 1, conn = conn_test, name = c("a", "b", "b")))
    })

    it("errors on unexpected arguments", {
      expect_error(ddbs_expand(countries_ddbs, distance = 1, new_column = 999))
    })

  })

})


## stop connection
duckspatial::ddbs_stop_conn(conn_test)

