
# 0. Set up --------------------------------------------------------------

# skip tests on CRAN
skip_if(Sys.getenv("TEST_ONE") != "")
testthat::skip_on_cran()
testthat::skip_if_not_installed("duckdb")

## create duckdb connection
conn_test <- duckspatial::ddbs_create_conn()

## write data
duckspatial::ddbs_write_table(conn_test, argentina_sf, "argentina")


# 1. ddbs_generate_points() ----------------------------------------------

## - CHECK 1.1: works on all formats, n works, and seed works
## - CHECK 1.2: ddbs returns different outputs (duckspatial_df, geoarrow, sf, tbl)
## - CHECK 1.3: messages work
## - CHECK 1.4: writting a table works
## - CHECK 1.5: check different seeds
describe("ddbs_generate_points()", {

  ### EXPECTED BEHAVIOR

  describe("expected behavior", {

    it("works on all input formats, n works, and seed works", {
      output_ddbs <- ddbs_generate_points(argentina_ddbs, 50, seed = 123)
      output_sf   <- ddbs_generate_points(argentina_sf, 50, seed = 123)
      output_conn <- ddbs_generate_points("argentina", 50, conn = conn_test, seed = 123)

      expect_s3_class(output_ddbs, "duckspatial_df")
      expect_equal(nrow(ddbs_collect(output_ddbs)), 50)
      expect_equal(ddbs_collect(output_ddbs), ddbs_collect(output_sf))
      expect_equal(ddbs_collect(output_ddbs), ddbs_collect(output_conn))
    })

    it("returns different outputs based on mode argument", {
      output_sf_fmt <- ddbs_generate_points(argentina_ddbs, 10, mode = "sf")
      expect_s3_class(output_sf_fmt, "sf")
    })

    it("shows and suppresses messages correctly", {
      withr::local_options(duckspatial.verbosity = "debug")
      expect_no_message(ddbs_generate_points(argentina_ddbs, 10))
      expect_message(ddbs_generate_points("argentina", 50, conn = conn_test, name = "generate_points"))
      expect_message(ddbs_generate_points("argentina", 50, conn = conn_test, name = "generate_points", overwrite = TRUE))
      expect_true(ddbs_generate_points("argentina", 50, conn = conn_test, name = "generate_points2"))

      expect_no_message(ddbs_generate_points(argentina_ddbs, 50, quiet = TRUE))
      expect_no_message(ddbs_generate_points("argentina", 50, seed = 123, conn = conn_test, name = "generate_points", overwrite = TRUE, quiet = TRUE))
    })

    it("writes tables correctly to DuckDB", {
      output_ddbs <- ddbs_generate_points(argentina_ddbs, 50, seed = 123)
      output_tbl <- ddbs_read_table(conn_test, "generate_points")
      expect_equal(
        ddbs_collect(output_ddbs)$geometry,
        output_tbl$geometry
      )
    })

    it("produces different points with different seeds", {
      output_ddbs <- ddbs_generate_points(argentina_ddbs, 50, seed = 123)
      output_ddbs_2 <- ddbs_generate_points(argentina_ddbs, 50, seed = 678)
      expect_false(
        identical(ddbs_collect(output_ddbs), ddbs_collect(output_ddbs_2))
      )
    })

    it("accepts n and seed written in scientific notation", {
      output <- ddbs_generate_points(argentina_ddbs, 1e5, seed = 1e6, quiet = TRUE)
      expect_equal(dplyr::pull(dplyr::count(output), n), 1e5)
      expect_equal(
        ddbs_collect(ddbs_generate_points(argentina_ddbs, 1e2, seed = 1e6)),
        ddbs_collect(ddbs_generate_points(argentina_ddbs, 100L, seed = 1000000L))
      )
    })

  })

  ### ERRORS ------------------------------------------------------------

  describe("errors", {

    it("requires a valid connection when using table name", {
      expect_error(ddbs_generate_points("countries", conn = NULL))
    })

    it("requires n and seed to be whole numbers", {
      expect_error(ddbs_generate_points(argentina_ddbs, 2.5), "whole number")
      expect_error(ddbs_generate_points(argentina_ddbs, -1), "whole number")
      expect_error(ddbs_generate_points(argentina_ddbs, NA_real_), "whole number")
      expect_error(ddbs_generate_points(argentina_ddbs, 10, seed = 1.5), "whole number")
      expect_error(ddbs_generate_points(argentina_ddbs, 10, seed = "a"), "numeric")
    })

    it("validates x argument type", {
      expect_error(ddbs_generate_points(x = 999))
      expect_error(ddbs_generate_points(x = "999", conn = conn_test))
    })

    it("validates conn argument type", {
      expect_error(ddbs_generate_points(countries_ddbs, conn = 999))
    })

    it("validates new_column argument type", {
      expect_error(ddbs_generate_points(countries_ddbs, new_column = 999))
    })

    it("validates overwrite argument type", {
      expect_error(ddbs_generate_points(countries_ddbs, overwrite = 999))
    })

    it("validates quiet argument type", {
      expect_error(ddbs_generate_points(countries_ddbs, quiet = 999))
    })

    it("requires name to be a single character string", {
      expect_error(ddbs_generate_points(countries_ddbs, conn = conn_test, name = c('banana', 'banana', 'banana')))
    })
  })
  
})



# 2. ddbs_make_grid() ----------------------------------------------------

## rectangle 3x2 and triangle, both starting at (0, 0)
grid_sf <- sf::st_sf(
  id = 1:2,
  geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(0, 0), c(3, 0), c(3, 2), c(0, 2), c(0, 0)))),
    sf::st_polygon(list(rbind(c(0, 0), c(3, 0), c(0, 2), c(0, 0)))),
    crs = 3857
  )
)
grid_ddbs <- as_duckspatial_df(grid_sf)
duckspatial::ddbs_write_table(conn_test, grid_sf, "grid_input")

## - CHECK 2.1: works on all formats and returns the same output
## - CHECK 2.2: mode argument
## - CHECK 2.3: messages and table writing
## - CHECK 2.4: correctness (cells, centers, all_touch, origin, cellsize, CRS)
## - CHECK 2.5: errors
describe("ddbs_make_grid()", {

  ### EXPECTED BEHAVIOR

  describe("expected behavior", {

    it("works on all input formats", {
      output_ddbs <- ddbs_make_grid(grid_ddbs, 1)
      output_sf   <- ddbs_make_grid(grid_sf, 1)
      output_conn <- ddbs_make_grid("grid_input", 1, conn = conn_test)

      expect_s3_class(output_ddbs, "duckspatial_df")
      expect_s3_class(output_sf, "duckspatial_df")
      expect_s3_class(output_conn, "duckspatial_df")
      expect_equal(ddbs_collect(output_ddbs), ddbs_collect(output_sf))
      expect_equal(ddbs_collect(output_ddbs), ddbs_collect(output_conn))
    })

    it("returns sf when mode = 'sf'", {
      output <- ddbs_make_grid(grid_ddbs, 1, mode = "sf")
      expect_s3_class(output, "sf")
    })

    it("works on real data", {
      output <- ddbs_make_grid(argentina_ddbs, 2) |> ddbs_collect()
      expect_gt(nrow(output), 0)
      expect_true(all(sf::st_geometry_type(output) == "POLYGON"))
    })

    it("shows and suppresses messages correctly", {
      withr::local_options(duckspatial.verbosity = "debug")
      expect_no_message(ddbs_make_grid(grid_ddbs, 1))
      expect_message(ddbs_make_grid("grid_input", 1, conn = conn_test, name = "grid"))
      expect_message(ddbs_make_grid("grid_input", 1, conn = conn_test, name = "grid", overwrite = TRUE))
      expect_true(ddbs_make_grid("grid_input", 1, conn = conn_test, name = "grid2"))

      expect_no_message(ddbs_make_grid(grid_ddbs, 1, quiet = TRUE))
      expect_no_message(ddbs_make_grid("grid_input", 1, conn = conn_test, name = "grid", overwrite = TRUE, quiet = TRUE))
    })

    it("writes tables correctly to DuckDB", {
      output_ddbs <- ddbs_make_grid(grid_ddbs, 1) |> ddbs_collect()
      output_tbl  <- ddbs_read_table(conn_test, "grid")
      expect_equal(nrow(output_tbl), nrow(output_ddbs))
      expect_equal(sf::st_geometry(output_tbl), sf::st_geometry(output_ddbs))
    })

    it("keeps the input attributes and adds no columns", {
      output <- ddbs_make_grid(grid_ddbs, 1) |> ddbs_collect()
      expect_equal(names(output), names(grid_sf))
      expect_setequal(output$id, grid_sf$id)
    })

    it("keeps input columns named like the grid fields untouched", {
      input  <- grid_sf
      input$col <- c("a", "b")
      input$row <- c(10L, 20L)
      output <- ddbs_make_grid(input, 1) |> ddbs_collect()
      expect_setequal(names(output), names(input))
      expect_false(any(c("col_1", "row_1") %in% names(output)))
      expect_equal(output$col[output$id == 1][1], "a")
      expect_equal(output$row[output$id == 2][1], 20L)
    })

    it("keeps the CRS", {
      output <- ddbs_make_grid(grid_ddbs, 1) |> ddbs_collect()
      expect_equal(sf::st_crs(output), sf::st_crs(grid_sf))
      expect_equal(ddbs_crs(ddbs_make_grid(grid_ddbs, 1)), sf::st_crs(grid_sf))
    })

    it("creates the expected polygon cells", {
      output <- ddbs_make_grid(grid_sf[1, ], 1) |> ddbs_collect()
      expect_equal(nrow(output), 6)
      expect_true(all(sf::st_geometry_type(output) == "POLYGON"))
      expect_equal(as.numeric(sf::st_area(output)), rep(1, 6))
      expect_equal(
        as.numeric(sf::st_area(sf::st_union(output))),
        as.numeric(sf::st_area(grid_sf[1, ]))
      )
    })

    it("returns the cell centers with what = 'centers'", {
      output <- ddbs_make_grid(grid_sf[1, ], 1, what = "centers") |> ddbs_collect()
      coords <- sf::st_coordinates(output)
      expect_true(all(sf::st_geometry_type(output) == "POINT"))
      expect_setequal(paste(coords[, 1], coords[, 2]), paste(rep(c(0.5, 1.5, 2.5), each = 2), rep(c(0.5, 1.5), 3)))
    })

    it("uses all_touch to include intersecting cells", {
      touch    <- ddbs_make_grid(grid_sf[2, ], 1) |> ddbs_collect()
      no_touch <- ddbs_make_grid(grid_sf[2, ], 1, all_touch = FALSE) |> ddbs_collect()
      expect_equal(nrow(touch), 5)
      expect_equal(nrow(no_touch), 3)
    })

    it("accepts a cellsize of length 2", {
      output <- ddbs_make_grid(grid_sf[1, ], c(1, 2)) |> ddbs_collect()
      expect_equal(nrow(output), 3)
      expect_equal(as.numeric(sf::st_area(output)), rep(2, 3))
    })

    it("uses a custom origin", {
      output <- ddbs_make_grid(grid_sf[1, ], 1, what = "centers", origin = c(0.5, 0.5)) |>
        ddbs_collect()
      coords <- sf::st_coordinates(output)
      expect_true(all(coords %% 1 == 0))
    })

    it("aligns the grid of all features to the whole input by default", {
      shifted <- sf::st_sf(
        id = 1:2,
        geometry = sf::st_sfc(
          sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0)))),
          sf::st_polygon(list(rbind(c(5.3, 5.3), c(6.3, 5.3), c(6.3, 6.3), c(5.3, 6.3), c(5.3, 5.3)))),
          crs = 3857
        )
      )
      output <- ddbs_make_grid(shifted, 1, what = "centers") |> ddbs_collect()
      coords <- sf::st_coordinates(output)
      expect_true(all(coords %% 1 == 0.5))
    })


    it("computes the cell size from n", {
      by_n    <- ddbs_make_grid(grid_sf[1, ], n = c(3, 2)) |> ddbs_collect()
      by_size <- ddbs_make_grid(grid_sf[1, ], 1) |> ddbs_collect()
      expect_equal(nrow(by_n), 6)
      expect_equal(sf::st_geometry(by_n), sf::st_geometry(by_size))
    })

    it("uses a 10 x 10 grid by default", {
      output <- ddbs_make_grid(grid_sf[1, ]) |> ddbs_collect()
      expect_equal(nrow(output), 100)
      expect_equal(as.numeric(sf::st_area(output)), rep(0.06, 100))
    })

    it("gives cellsize precedence over n", {
      output <- ddbs_make_grid(grid_sf[1, ], cellsize = 1, n = 50) |> ddbs_collect()
      expect_equal(nrow(output), 6)
    })
  })

  ### ERRORS ------------------------------------------------------------

  describe("errors", {

    it("requires a valid connection when using table name", {
      expect_error(ddbs_make_grid("grid_input", 1, conn = NULL))
    })

    it("validates x argument type", {
      expect_error(ddbs_make_grid(x = 999, 1))
      expect_error(ddbs_make_grid(x = "999", 1, conn = conn_test))
    })

    it("validates cellsize", {
      expect_error(ddbs_make_grid(grid_ddbs, 0), "cellsize")
      expect_error(ddbs_make_grid(grid_ddbs, -1), "cellsize")
      expect_error(ddbs_make_grid(grid_ddbs, c(1, 2, 3)), "cellsize")
      expect_error(ddbs_make_grid(grid_ddbs, "1"), "cellsize")
    })

    it("validates n", {
      expect_error(ddbs_make_grid(grid_ddbs, n = 0), "n")
      expect_error(ddbs_make_grid(grid_ddbs, n = 1.5), "n")
      expect_error(ddbs_make_grid(grid_ddbs, n = c(1, 2, 3)), "n")
      expect_error(ddbs_make_grid(grid_ddbs, n = "a"), "n")
    })

    it("fails with n when the bounding box has zero width or height", {
      line_sf <- sf::st_sf(
        geometry = sf::st_sfc(sf::st_linestring(rbind(c(0, 0), c(3, 0))), crs = 3857)
      )
      expect_error(ddbs_make_grid(line_sf), "zero width or height")
      expect_no_error(ddbs_make_grid(line_sf, cellsize = 1) |> ddbs_collect())
    })

    it("validates what", {
      expect_error(ddbs_make_grid(grid_ddbs, 1, what = "banana"))
    })

    it("validates origin", {
      expect_error(ddbs_make_grid(grid_ddbs, 1, origin = 1), "origin")
      expect_error(ddbs_make_grid(grid_ddbs, 1, origin = c("a", "b")), "origin")
    })

    it("validates all_touch", {
      expect_error(ddbs_make_grid(grid_ddbs, 1, all_touch = 999), "all_touch")
      expect_error(ddbs_make_grid(grid_ddbs, 1, all_touch = c(TRUE, FALSE)), "all_touch")
    })

    it("validates overwrite argument type", {
      expect_error(ddbs_make_grid(grid_ddbs, 1, overwrite = 999))
    })

    it("validates quiet argument type", {
      expect_error(ddbs_make_grid(grid_ddbs, 1, quiet = 999))
    })

    it("requires name to be a single character string", {
      expect_error(ddbs_make_grid(grid_ddbs, 1, conn = conn_test, name = c("banana", "banana", "banana")))
    })

    it("fails on point geometries", {
      expect_error(ddbs_make_grid(points_ddbs, 1) |> ddbs_collect())
    })
  })

})


## stop connection
duckspatial::ddbs_stop_conn(conn_test)

