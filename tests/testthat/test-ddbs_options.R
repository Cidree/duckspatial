
testthat::skip_on_cran()

test_that("ddbs_options sets and retrieves options", {
  # Save original options to restore after test
  op_orig <- options()
  on.exit(options(op_orig))
  
  # Check default (empty call)
  defaults <- ddbs_options()
  expect_type(defaults, "list")
  expect_true("duckspatial.output_type" %in% names(defaults))

  # Set new option
  res <- ddbs_options(output_type = "sf")
  expect_equal(getOption("duckspatial.output_type"), "sf")
  expect_equal(res$duckspatial.output_type, "sf")
  
  res <- ddbs_options(output_type = "tibble")
  expect_equal(getOption("duckspatial.output_type"), "tibble")

  # Set new extended options
  ddbs_options(output_type = "raw")
  expect_equal(getOption("duckspatial.output_type"), "raw")
  
  ddbs_options(output_type = "geoarrow")
  expect_equal(getOption("duckspatial.output_type"), "geoarrow")
  
  # Invalid option should error
  expect_error(ddbs_options(output_type = "invalid"), "Invalid output_type")
  
  # Null should do nothing
  before <- getOption("duckspatial.output_type")
  ddbs_options(output_type = NULL)
  expect_equal(getOption("duckspatial.output_type"), before)
})

test_that("ddbs_sitrep runs without error", {
  # Just check it doesn't crash and returns invisible list
  expect_no_error({
    res <- ddbs_sitrep()
  })
  expect_type(res, "list")
  expect_true("output_type" %in% names(res))
  expect_true("connection_status" %in% names(res))
})

test_that("the default output_type can be set again with ddbs_options()", {
  withr::local_options(duckspatial.output_type = NULL)
  duckspatial:::.onLoad(NULL, "duckspatial")
  default <- getOption("duckspatial.output_type")
  expect_equal(default, "sf")
  expect_no_error(ddbs_options(output_type = default))

  # "duckspatial_df" (the stored default in earlier versions) is accepted as "sf"
  ddbs_options(output_type = "duckspatial_df")
  expect_equal(getOption("duckspatial.output_type"), "sf")
})

test_that("ddbs_options() rejects invalid mode values (#197)", {
  withr::local_options(duckspatial.mode = NULL)
  expect_error(ddbs_options(mode = "foo"), "must be one of")
  expect_error(ddbs_options(mode = c("sf", "foo")), "must be one of")
  expect_error(ddbs_options(mode = NA_character_), "must be one of")
  expect_error(ddbs_options(mode = 1), "must be one of")
  expect_null(getOption("duckspatial.mode"))

  ddbs_options(mode = "sf")
  expect_equal(getOption("duckspatial.mode"), "sf")
})

describe("ddbs_options(verbosity) (#81)", {

  it("defaults to 'info' on load", {
    withr::local_options(duckspatial.verbosity = NULL)
    duckspatial:::.onLoad(NULL, "duckspatial")
    expect_equal(getOption("duckspatial.verbosity"), "info")
    expect_equal(ddbs_options()$duckspatial.verbosity, "info")
  })

  it("sets every valid level and returns invisibly", {
    withr::local_options(duckspatial.verbosity = "info")
    for (lvl in c("quiet", "info", "debug")) {
      expect_invisible(res <- ddbs_options(verbosity = lvl))
      expect_equal(getOption("duckspatial.verbosity"), lvl)
      expect_equal(res$duckspatial.verbosity, lvl)
    }
  })

  it("keeps the current value when NULL", {
    withr::local_options(duckspatial.verbosity = "debug")
    ddbs_options(verbosity = NULL)
    expect_equal(getOption("duckspatial.verbosity"), "debug")
  })

  it("rejects invalid values", {
    withr::local_options(duckspatial.verbosity = "info")
    expect_error(ddbs_options(verbosity = "loud"), "Invalid `verbosity`")
    expect_error(ddbs_options(verbosity = c("quiet", "info")), "Invalid `verbosity`")
    expect_error(ddbs_options(verbosity = TRUE), "Invalid `verbosity`")
    expect_equal(getOption("duckspatial.verbosity"), "info")
  })

  it("falls back to 'info' with a warning when the option is invalid", {
    withr::local_options(duckspatial.verbosity = "loud")
    expect_warning(lvl <- duckspatial:::ddbs_get_verbosity(), "Using")
    expect_equal(lvl, "info")
  })

  it("treats the legacy duckspatial.debug option as 'debug'", {
    withr::local_options(duckspatial.verbosity = "quiet", duckspatial.debug = TRUE)
    expect_equal(duckspatial:::ddbs_get_verbosity(), "debug")
  })

  it("is reported by ddbs_sitrep()", {
    withr::local_options(duckspatial.verbosity = "debug")
    res <- suppressMessages(ddbs_sitrep())
    expect_equal(res$verbosity, "debug")
  })
})

describe("verbosity levels control messages (#81)", {

  conn <- ddbs_create_conn()
  on.exit(ddbs_stop_conn(conn), add = TRUE)
  pts_3857 <- sf::st_transform(points_sf[1:10, ], "EPSG:3857")

  it("hides success confirmations at the default 'info' level", {
    withr::local_options(duckspatial.verbosity = "info")
    expect_no_message(ddbs_centroid(nc_sf, conn = conn, name = "v_info", overwrite = TRUE))
  })

  it("shows success confirmations at the 'debug' level", {
    withr::local_options(duckspatial.verbosity = "debug")
    expect_message(
      ddbs_centroid(nc_sf, conn = conn, name = "v_debug", overwrite = TRUE),
      "Query successful"
    )
  })

  it("quiet = TRUE silences a call even at the 'debug' level", {
    withr::local_options(duckspatial.verbosity = "debug")
    expect_no_message(
      ddbs_centroid(nc_sf, conn = conn, name = "v_debug_quiet", overwrite = TRUE, quiet = TRUE)
    )
  })

  it("shows informational notes at the 'info' level", {
    withr::local_options(duckspatial.verbosity = "info")
    expect_message(ddbs_quadkey(pts_3857, level = 5), "EPSG:4326")
  })

  it("silences informational notes at the 'quiet' level", {
    withr::local_options(duckspatial.verbosity = "quiet")
    expect_no_message(ddbs_quadkey(pts_3857, level = 5))
  })

  it("never silences warnings", {
    withr::local_options(duckspatial.verbosity = "quiet")
    expect_warning(ddbs_buffer(nc_sf, 1), "degrees")
  })
})
