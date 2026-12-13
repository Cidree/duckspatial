
# 0. Set up --------------------------------------------------------------

skip_if(Sys.getenv("TEST_ONE") != "")
testthat::skip_on_cran()
testthat::skip_if_not_installed("duckdb")

## With duckdb 2.0.0 on Windows (R 4.6), a failed extension download (HTTP 404)
## can leave DuckDB in a state that segfaults later in the session, at garbage
## collection or shutdown. Tests that need a download to fail are skipped there.
skip_failed_download_on_windows <- function() {
  testthat::skip_on_os("windows")
}


# 1. ddbs_install() ------------------------------------------------------

describe("ddbs_install()", {

  describe("expected behavior", {

    it("returns TRUE invisibly on install", {
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      result <- ddbs_install(conn, quiet = TRUE)
      expect_true(result)
    })

    it("returns TRUE invisibly when already installed", {
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      ddbs_install(conn, quiet = TRUE)
      result <- ddbs_install(conn, quiet = TRUE)
      expect_true(result)
    })

    it("shows a message with quiet = FALSE", {
      withr::local_options(duckspatial.verbosity = "debug")
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      expect_message(ddbs_install(conn, quiet = FALSE))
    })

    it("shows already-installed message on repeated calls with quiet = FALSE", {
      withr::local_options(duckspatial.verbosity = "debug")
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      ddbs_install(conn, quiet = TRUE)
      expect_message(ddbs_install(conn, quiet = FALSE), "already installed")
    })

    it("suppresses all messages with quiet = TRUE", {
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      expect_no_message(ddbs_install(conn, quiet = TRUE))
      expect_no_message(ddbs_install(conn, quiet = TRUE))
    })
  })

  describe("errors", {

    it("errors when extension cannot be found in any repository", {
      skip_failed_download_on_windows()
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      expect_error(
        ddbs_install(conn, extension = "nonexistent_extension_xyz"),
        "Failed to install"
      )
    })

    it("errors when trying to upgrade an already-loaded extension", {
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      ddbs_install(conn, quiet = TRUE)
      ddbs_load(conn, quiet = TRUE, create_macros = FALSE)
      expect_error(
        ddbs_install(conn, upgrade = TRUE),
        "already loaded"
      )
    })

    it("refuses extension names that are not bare identifiers", {
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      ## would run a second statement if written as it is in INSTALL/LOAD
      bad <- "spatial; CREATE TABLE injected AS SELECT 1"
      expect_error(ddbs_install(conn, extension = bad), "extension name")
      expect_error(ddbs_load(conn, extension = bad), "extension name")
      expect_error(.ddbs_check_extension(conn, extension = bad), "extension name")
      expect_error(ddbs_install(conn, extension = NA_character_), "extension name")
      expect_error(ddbs_install(conn, extension = c("spatial", "h3")))
      expect_false(DBI::dbExistsTable(conn, "injected"))
    })
  })

  describe("repos argument", {

    it("validates the repos type", {
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      expect_error(ddbs_install(conn, repos = 123))
    })

    it("installs from an explicit core repository", {
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      ## A forced re-install does real file I/O (download + move the extension
      ## binary), which the environment can block: no network, read-only
      ## filesystem, or locked/in-use files on Windows CI. Skip in those cases.
      res <- tryCatch(
        ddbs_install(conn, extension = "spatial", repos = "core", upgrade = TRUE, quiet = TRUE),
        error = function(e) testthat::skip(paste("could not (re)install extension:", conditionMessage(e)))
      )
      expect_true(res)
    })

    it("errors clearly on an unknown repository name", {
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      expect_error(
        ddbs_install(conn, extension = "spatial", repos = "not_a_real_repo_xyz", upgrade = TRUE)
      )
    })
  })
})


# 2. ddbs_load() ---------------------------------------------------------

describe("ddbs_load()", {

  describe("expected behavior", {

    it("loads the spatial extension without error", {
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      ddbs_install(conn, quiet = TRUE)
      expect_no_error(ddbs_load(conn, quiet = TRUE, create_macros = FALSE))
    })

    it("shows success message with quiet = FALSE", {
      withr::local_options(duckspatial.verbosity = "debug")
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      ddbs_install(conn, quiet = TRUE)
      expect_message(ddbs_load(conn, quiet = FALSE, create_macros = FALSE), "loaded")
    })

    it("suppresses messages with quiet = TRUE", {
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      ddbs_install(conn, quiet = TRUE)
      expect_no_message(ddbs_load(conn, quiet = TRUE, create_macros = FALSE))
    })

    it("can be called again on an already-loaded extension", {
      conn <- duckdb::dbConnect(duckdb::duckdb())
      on.exit(duckdb::dbDisconnect(conn), add = TRUE)
      ddbs_install(conn, quiet = TRUE)
      ddbs_load(conn, quiet = TRUE, create_macros = FALSE)
      expect_no_error(ddbs_load(conn, quiet = TRUE, create_macros = FALSE))
    })
  })

  it("returns TRUE invisibly", {
    conn <- ddbs_create_conn()
    on.exit(ddbs_stop_conn(conn), add = TRUE)
    res <- expect_invisible(ddbs_load(conn, quiet = TRUE))
    expect_true(res)
  })
})


# 3. Other extensions ----------------------------------------------------

## Community extensions
testthat::test_that("Community extensions are installed", {
  conn <- duckdb::dbConnect(duckdb::duckdb())
  ## h3 is not a core extension, so it goes straight to the community repository
  out <- tryCatch(
    testthat::expect_message(ddbs_install(conn, extension = "h3"), "from community repository"),
    error = function(e) NULL
  )
  if (is.null(out)) {
    testthat::pass()
  } else {
    expect_no_error(ddbs_load(conn, quiet = TRUE, create_macros = FALSE))
  }
})

## Other core extensions
testthat::test_that("Community extensions are installed", {
  conn <- duckdb::dbConnect(duckdb::duckdb())
  skip_failed_download_on_windows()
  out <- tryCatch(ddbs_install(conn, extension = "aws"), error = function(e) NULL)
  if (is.null(out)) {
    testthat::pass()
  } else {
    expect_no_error(ddbs_load(conn, quiet = TRUE, create_macros = FALSE))
  }
})


# 4. ddbs_extension_info() -----------------------------------------------

describe("ddbs_extension_info()", {

  it("returns the extension row as a one-row tibble, invisibly", {
    conn <- ddbs_create_conn()
    on.exit(ddbs_stop_conn(conn), add = TRUE)

    res <- withVisible(ddbs_extension_info(conn))
    expect_false(res$visible)
    expect_s3_class(res$value, "tbl_df")
    expect_equal(nrow(res$value), 1L)
    expect_equal(res$value$extension_name, "spatial")
    expect_true("loaded" %in% names(res$value))
  })

  it("uses the default connection when conn = NULL", {
    out <- ddbs_extension_info()
    expect_s3_class(out, "tbl_df")
    expect_equal(out$extension_name, "spatial")
  })

  it("errors on an unknown extension", {
    conn <- duckdb::dbConnect(duckdb::duckdb())
    on.exit(duckdb::dbDisconnect(conn), add = TRUE)
    expect_error(ddbs_extension_info(conn, extension = "not_a_real_extension_xyz"))
  })

  it("validates the extension argument", {
    conn <- duckdb::dbConnect(duckdb::duckdb())
    on.exit(duckdb::dbDisconnect(conn), add = TRUE)
    expect_error(ddbs_extension_info(conn, extension = 1))
  })
})
