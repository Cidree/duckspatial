
# 0. Set up --------------------------------------------------------------

## skip tests on CRAN because they take too much time
skip_if(Sys.getenv("TEST_ONE") != "")
testthat::skip_on_cran()
testthat::skip_if_not_installed("duckdb")

## exported developer API and the old (pre-rename) names kept as aliases
dev_api <- c(
  normalize_spatial_input     = ".ddbs_normalize_input",
  resolve_spatial_connections = ".ddbs_resolve_conn",
  get_query_list              = ".ddbs_get_query_list",
  get_query_name              = ".ddbs_get_query_name",
  get_geom_name               = ".ddbs_get_geom_name",
  get_mode                    = ".ddbs_get_mode",
  build_geom_query            = ".ddbs_sql_geom",
  sql_ident                   = ".ddbs_sql_ident",
  sql_table                   = ".ddbs_sql_table",
  ddbs_quote_sql_string       = ".ddbs_sql_string",
  ddbs_handle_query           = ".ddbs_handle_query",
  create_duckdb_table         = ".ddbs_create_table",
  overwrite_table             = ".ddbs_overwrite_table",
  feedback_query              = ".ddbs_feedback",
  ddbs_temp_view_name         = ".ddbs_temp_view_name",
  ddbs_temp_table_name        = ".ddbs_temp_table_name",
  crs_equal                   = ".ddbs_crs_equal",
  check_loaded_extension      = ".ddbs_check_extension",
  dbConnCheck                 = ".ddbs_conn_check"
)
for (a in c("logic", "xy", "name", "mode", "character_scalar", "numeric",
            "strict_positive_numeric", "positive_numeric", "integer_scalar",
            "numeric_interval", "conn_character", "conn_x_name",
            "geometry_column", "col_exists", "geom_type")) {
  dev_api[paste0("assert_", a)] <- paste0(".ddbs_assert_", a)
}

## A toy operation written only with exported helpers, as an extension
## package would (see vignette("extending-duckspatial"))
toy_centroid <- function(x, conn = NULL, name = NULL, mode = NULL,
                         overwrite = FALSE, quiet = FALSE) {
  duckspatial::.ddbs_assert_xy(x, "x")
  duckspatial::.ddbs_assert_conn_x_name(conn, x, name)
  duckspatial::.ddbs_assert_conn_character(conn, x)
  duckspatial::.ddbs_assert_name(name)
  duckspatial::.ddbs_assert_mode(mode)
  duckspatial::.ddbs_assert_logic(overwrite, "overwrite")
  duckspatial::.ddbs_assert_logic(quiet, "quiet")

  x     <- duckspatial::.ddbs_normalize_input(x, conn)
  crs_x <- duckspatial::ddbs_crs(x, conn)
  mode  <- duckspatial::.ddbs_get_mode(mode, name)

  res <- duckspatial::.ddbs_resolve_conn(x, conn = conn, quiet = quiet)
  on.exit(res$cleanup(), add = TRUE)
  x_list <- duckspatial::.ddbs_get_query_list(res$x, res$conn)
  on.exit(x_list$cleanup(), add = TRUE)

  x_geom <- attr(x, "sf_column")
  if (is.null(x_geom)) {
    x_geom <- duckspatial::.ddbs_get_geom_name(res$conn, x_list$query_name)
  }
  duckspatial::.ddbs_assert_geometry_column(x_geom, x_list)

  geom  <- duckspatial::.ddbs_sql_ident(x_geom)
  query <- paste0(
    "SELECT * EXCLUDE (", geom, "), ",
    duckspatial::.ddbs_sql_geom(paste0("ST_Centroid(", geom, ")"), name, crs_x, mode),
    " AS ", geom, " FROM ", x_list$sql_name
  )

  if (!is.null(name)) {
    duckspatial::.ddbs_create_table(res$conn, name, query, overwrite, quiet)
  } else {
    duckspatial::.ddbs_handle_query(query, res$conn, mode, crs = crs_x, x_geom = x_geom)
  }
}

## create duckdb connection
conn_test <- duckspatial::ddbs_create_conn()
duckspatial::ddbs_write_table(conn_test, argentina_sf, "argentina", quiet = TRUE)
duckspatial::ddbs_write_table(conn_test, argentina_sf, "my table", quiet = TRUE)


# 1. Exports -------------------------------------------------------------

describe("developer API exports", {

  exports <- getNamespaceExports("duckspatial")

  it("exports every .ddbs_* helper", {
    expect_true(all(dev_api %in% exports))
  })

  it("exports new_duckspatial_df()", {
    expect_true("new_duckspatial_df" %in% exports)
  })

  it("keeps the old names as unexported aliases", {
    ns <- asNamespace("duckspatial")
    expect_true(all(vapply(names(dev_api), exists, logical(1), envir = ns, inherits = FALSE)))
    expect_false(any(names(dev_api) %in% exports))
  })

  it("aliases forward to the new helpers", {
    expect_identical(
      duckspatial:::sql_ident("a b"),
      duckspatial::.ddbs_sql_ident("a b")
    )
    expect_identical(duckspatial:::get_mode(NULL, "tbl"), "duckspatial")
    expect_error(duckspatial:::assert_logic("a", "quiet"), "TRUE or FALSE")
  })

})


# 2. A function built on the developer API -------------------------------

describe("a function built only with the developer API", {

  it("returns a duckspatial_df by default, keeping the CRS", {
    out <- toy_centroid(argentina_ddbs)
    expect_s3_class(out, "duckspatial_df")
    expect_equal(ddbs_crs(out), ddbs_crs(argentina_ddbs))
    expect_equal(as.character(ddbs_geometry_type(out, by_feature = FALSE)), "POINT")
  })

  it("returns sf with mode = 'sf'", {
    out <- toy_centroid(argentina_ddbs, mode = "sf")
    expect_s3_class(out, "sf")
    expect_equal(sf::st_crs(out), sf::st_crs(argentina_sf))
  })

  it("accepts sf input", {
    expect_s3_class(toy_centroid(argentina_sf), "duckspatial_df")
  })

  it("writes a table with name", {
    out <- toy_centroid("argentina", conn = conn_test, name = "argentina_centroid")
    expect_true(out)
    res <- ddbs_read_table(conn_test, "argentina_centroid")
    expect_s3_class(res, "sf")
    expect_equal(sf::st_crs(res), sf::st_crs(argentina_sf))
    expect_equal(as.character(sf::st_geometry_type(res)), "POINT")
  })

  it("works with a table name that needs quoting (sql_name)", {
    tbl_quoted <- suppressWarnings(
      as_duckspatial_df(dplyr::tbl(conn_test, "my table"), crs = "EPSG:4326")
    )
    out <- toy_centroid(tbl_quoted, mode = "sf")
    expect_s3_class(out, "sf")
    expect_equal(nrow(out), nrow(argentina_sf))

    out <- toy_centroid("my table", conn = conn_test, mode = "sf")
    expect_s3_class(out, "sf")
  })

  it("respects overwrite", {
    expect_error(toy_centroid("argentina", conn = conn_test, name = "argentina_centroid"))
    expect_no_error(
      toy_centroid("argentina", conn = conn_test, name = "argentina_centroid", overwrite = TRUE)
    )
  })

})


# 3. Assertions ----------------------------------------------------------

describe("developer API assertions", {

  it("report the error from the calling function", {
    err <- tryCatch(toy_centroid(argentina_ddbs, quiet = "yes"), error = function(e) e)
    expect_match(conditionMessage(err), "`quiet` must be either TRUE or FALSE")
    expect_identical(deparse(conditionCall(err)[[1]]), "toy_centroid")

    err <- tryCatch(toy_centroid(1), error = function(e) e)
    expect_identical(deparse(conditionCall(err)[[1]]), "toy_centroid")
  })

  it(".ddbs_assert_logic() rejects non-scalar and NA values", {
    expect_invisible(.ddbs_assert_logic(TRUE))
    expect_error(.ddbs_assert_logic(NA, "quiet"), "TRUE or FALSE")
    expect_error(.ddbs_assert_logic(c(TRUE, FALSE), "quiet"), "TRUE or FALSE")
    expect_error(.ddbs_assert_logic("TRUE", "quiet"), "TRUE or FALSE")
  })

  it("validate other argument types", {
    expect_error(.ddbs_assert_mode("foo"), "must be one of")
    expect_error(.ddbs_assert_name(1), "character string")
    expect_error(.ddbs_assert_character_scalar(1, "arg"), "single character string")
    expect_error(.ddbs_assert_strict_positive_numeric(0, "arg"), "> 0")
    expect_error(.ddbs_assert_positive_numeric(-1, "arg"), ">= 0")
    expect_error(.ddbs_assert_integer_scalar(1.5, "arg"), "integer")
    expect_error(.ddbs_assert_numeric_interval(2, 0, 1, "arg"), "between 0 and 1")
    expect_error(.ddbs_assert_conn_character(NULL, "tbl"), "connection cannot be NULL")
    expect_error(.ddbs_assert_conn_x_name(NULL, argentina_sf, "tbl"), "must be a valid connection")
    expect_error(
      .ddbs_assert_col_exists(conn_test, "argentina", "nope", "x"),
      "not found"
    )
    expect_error(
      .ddbs_assert_geom_type("argentina", conn_test, "POINT"),
      "Invalid geometry type"
    )
  })

})


# 4. Output helpers ------------------------------------------------------

describe("developer API SQL helpers", {

  it("quote identifiers, tables and strings", {
    expect_identical(.ddbs_sql_ident('a"b'), '"a""b"')
    expect_identical(.ddbs_sql_table("main.tbl"), '"main"."tbl"')
    expect_identical(.ddbs_sql_table(c("main", "tbl")), '"main"."tbl"')
    expect_identical(.ddbs_sql_string(NULL, "it's"), "'it''s'")
  })

  it(".ddbs_sql_geom() returns WKB for sf output and a CRS cast otherwise", {
    expect_match(.ddbs_sql_geom("g", NULL, "EPSG:4326", "sf"), "^ST_AsWKB\\(g\\)$")
    expect_match(.ddbs_sql_geom("g", NULL, "EPSG:4326", "duckspatial"), "GEOMETRY\\('EPSG:4326'\\)")
    expect_match(.ddbs_sql_geom("g", "tbl", "EPSG:4326", "sf"), "GEOMETRY\\('EPSG:4326'\\)")
  })

})


ddbs_stop_conn(conn_test)
