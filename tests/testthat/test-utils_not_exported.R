
# 0. Set up --------------------------------------------------------------

## skip tests on CRAN because they take too much time
skip_if(Sys.getenv("TEST_ONE") != "")
testthat::skip_on_cran()
testthat::skip_if_not_installed("duckdb")

## create duckdb connection
conn_test <- duckspatial::ddbs_create_conn()

## 4 squares in a projected CRS, with a reserved-word column and a
## geometry column whose name contains a space
sq <- function(x0, y0) sf::st_polygon(list(matrix(c(x0, y0, x0 + 10, y0, x0 + 10, y0 + 10, x0, y0 + 10, x0, y0), ncol = 2, byrow = TRUE)))
squares_sf <- sf::st_sf(
  id    = 1:4,
  group = c("a", "a", "b", "b"),
  geometry = sf::st_sfc(sq(0, 0), sq(10, 0), sq(0, 10), sq(10, 10), crs = 3857)
)
spaced_sf <- squares_sf
names(spaced_sf)[names(spaced_sf) == "geometry"] <- "my geom"
sf::st_geometry(spaced_sf) <- "my geom"


# 1. .ddbs_sql_ident() -----------------------------------------------------------

describe(".ddbs_sql_ident()", {

  it("wraps identifiers in double quotes and escapes embedded quotes", {
    expect_equal(.ddbs_sql_ident("geometry"), '"geometry"')
    expect_equal(.ddbs_sql_ident("my geom"), '"my geom"')
    expect_equal(.ddbs_sql_ident('we"ird'), '"we""ird"')
    expect_equal(.ddbs_sql_ident(c("a", "group")), c('"a"', '"group"'))
  })

})


# 2. Identifier quoting in SQL (#168) --------------------------------------

describe("column names with spaces or reserved words (#168)", {

  it("work as geometry column in unary, measure and affine functions", {
    expect_equal(attr(ddbs_collect(ddbs_buffer(spaced_sf, 1)), "sf_column"), "my geom")
    expect_equal(as.numeric(ddbs_area(spaced_sf, mode = "sf")), rep(100, 4))
    expect_s3_class(ddbs_collect(ddbs_centroid(spaced_sf)), "sf")
    expect_s3_class(ddbs_collect(ddbs_rotate(spaced_sf, 10)), "sf")
  })

  it("work as geometry column in binary functions, predicates and joins", {
    expect_s3_class(ddbs_collect(ddbs_join(spaced_sf, spaced_sf)), "sf")
    expect_s3_class(ddbs_collect(ddbs_intersection(spaced_sf, spaced_sf)), "sf")
    expect_no_error(dplyr::collect(ddbs_intersects(spaced_sf, spaced_sf)))
    expect_equal(nrow(ddbs_filter(spaced_sf, spaced_sf[1, ], mode = "sf")), nrow(sf::st_filter(spaced_sf, spaced_sf[1, ])))
  })

  it("escape embedded double quotes in the geometry column", {
    weird_sf <- squares_sf
    names(weird_sf)[names(weird_sf) == "geometry"] <- 'we"ird'
    sf::st_geometry(weird_sf) <- 'we"ird'
    expect_s3_class(ddbs_collect(ddbs_centroid(weird_sf)), "sf")
  })

  it("work as `by` and `new_column`", {
    expect_equal(nrow(ddbs_collect(ddbs_union_agg(squares_sf, by = "group"))), 2)
    squares_sf[["my group"]] <- squares_sf$group
    expect_equal(nrow(ddbs_collect(ddbs_union_agg(squares_sf, by = "my group"))), 2)
    expect_true("my area" %in% names(ddbs_collect(ddbs_area(squares_sf, new_column = "my area"))))
  })

  it("work in ddbs_interpolate_aw() columns", {
    source_sf <- squares_sf
    source_sf[["my value"]] <- c(1, 2, 3, 4)
    target_sf <- squares_sf[, "id"]
    names(target_sf)[1] <- "target id"
    res <- ddbs_interpolate_aw(
      target_sf, source_sf, tid = "target id", sid = "id",
      extensive = "my value", mode = "sf"
    )
    expect_equal(res[["my value"]][order(res[["target id"]])], c(1, 2, 3, 4))
  })

  it("work as schema name in ddbs_create_schema()", {
    expect_no_error(ddbs_create_schema(conn_test, "my schema", quiet = TRUE))
    schemas <- DBI::dbGetQuery(conn_test, "SELECT schema_name FROM information_schema.schemata")
    expect_true("my schema" %in% schemas$schema_name)
  })

  it("quotes table names in .ddbs_sql_table()", {
    expect_equal(.ddbs_sql_table("my table"), '"my table"')
    expect_equal(.ddbs_sql_table("s1.out"), '"s1"."out"')
    expect_equal(.ddbs_sql_table(c("my schema", "my table")), '"my schema"."my table"')
    expect_equal(.ddbs_sql_table('"already quoted"'), '"already quoted"')
    expect_equal(.ddbs_sql_table('"my schema"."my table"'), '"my schema"."my table"')
    expect_equal(.ddbs_sql_table('"a ""quoted"" name"'), '"a ""quoted"" name"')
  })

  it("quotes names that only start with a quote in .ddbs_sql_table()", {
    ## not a quoted identifier, so it must not reach the SQL as it is
    bad <- '"a"; DROP TABLE b; --'
    expect_equal(.ddbs_sql_table(bad), '"""a""; DROP TABLE b; --"')
    expect_equal(.ddbs_sql_table('"unterminated'), '"""unterminated"')
  })

  it("writes a table whose name starts with a quote without running other SQL", {
    DBI::dbExecute(conn_test, "CREATE OR REPLACE TABLE keep_me AS SELECT 1 AS a")
    bad <- '"a"; DROP TABLE keep_me; --'
    ddbs_area(squares_sf, conn = conn_test, name = bad, quiet = TRUE)
    expect_true(DBI::dbExistsTable(conn_test, "keep_me"))
    expect_true(DBI::dbExistsTable(conn_test, bad))
  })

  it("keep dotted schema.table output names working", {
    ddbs_create_schema(conn_test, "s1", quiet = TRUE)
    ddbs_area(squares_sf, conn = conn_test, name = "s1.out", quiet = TRUE)
    expect_equal(DBI::dbGetQuery(conn_test, "SELECT count(*) AS n FROM s1.out")$n, 4)
  })

})


# 3. Table names with spaces or reserved words (#168) ----------------------

describe("table names with spaces or reserved words (#168)", {

  ddbs_write_table(conn_test, squares_sf, "squares", overwrite = TRUE, quiet = TRUE)

  it("work as output names", {
    ddbs_write_table(conn_test, squares_sf, "my table", quiet = TRUE)
    ddbs_write_table(conn_test, squares_sf, "my table", overwrite = TRUE, quiet = TRUE)
    ddbs_write_table(conn_test, squares_sf, "order", quiet = TRUE)
    ddbs_area(squares_sf, conn = conn_test, name = "my area", quiet = TRUE)
    ddbs_union_agg(squares_sf, by = "group", conn = conn_test, name = "my union", quiet = TRUE)
    ddbs_rotate(squares_sf, 10, conn = conn_test, name = "my rot", quiet = TRUE)
    ddbs_transform(squares_sf, 4326, conn = conn_test, name = "my tr", quiet = TRUE)
    n <- function(t) DBI::dbGetQuery(conn_test, paste0("SELECT count(*) AS n FROM ", t))$n
    expect_equal(n('"my table"'), 4)
    expect_equal(n('"order"'), 4)
    expect_equal(n('"my area"'), 4)
    expect_equal(n('"my union"'), 2)
    expect_equal(n('"my rot"'), 4)
    expect_equal(n('"my tr"'), 4)
    expect_true("my table" %in% ddbs_list_tables(conn_test)$table_name)
  })

  it("work as output names in a quoted schema", {
    DBI::dbExecute(conn_test, 'CREATE SCHEMA IF NOT EXISTS "my schema"')
    for (i in 1:2) ddbs_area(squares_sf, conn = conn_test, name = "my schema.my area", overwrite = TRUE, quiet = TRUE)
    expect_equal(DBI::dbGetQuery(conn_test, 'SELECT count(*) AS n FROM "my schema"."my area"')$n, 4)
  })

  it("work as registered view names", {
    for (i in 1:2) ddbs_register_table(conn_test, squares_sf, "my view", overwrite = TRUE, quiet = TRUE)
    expect_equal(nrow(ddbs_read_table(conn_test, "my view")), 4)
  })

  it("work as input names", {
    DBI::dbExecute(conn_test, 'CREATE OR REPLACE TABLE "group" AS SELECT * FROM squares')
    expect_equal(nrow(ddbs_read_table(conn_test, "group")), 4)
    expect_no_error(utils::capture.output(ddbs_glimpse(conn_test, "group")))
    expect_equal(ddbs_crs(conn_test, "group"), sf::st_crs(3857))
    expect_equal(as.numeric(ddbs_area("group", conn = conn_test, mode = "sf")), rep(100, 4))
    expect_equal(nrow(ddbs_collect(ddbs_join("group", "squares", conn = conn_test))), nrow(sf::st_join(squares_sf, squares_sf)))
    expect_equal(nrow(ddbs_collect(as_duckspatial_df("group", conn = conn_test))), 4)
  })

  it("work as column names containing a double quote", {
    DBI::dbExecute(conn_test, 'CREATE OR REPLACE TABLE quoted_col AS SELECT 1 AS "a""b", * FROM squares')
    expect_no_error(utils::capture.output(ddbs_glimpse(conn_test, "quoted_col")))
    expect_true('a"b' %in% names(ddbs_read_table(conn_test, "quoted_col")))
    DBI::dbExecute(conn_test, "DROP TABLE quoted_col")
  })

  it("do not leave temporary views behind for character input", {
    views <- function() DBI::dbGetQuery(conn_test, "SELECT count(*) AS n FROM duckdb_views() WHERE NOT internal")$n
    before <- views()
    ddbs_area("group", conn = conn_test, mode = "sf")
    ddbs_collect(ddbs_buffer("group", 1, conn = conn_test))
    expect_equal(views(), before)
  })

})


## stop connection
ddbs_stop_conn(conn_test)

describe(".ddbs_resolve_conn()", {
  it("drops the imported views of both x and y", {
    conn_x <- ddbs_create_conn()
    conn_y <- ddbs_create_conn()
    conn <- ddbs_create_conn()
    on.exit({
      ddbs_stop_conn(conn_x)
      ddbs_stop_conn(conn_y)
      ddbs_stop_conn(conn)
    }, add = TRUE)
    ddbs_write_table(conn_x, nc_sf[1:5, ], "x", quiet = TRUE)
    ddbs_write_table(conn_y, nc_sf[3:8, ], "y", quiet = TRUE)
    suppressWarnings(ddbs_intersection(
      as_duckspatial_df("x", conn_x), as_duckspatial_df("y", conn_y),
      conn = conn, mode = "sf", quiet = TRUE
    ))
    left <- DBI::dbGetQuery(
      conn, "SELECT view_name FROM duckdb_views() WHERE NOT internal AND view_name LIKE 'imported_%'"
    )
    expect_equal(nrow(left), 0)
  })
})

test_that(".ddbs_get_mode() validates mode and the duckspatial.mode option (#197)", {
  withr::local_options(duckspatial.mode = NULL)
  expect_equal(.ddbs_get_mode(NULL, NULL), "duckspatial")
  expect_equal(.ddbs_get_mode("sf", NULL), "sf")
  expect_equal(.ddbs_get_mode("sf", "tbl"), "duckspatial")

  expect_error(.ddbs_get_mode("foo", NULL), "must be one of")
  expect_error(.ddbs_get_mode("foo", "tbl"), "must be one of")

  withr::local_options(duckspatial.mode = "foo")
  expect_error(.ddbs_get_mode(NULL, NULL), "duckspatial.mode")
})

test_that("exported functions reject invalid mode values (#197)", {
  expect_error(ddbs_area(argentina_ddbs, mode = "foo"), "must be one of")
  expect_error(ddbs_buffer(argentina_ddbs, 1, mode = "foo"), "must be one of")
})

describe(".ddbs_normalize_input() with schema-qualified names (#195)", {
  conn <- ddbs_create_conn()
  on.exit(ddbs_stop_conn(conn), add = TRUE)
  DBI::dbExecute(conn, "CREATE SCHEMA s1")
  DBI::dbExecute(
    conn,
    "CREATE TABLE s1.pts AS SELECT ST_SetCRS(ST_Point(0, 0), 'EPSG:3857') AS geometry"
  )
  DBI::dbExecute(conn, "CREATE VIEW s1.v AS SELECT * FROM s1.pts")

  it("finds a table in a non-main schema", {
    expect_equal(.ddbs_normalize_input("s1.pts", conn), "s1.pts")
  })

  it("finds a view in a non-main schema", {
    expect_equal(.ddbs_normalize_input("s1.v", conn), "s1.v")
  })

  it("still errors for a missing table in a schema", {
    expect_error(
      .ddbs_normalize_input("s1.nope", conn),
      "does not exist"
    )
  })

  it("lets exported functions read schema-qualified tables", {
    res <- ddbs_area("s1.pts", conn = conn, mode = "sf", quiet = TRUE)
    expect_s3_class(res, "units")
    expect_equal(as.numeric(res), 0)
  })

  it("accepts a length-two c(schema, table) name", {
    expect_equal(
      .ddbs_normalize_input(c("s1", "pts"), conn),
      c("s1", "pts")
    )
    expect_error(
      .ddbs_normalize_input(c("s1", "nope"), conn),
      "s1.nope"
    )
  })

  it("lets exported functions read c(schema, table) names", {
    area <- ddbs_area(c("s1", "pts"), conn = conn, mode = "sf", quiet = TRUE)
    expect_equal(as.numeric(area), 0)

    buf <- ddbs_buffer(c("s1", "pts"), 1, conn = conn, mode = "sf", quiet = TRUE)
    expect_s3_class(buf, "sf")
    expect_gt(as.numeric(sf::st_area(buf)), 3)

    expect_equal(ddbs_intersects(c("s1", "pts"), "s1.pts", conn = conn, mode = "sf"), list(1L))

    ddbs_buffer(c("s1", "pts"), 1, conn = conn, name = c("s1", "buf"), quiet = TRUE)
    expect_equal(DBI::dbGetQuery(conn, "SELECT count(*) AS n FROM s1.buf")$n, 1)
  })

  it("converts c(schema, table) with as_duckspatial_df()", {
    res <- as_duckspatial_df(c("s1", "pts"), conn)
    expect_s3_class(res, "duckspatial_df")
    expect_equal(ddbs_crs(res)$input, "EPSG:3857")
  })
})
