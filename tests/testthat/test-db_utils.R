
# ddbs_list_tables() -------------------------------------------------------

describe("ddbs_list_tables()", {

  ## setup: spatial table, non-spatial table, view, no-CRS table,
  ## table with two geometry columns, mixed geometry types, quoted name
  conn <- ddbs_temp_conn()
  ddbs_write_table(conn, argentina_sf, "arg", quiet = TRUE)
  DBI::dbWriteTable(conn, "arg_tbl", sf::st_drop_geometry(argentina_sf))
  DBI::dbExecute(conn, "CREATE VIEW arg_view AS SELECT * FROM arg")
  DBI::dbExecute(conn, "
    CREATE TABLE no_crs AS
    SELECT 1 AS id, ST_Point(1, 2)::GEOMETRY AS geom
  ")
  DBI::dbExecute(conn, "
    CREATE TABLE two_geoms AS
    SELECT 1 AS id,
           ST_SetCRS(ST_Point(1, 2), 'EPSG:4326') AS geom_a,
           ST_SetCRS(ST_Point(3, 4), 'EPSG:3857') AS geom_b
  ")
  DBI::dbExecute(conn, "
    CREATE TABLE mixed AS
    SELECT * FROM (VALUES
      (1, ST_GeomFromText('POINT (1 1)')),
      (2, ST_GeomFromText('LINESTRING (0 0, 1 1)'))
    ) t(id, geom)
  ")
  DBI::dbExecute(conn, "
    CREATE TABLE \"my table\" AS
    SELECT 1 AS id, ST_Point(1, 2) AS geom
  ")

  arg_geom <- attr(argentina_sf, "sf_column")

  expected_cols <- c(
    "table_schema", "table_name", "table_type",
    "is_spatial", "geometry_column", "crs", "geometry_type"
  )

  res     <- ddbs_list_tables(conn)
  res_gt  <- ddbs_list_tables(conn, geom_type = TRUE)
  row_of  <- \(df, name) df[df$table_name == name, ]

  it("returns a data.frame with the expected columns and types", {
    expect_s3_class(res, "data.frame")
    expect_named(res, expected_cols)
    expect_type(res$is_spatial, "logical")
    for (col in setdiff(expected_cols, "is_spatial")) {
      expect_type(res[[col]], "character")
    }
  })

  it("returns one row per table", {
    expect_false(anyDuplicated(paste(res$table_schema, res$table_name)) > 0)
    expect_equal(sum(res$table_name == "two_geoms"), 1)
  })

  it("returns an empty data.frame with the same columns for an empty database", {
    conn_empty <- ddbs_temp_conn()
    res_empty  <- ddbs_list_tables(conn_empty)
    expect_equal(nrow(res_empty), 0)
    expect_named(res_empty, expected_cols)
  })

  it("keeps the same tables as information_schema.tables", {
    info <- DBI::dbGetQuery(conn, "
      SELECT table_schema, table_name, table_type
      FROM information_schema.tables
    ")
    key_res  <- sort(paste(res$table_schema, res$table_name, res$table_type))
    key_info <- sort(paste(info$table_schema, info$table_name, info$table_type))
    expect_equal(key_res, key_info)
  })

  it("flags spatial and non-spatial tables", {
    expect_true(row_of(res, "arg")$is_spatial)
    expect_equal(row_of(res, "arg")$geometry_column, arg_geom)

    expect_false(row_of(res, "arg_tbl")$is_spatial)
    expect_true(is.na(row_of(res, "arg_tbl")$geometry_column))
    expect_true(is.na(row_of(res, "arg_tbl")$crs))
  })

  it("lists views with their geometry column and CRS", {
    view <- row_of(res, "arg_view")
    expect_equal(view$table_type, "VIEW")
    expect_true(view$is_spatial)
    expect_equal(view$geometry_column, arg_geom)
    expect_equal(view$crs, row_of(res, "arg")$crs)
  })

  it("reads the CRS from the column type", {
    expect_equal(row_of(res, "arg")$crs, "EPSG:4326")
    expect_equal(
      sf::st_crs(row_of(res, "arg")$crs),
      sf::st_crs(ddbs_crs("arg", conn = conn))
    )
  })

  it("returns NA crs for an untyped GEOMETRY column", {
    no_crs <- row_of(res, "no_crs")
    expect_true(no_crs$is_spatial)
    expect_true(is.na(no_crs$crs))
  })

  it("joins several geometry columns into one row", {
    two <- row_of(res, "two_geoms")
    expect_equal(two$geometry_column, "geom_a, geom_b")
    expect_equal(two$crs, "EPSG:4326, EPSG:3857")
  })

  it("does not compute geometry_type by default", {
    expect_true(all(is.na(res$geometry_type)))
  })

  it("computes geometry_type when geom_type = TRUE", {
    expect_equal(row_of(res_gt, "arg")$geometry_type, "POLYGON")
    expect_equal(row_of(res_gt, "arg_view")$geometry_type, "POLYGON")
    expect_equal(row_of(res_gt, "no_crs")$geometry_type, "POINT")
    expect_equal(row_of(res_gt, "two_geoms")$geometry_type, "POINT")
    expect_true(is.na(row_of(res_gt, "arg_tbl")$geometry_type))
  })

  it("lists every geometry type found in a mixed table", {
    types <- strsplit(row_of(res_gt, "mixed")$geometry_type, ", ")[[1]]
    expect_setequal(types, c("POINT", "LINESTRING"))
  })

  it("does not change the other columns when geom_type = TRUE", {
    cols <- setdiff(expected_cols, "geometry_type")
    expect_equal(res_gt[, cols], res[, cols])
  })

  it("handles table names that need quoting", {
    quoted <- row_of(res_gt, "my table")
    expect_equal(nrow(quoted), 1)
    expect_true(quoted$is_spatial)
    expect_equal(quoted$geometry_type, "POINT")
  })

  it("errors when conn is not a connection", {
    expect_error(ddbs_list_tables("not a connection"))
    expect_error(ddbs_list_tables(argentina_sf))
  })

})
