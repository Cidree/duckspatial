devtools::load_all()
library(duckdb)

# Draft --------------------------------------------------------------------

#' List tables in a DuckDB connection, with spatial metadata
#'
#' @param conn DuckDB connection.
#' @param geom_type If `TRUE`, scans each spatial table to get the distinct
#'   geometry types (POINT, POLYGON, ...). This reads the data, so it can be
#'   slow on large tables or views over remote files. Default `FALSE`.
#'
#' @returns `data.frame` with columns `table_schema`, `table_name`,
#'   `table_type`, `is_spatial`, `geometry_column`, `crs` and `geometry_type`.
ddbs_list_tables <- function(conn, geom_type = FALSE) {

  ## 1. One metadata query (no DESCRIBE per table): tables + geometry columns
  meta <- DBI::dbGetQuery(conn, "
      SELECT
        t.table_schema,
        t.table_name,
        t.table_type,
        c.column_name AS geom_col,
        c.data_type   AS geom_data_type
      FROM information_schema.tables t
      LEFT JOIN information_schema.columns c
        ON  t.table_catalog = c.table_catalog
        AND t.table_schema  = c.table_schema
        AND t.table_name    = c.table_name
        AND c.data_type ILIKE 'GEOMETRY%'
      ORDER BY t.table_schema, t.table_name, c.ordinal_position
    ")

  ## 2. CRS lives in the type itself: GEOMETRY('EPSG:4326') -> EPSG:4326
  crs_match <- regmatches(
    meta$geom_data_type,
    regexec("^GEOMETRY\\('((?:''|[^'])*)'\\)$", meta$geom_data_type,
            perl = TRUE, ignore.case = TRUE)
  )
  meta$crs <- vapply(
    crs_match,
    \(m) if (length(m) == 2L) gsub("''", "'", m[[2]], fixed = TRUE) else NA_character_,
    character(1)
  )

  ## 3. One row per table (several geometry columns are joined with ", ")
  key <- paste(meta$table_schema, meta$table_name, sep = "\r")
  out <- meta[!duplicated(key), c("table_schema", "table_name", "table_type")]
  out_key <- key[!duplicated(key)]
  collapse <- \(x) {
    x <- x[!is.na(x)]
    if (length(x) == 0) NA_character_ else paste(x, collapse = ", ")
  }
  out$geometry_column <- vapply(out_key, \(k) collapse(meta$geom_col[key == k]), character(1), USE.NAMES = FALSE)
  out$crs             <- vapply(out_key, \(k) collapse(unique(meta$crs[key == k])), character(1), USE.NAMES = FALSE)
  out$is_spatial      <- !is.na(out$geometry_column)

  ## 4. Optional: geometry types need a scan of the data
  out$geometry_type <- NA_character_
  if (isTRUE(geom_type)) {
    for (i in which(out$is_spatial)) {
      ## first geometry column only
      g_col   <- meta$geom_col[key == out_key[i] & !is.na(meta$geom_col)][1]
      q_geom  <- DBI::dbQuoteIdentifier(conn, g_col)
      q_table <- DBI::dbQuoteIdentifier(
        conn, DBI::Id(schema = out$table_schema[i], table = out$table_name[i])
      )
      res <- tryCatch(
        DBI::dbGetQuery(conn, glue::glue("
          SELECT string_agg(DISTINCT ST_GeometryType({q_geom})::VARCHAR, ', ') AS gt
          FROM {q_table}
        ")),
        error = function(e) NULL
      )
      if (!is.null(res)) out$geometry_type[i] <- res$gt[[1]]
    }
  }

  rownames(out) <- NULL
  out[, c("table_schema", "table_name", "table_type",
          "is_spatial", "geometry_column", "crs", "geometry_type")]
}


# Checks -------------------------------------------------------------------

conn <- ddbs_create_conn()
argentina_ddbs <- ddbs_open_dataset("inst/spatial/argentina.geojson")
argentina_tbl <- ddbs_drop_geometry(argentina_ddbs)
ddbs_write_table(conn, argentina_ddbs, "argentina_spatial")
ddbs_write_table(conn, argentina_ddbs, "argentina_spatial2")
ddbs_write_table(conn, argentina_ddbs, "argentina_spatial3")
ddbs_write_table(conn, argentina_tbl, "arg_tbl")

## a view, a geometry without CRS, and a table with 2 geometry columns
DBI::dbExecute(conn, "CREATE VIEW test_view AS SELECT * FROM arg_tbl")
DBI::dbExecute(conn, "CREATE TABLE no_crs AS SELECT 1 AS id, ST_Point(1, 2)::GEOMETRY AS geom")
DBI::dbExecute(conn, "
  CREATE TABLE two_geoms AS
  SELECT 1 AS id,
         ST_SetCRS(ST_Point(1, 2), 'EPSG:4326') AS geom_a,
         ST_SetCRS(ST_Point(3, 4), 'EPSG:3857') AS geom_b
")

ddbs_list_tables(conn)
ddbs_list_tables_new(conn)
ddbs_list_tables_new(conn, geom_type = TRUE)

## comparison with DESCRIBE (one query per table)
DBI::dbGetQuery(conn, "DESCRIBE test;")
