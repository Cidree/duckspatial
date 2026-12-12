



#' Perform a spatial filter
#'
#' Filters geometries based on a spatial relationship with another geometry, 
#' such as intersection, containment, or proximity.
#'
#' @template x
#' @template y
#' @template predicate
#' @template conn_null
#' @template conn_x_conn_y
#' @template name
#' @param distance a numeric value specifying the distance for ST_DWithin. Units are
#' metres for geographic (lon/lat) CRSs, and the CRS units for projected CRSs
#' (e.g. US survey feet for EPSG:2264). The inputs must have a CRS;
#' on a geographic CRS only POINT geometries are supported
#' @template mode
#' @template overwrite
#' @template quiet
#'
#' @template returns_mode
#'
#' @template spatial_join_predicates
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # RECOMMENDED: Efficient lazy workflow using ddbs_open_dataset
#' library(duckspatial)
#'
#' # Load data directly as lazy spatial data frames (CRS auto-detected)
#' countries <- ddbs_open_dataset(
#'   system.file("spatial/countries.geojson", package = "duckspatial")
#' )
#'
#' argentina <- ddbs_open_dataset(
#'   system.file("spatial/argentina.geojson", package = "duckspatial")
#' )
#'
#' # Lazy filter - computation stays in DuckDB
#' neighbors <- ddbs_filter(countries, argentina, predicate = "touches")
#'
#' # Collect to sf when needed
#' neighbors_sf <- dplyr::collect(neighbors) |> sf::st_as_sf()
#'
#'
#' # Alternative: using sf objects directly (legacy compatibility)
#' library(sf)
#'
#' countries_sf <- st_read(system.file("spatial/countries.geojson", package = "duckspatial"))
#' argentina_sf <- st_read(system.file("spatial/argentina.geojson", package = "duckspatial"))
#'
#' result <- ddbs_filter(countries_sf, argentina_sf, predicate = "touches")
#'
#'
#' # Alternative: using table names in a duckdb connection
#' conn <- ddbs_create_conn(dbdir = "memory")
#'
#' ddbs_write_table(conn, countries_sf, "countries")
#' ddbs_write_table(conn, argentina_sf, "argentina")
#'
#' ddbs_filter(conn = conn, "countries", "argentina", predicate = "touches")
#' }
ddbs_filter <- function(
    x,
    y,
    predicate = "intersects",
    conn = NULL,
    conn_x = NULL,
    conn_y = NULL,
    name = NULL,
    distance = NULL,
    mode = NULL,
    overwrite = FALSE,
    quiet = FALSE) {

    # 0. Validate inputs
    .ddbs_assert_xy(x, "x")
    .ddbs_assert_xy(y, "y")
    .ddbs_assert_name(name)
    .ddbs_assert_mode(mode)
    .ddbs_assert_logic(overwrite, "overwrite")
    .ddbs_assert_logic(quiet, "quiet")
    
    # Validate predicate early (it aborts on invalid)
    sel_pred <- get_st_predicate(predicate)

    # 1. Prepare inputs

    ## 1.1. Resolve conn_x/conn_y defaults from 'conn' for character inputs
    if (is.null(conn_x) && !is.null(conn) && is.character(x)) conn_x <- conn
    if (is.null(conn_y) && !is.null(conn) && is.character(y)) conn_y <- conn

    ## 1.2. Normalize inputs (coerce tbl_duckdb_connection to duckspatial_df, 
    ## validate character table names)
    x <- .ddbs_normalize_input(x, conn_x)
    y <- .ddbs_normalize_input(y, conn_y)

    ## 1.3. Pre-extract attributes
    crs_x    <- ddbs_crs(x, conn_x)
    crs_y    <- ddbs_crs(y, conn_y)
    sf_col_x <- attr(x, "sf_column")
    sf_col_y <- attr(y, "sf_column")
    mode     <- .ddbs_get_mode(mode, name)

    ## 1.3. Resolve spatial connections and handle imports
    resolve_res <- .ddbs_resolve_conn(x, y, conn, conn_x, conn_y, quiet = quiet)
    # NOTE: Inline connection resolution logic was replaced by .ddbs_resolve_conn()
    # helper (defined in db_utils_not_exported.R) to maintain consistency with ddbs_join
    # and other two-input spatial functions. See tests/testthat/test-resolve_connections.R
    # for regression tests covering cross-connection scenarios.
    target_conn <- resolve_res$conn
    x           <- resolve_res$x
    y           <- resolve_res$y
    
    ## 1.4. register cleanup of the connection
    if (any(is.null(conn_x), is.null(conn_y))) {
        on.exit(resolve_res$cleanup(), add = TRUE)   
    }
    
    ## 1.5. Get query list of table names
    x_list <- .ddbs_get_query_list(x, target_conn)
    on.exit(x_list$cleanup(), add = TRUE)
    y_list <- .ddbs_get_query_list(y, target_conn)
    on.exit(y_list$cleanup(), add = TRUE)
    
    ## 1.6. Validate the CRS of x and y
    validate_xy_crs(
        crs_x = crs_x,
        crs_y = crs_y,
        conn = target_conn,
        x_list = x_list,
        y_list = y_list
    )

    
    # 2. Prepare the query

    ## 2.1. Get names of geometry columns (use saved sf_col_x/y from before transformation)
    x_geom <- sf_col_x %||% .ddbs_get_geom_name(target_conn, x_list$query_name)
    y_geom <- sf_col_y %||% .ddbs_get_geom_name(target_conn, y_list$query_name)
    .ddbs_assert_geometry_column(x_geom, x_list)
    .ddbs_assert_geometry_column(y_geom, y_list)

    ## 2.2. Build predicate clause
    st_function <- glue::glue("v1.{.ddbs_sql_ident(x_geom)}")

    st_predicate <- generate_predicate_clause(
        predicate = sel_pred,
        conn      = target_conn,
        x_list    = x_list,
        y_list    = y_list,
        x_geom    = x_geom,
        y_geom    = y_geom,
        distance  = distance,
        crs_x     = crs_x
    )

    ## 2.3. Build the base query. The predicate is a JOIN condition so DuckDB
    ## can use its spatial join (a WHERE EXISTS subquery is planned as a cross
    ## product). The IN list keeps each row of x at most once (one-to-many
    ## matches), keeps genuine duplicates of x, and preserves the original row
    ## order (#156). The row ids are materialized once, so both references to
    ## v1 share the same numbering.
    ## The bounding-box pre-filter (see bbox_prefilter_sql()) lets DuckDB skip
    ## the row groups of x that are far from y, e.g. in Hilbert-sorted data.
    prefilter <- bbox_prefilter_sql(target_conn, sel_pred, x_geom, y_list, y_geom)
    base.query <- glue::glue("
        WITH v1 AS MATERIALIZED (SELECT *, row_number() OVER () AS ddbs_rid_x FROM {x_list$query_name}{prefilter})
        SELECT
            v1.* EXCLUDE (ddbs_rid_x) REPLACE({.ddbs_sql_geom(st_function, name, crs_x, mode)} AS {.ddbs_sql_ident(x_geom)})
        FROM v1
        WHERE v1.ddbs_rid_x IN (
            SELECT v1.ddbs_rid_x FROM v1 JOIN {y_list$query_name} v2 ON {st_predicate}
        )
        ORDER BY v1.ddbs_rid_x
    ")


    # 3. Table creation if name is provided, or 
    # create duckspatial_df or sf object if name is NULL
    if (!is.null(name)) {
        .ddbs_create_table(
            conn      = target_conn,
            name      = name,
            query     = base.query,
            overwrite = overwrite,
            quiet     = quiet
        )
    } else {
        .ddbs_handle_query(
            query  = base.query,
            conn   = target_conn,
            mode   = mode,
            crs    = crs_x,
            x_geom = x_geom
        )
    }

}



#' Bounding-box pre-filter for ddbs_filter()
#'
#' Builds a `WHERE` clause that keeps only the rows of `x` whose bounding box
#' intersects the extent of `y`, using a constant envelope. DuckDB can check a
#' constant `ST_Intersects_Extent()` against row-group statistics, even
#' through views, so row groups far from `y` are never read. In DuckDB 2.0.1 an
#' `ST_Intersects()` behind a view (as in every duckspatial_df) cannot.
#'
#' @param conn DuckDB connection.
#' @param predicate DuckDB predicate function, from `get_st_predicate()`.
#' @param x_geom,y_geom Geometry column names of `x` and `y`.
#' @param y_list Query list of `y`, from `.ddbs_get_query_list()`.
#' @returns A string starting with `" WHERE "`, or `""` when no pre-filter
#'   applies: for `ST_Disjoint` and `ST_DWithin` (a match need not intersect
#'   the extent of `y`), or when `y` has no non-empty geometry.
#' @keywords internal
#' @noRd
bbox_prefilter_sql <- function(conn, predicate, x_geom, y_list, y_geom) {
    if (predicate %in% c("ST_Disjoint", "ST_DWithin")) return("")
    ext <- tryCatch(
        DBI::dbGetQuery(conn, glue::glue("
            SELECT ST_XMin(e) AS xmin, ST_YMin(e) AS ymin, ST_XMax(e) AS xmax, ST_YMax(e) AS ymax
            FROM (SELECT ST_Extent_Agg({.ddbs_sql_ident(y_geom)}) AS e FROM {y_list$query_name})
        ")),
        error = function(e) NULL
    )
    if (is.null(ext) || nrow(ext) != 1 || anyNA(ext) || !all(is.finite(unlist(ext)))) return("")
    coords <- paste(sprintf("%.17g", unlist(ext[1, c("xmin", "ymin", "xmax", "ymax")])), collapse = ", ")
    glue::glue(" WHERE ST_Intersects_Extent({.ddbs_sql_ident(x_geom)}, ST_MakeEnvelope({coords}))")
}
