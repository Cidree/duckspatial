#' Geometry binary operations
#'
#' Perform geometric set operations between two sets of geometries.
#'
#' @details
#' These functions perform different geometric set operations:
#' \describe{
#'   \item{`ddbs_intersection`}{Returns the geometric intersection of two sets
#'   of geometries, producing the area, line, or point shared by both.}
#'   \item{`ddbs_crop`}{Returns the geometric intersection of two sets of
#'   geometries, using the bounding box of `y`, rather than its original geometry}
#'   \item{`ddbs_difference`}{Returns the portion of the first geometry that
#'   does not overlap with the second geometry. The result has one row per
#'   pair of `x` and `y` features; pairs whose difference is empty are dropped.}
#'   \item{`ddbs_sym_difference`}{Returns the portions of both geometries
#'   that do not overlap with each other. Equivalent to
#'   `(A - B) UNION (B - A)`.}
#'   \item{`ddbs_shortest_line`}{Returns a LINESTRING connecting the closest
#'   points between each pair of geometries from \code{x} and \code{y}. Performs
#'   a cross join (all combinations), so the output contains columns from both
#'   \code{x} and \code{y} (excluding \code{y}'s geometry column). For each pair
#'   the line has the same length as \code{ST_Distance}.}
#' }
#'
#' @template x
#' @template y
#' @template conn_null
#' @template conn_x_conn_y
#' @template name
#' @template mode
#' @template overwrite
#' @template quiet
#'
#' @template returns_mode
#'
#' @examples
#' \dontrun{
#' library(duckspatial)
#' library(sf)
#'
#' # Create two overlapping polygons for testing
#' poly1 <- st_polygon(list(matrix(c(
#'   0, 0,
#'   4, 0,
#'   4, 4,
#'   0, 4,
#'   0, 0
#' ), ncol = 2, byrow = TRUE)))
#'
#' poly2 <- st_polygon(list(matrix(c(
#'   2, 2,
#'   6, 2,
#'   6, 6,
#'   2, 6,
#'   2, 2
#' ), ncol = 2, byrow = TRUE)))
#'
#' x <- st_sf(id = 1, geometry = st_sfc(poly1), crs = 4326)
#' y <- st_sf(id = 2, geometry = st_sfc(poly2), crs = 4326)
#'
#' # Visualize the input polygons
#' plot(st_geometry(x), col = "lightblue", main = "Input Polygons")
#' plot(st_geometry(y), col = "lightcoral", add = TRUE, alpha = 0.5)
#'
#' # Intersection: only the overlapping area (2,2 to 4,4)
#' result_intersect <- ddbs_intersection(x, y)
#' plot(st_geometry(result_intersect), col = "purple", 
#'      main = "Intersection")
#'
#' # Difference: part of x not in y (L-shaped area)
#' result_diff <- ddbs_difference(x, y)
#' plot(st_geometry(result_diff), col = "lightblue", 
#'      main = "Difference (x - y)")
#'
#' # Symmetric Difference: parts of both that don't overlap
#' result_symdiff <- ddbs_sym_difference(x, y)
#' plot(st_geometry(result_symdiff), col = "orange", 
#'      main = "Symmetric Difference")
#'
#' # Using with database connection
#' conn <- ddbs_create_conn(dbdir = "memory")
#' 
#' ddbs_write_vector(conn, x, "poly_x")
#' ddbs_write_vector(conn, y, "poly_y")
#'
#' # Perform operations with connection
#' ddbs_intersection("poly_x", "poly_y", conn)
#' ddbs_difference("poly_x", "poly_y", conn)
#' ddbs_sym_difference("poly_x", "poly_y", conn)
#'
#' # Save results to database table
#' ddbs_difference("poly_x", "poly_y", conn, name = "diff_result")
#' }
#'
#' @name ddbs_binary_funs
#' @rdname ddbs_binary_funs
#' @aliases ddbs_intersection ddbs_difference ddbs_sym_difference ddbs_crop ddbs_shortest_line
NULL





#' @rdname ddbs_binary_funs
#' @export
ddbs_intersection <- function(
    x,
    y,
    conn = NULL,
    conn_x = NULL,
    conn_y = NULL,
    name = NULL,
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

    ## 2.2. Build the base query
    st_function <- glue::glue("ST_Intersection(v1.{.ddbs_sql_ident(x_geom)}, v2.{.ddbs_sql_ident(y_geom)})")
    base.query <- glue::glue("
        SELECT 
            v1.* REPLACE({.ddbs_sql_geom(st_function, name, crs_x, mode)} AS {.ddbs_sql_ident(x_geom)})
        FROM 
            {x_list$query_name} v1,
            {y_list$query_name} v2
        WHERE 
            ST_Intersects(v2.{.ddbs_sql_ident(y_geom)}, v1.{.ddbs_sql_ident(x_geom)});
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






#' @rdname ddbs_binary_funs
#' @export
ddbs_difference <- function(
    x,
    y,
    conn = NULL,
    conn_x = NULL,
    conn_y = NULL,
    name = NULL,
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

    ## 2.2. Build base query
    st_function <- glue::glue("{.ddbs_sql_ident(x_geom)}")
    base.query <- glue::glue("
        WITH diff_geom AS (
            SELECT 
                v1.* REPLACE (
                    ST_Difference(
                        ST_MakeValid(v1.{.ddbs_sql_ident(x_geom)}),
                        ST_MakeValid(v2.{.ddbs_sql_ident(y_geom)})
                    ) AS {.ddbs_sql_ident(x_geom)}
                )
            FROM 
                {x_list$query_name} v1, 
                {y_list$query_name} v2
            WHERE NOT ST_IsEmpty(
                ST_Difference(
                    ST_MakeValid(v1.{.ddbs_sql_ident(x_geom)}),
                    ST_MakeValid(v2.{.ddbs_sql_ident(y_geom)})
                )
            )
        )
        SELECT 
            * REPLACE ({.ddbs_sql_geom(st_function, name, crs_x, mode)} AS {.ddbs_sql_ident(x_geom)})
        FROM diff_geom;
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





#' @rdname ddbs_binary_funs
#' @export
ddbs_sym_difference <- function(
    x,
    y,
    conn = NULL,
    conn_x = NULL,
    conn_y = NULL,
    name = NULL,
    mode = NULL,
    overwrite = FALSE,
    quiet = FALSE) {
    

    # 0. Handle errors
    .ddbs_assert_xy(x, "x")
    .ddbs_assert_xy(y, "y")
    .ddbs_assert_name(name)
    .ddbs_assert_mode(mode)
    .ddbs_assert_logic(overwrite, "overwrite")
    .ddbs_assert_logic(quiet, "quiet")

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

    ## 2.2. Build the base query
    st_function <- glue::glue("{.ddbs_sql_ident(x_geom)}")
    base.query <- glue::glue("
        WITH symdiff_geom AS (
            SELECT 
                v1.* REPLACE (
                    ST_Union(
                        ST_Difference(
                            ST_MakeValid(v1.{.ddbs_sql_ident(x_geom)}),
                            ST_MakeValid(v2.{.ddbs_sql_ident(y_geom)})
                        ),
                        ST_Difference(
                            ST_MakeValid(v2.{.ddbs_sql_ident(y_geom)}),
                            ST_MakeValid(v1.{.ddbs_sql_ident(x_geom)})
                        )
                    ) AS {.ddbs_sql_ident(x_geom)}
                ),
                v2.* EXCLUDE ({.ddbs_sql_ident(y_geom)})
            FROM 
                {x_list$query_name} v1, 
                {y_list$query_name} v2
            WHERE NOT ST_IsEmpty(
                ST_Union(
                    ST_Difference(
                        ST_MakeValid(v1.{.ddbs_sql_ident(x_geom)}),
                        ST_MakeValid(v2.{.ddbs_sql_ident(y_geom)})
                    ),
                    ST_Difference(
                        ST_MakeValid(v2.{.ddbs_sql_ident(y_geom)}),
                        ST_MakeValid(v1.{.ddbs_sql_ident(x_geom)})
                    )
                )
            )
        )
        SELECT 
            * REPLACE ({.ddbs_sql_geom(st_function, name, crs_x, mode)} AS {.ddbs_sql_ident(x_geom)})
        FROM symdiff_geom;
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



#' @rdname ddbs_binary_funs
#' @export
ddbs_crop <- function(
    x,
    y,
    conn = NULL,
    conn_x = NULL,
    conn_y = NULL,
    name = NULL,
    mode = NULL,
    overwrite = FALSE,
    quiet = FALSE) {

    ## When we crop we use the intersection of the envelope of y
    ## a table name in `y` needs its connection
    y <- if (is.character(y)) ddbs_envelope(y, conn = conn_y %||% conn) else ddbs_envelope(y)


    ddbs_intersection(
        x = x,
        y = y,
        conn = conn,
        conn_x = conn_x,
        conn_y = conn_y,
        name = name,
        mode = mode,
        overwrite = overwrite,
        quiet = quiet
    )

}




#' @rdname ddbs_binary_funs
#' @export
#'
#' @examples
#' \dontrun{
#' library(duckspatial)
#' library(sf)
#'
#' # Two separate point clouds in a projected CRS
#' origins <- st_as_sf(
#'   data.frame(id = 1:3, x = c(0, 5, 10), y = c(0, 0, 0)),
#'   coords = c("x", "y"), crs = "EPSG:3857"
#' )
#' targets <- st_as_sf(
#'   data.frame(id = 1:3, x = c(0, 5, 10), y = c(3, 4, 5)),
#'   coords = c("x", "y"), crs = "EPSG:3857"
#' )
#'
#' # Returns LINESTRING geometries connecting the closest points
#' ddbs_shortest_line(origins, targets)
#' ddbs_shortest_line(origins, targets, mode = "sf")
#'
#' # Works with any geometry type
#' ddbs_shortest_line(origins, argentina_ddbs)
#' }
ddbs_shortest_line <- function(
    x,
    y,
    conn = NULL,
    conn_x = NULL,
    conn_y = NULL,
    name = NULL,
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


    # 1. Prepare inputs

    ## 1.1. Resolve conn_x/conn_y defaults from 'conn' for character inputs
    if (is.null(conn_x) && !is.null(conn) && is.character(x)) conn_x <- conn
    if (is.null(conn_y) && !is.null(conn) && is.character(y)) conn_y <- conn

    ## 1.2. Normalize inputs
    x <- .ddbs_normalize_input(x, conn_x)
    y <- .ddbs_normalize_input(y, conn_y)

    ## 1.3. Pre-extract attributes
    crs_x    <- ddbs_crs(x, conn_x)
    crs_y    <- ddbs_crs(y, conn_y)
    sf_col_x <- attr(x, "sf_column")
    sf_col_y <- attr(y, "sf_column")
    mode     <- .ddbs_get_mode(mode, name)

    ## 1.4. Resolve spatial connections and handle imports
    resolve_res <- .ddbs_resolve_conn(x, y, conn, conn_x, conn_y, quiet = quiet)
    target_conn <- resolve_res$conn
    x           <- resolve_res$x
    y           <- resolve_res$y

    if (any(is.null(conn_x), is.null(conn_y))) {
        on.exit(resolve_res$cleanup(), add = TRUE)
    }

    ## 1.5. Get query lists
    x_list <- .ddbs_get_query_list(x, target_conn)
    on.exit(x_list$cleanup(), add = TRUE)
    y_list <- .ddbs_get_query_list(y, target_conn)
    on.exit(y_list$cleanup(), add = TRUE)

    ## 1.6. Validate CRS
    validate_xy_crs(
        crs_x  = crs_x,
        crs_y  = crs_y,
        conn   = target_conn,
        x_list = x_list,
        y_list = y_list
    )


    # 2. Prepare the query

    ## 2.1. Get geometry column names
    x_geom <- sf_col_x %||% .ddbs_get_geom_name(target_conn, x_list$query_name)
    y_geom <- sf_col_y %||% .ddbs_get_geom_name(target_conn, y_list$query_name)
    .ddbs_assert_geometry_column(x_geom, x_list)
    .ddbs_assert_geometry_column(y_geom, y_list)

    ## 2.2. Build the base query (cross join, no filter)
    ## y's non-geometry columns are included so the user knows which y each row was paired with.
    st_function <- glue::glue("ST_ShortestLine(v1.{.ddbs_sql_ident(x_geom)}, v2.{.ddbs_sql_ident(y_geom)})")
    base.query <- glue::glue("
        SELECT
            v1.* REPLACE({.ddbs_sql_geom(st_function, name, crs_x, mode)} AS {.ddbs_sql_ident(x_geom)}),
            v2.* EXCLUDE ({.ddbs_sql_ident(y_geom)})
        FROM
            {x_list$query_name} v1,
            {y_list$query_name} v2
    ")


    # 3. Return result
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
