
#' Calculate geometric measurements
#'
#' Compute area, length, perimeter, or distance of geometries with automatic
#' method selection based on the coordinate reference system (CRS).
#'
#' @name ddbs_measure_funs
#' @rdname ddbs_measure_funs
#' @aliases ddbs_area ddbs_length ddbs_perimeter ddbs_distance ddbs_azimuth
#'
#' @param x Input geometry (sf object, duckspatial_df, or table name in DuckDB)
#' @param y Second input geometry for distance and azimuth calculations (sf object, duckspatial_df, or table name)
#' @param dist_type Character. Distance type to be calculated. By default it uses
#'   the best option for the input CRS (see details).
#' @param unit Character. Output unit for \code{ddbs_azimuth}: \code{"radians"}
#'   (default) or \code{"degrees"}.
#' @template conn_null
#' @template conn_x_conn_y
#' @template name
#' @param id_x Character; optional name of the column in `x` whose values will
#' be used to name the list elements. If `NULL`, integer row numbers of `x` are used.
#' @param id_y Character; optional name of the column in `y` whose values will
#' replace the integer indices returned in each element of the list.
#' @template new_column
#' @template mode
#' @template overwrite
#' @template quiet
#'
#' @returns 
#' For \code{ddbs_area}, \code{ddbs_length}, and \code{ddbs_perimeter}:
#' \itemize{
#'   \item \code{mode = "duckspatial"} (default): A \code{duckspatial_df} (lazy spatial data frame) backed by dbplyr/DuckDB.
#'   \item \code{mode = "sf"}: An eagerly collected vector in R memory.
#'   \item When \code{name} is provided: writes the table in the DuckDB connection and returns \code{TRUE} (invisibly).
#' }
#' 
#' For \code{ddbs_distance}: A \code{units} matrix with dimensions nrow(x), nrow(y)
#' when \code{mode = "sf"}, or a lazy \code{tbl_duckdb_connection} otherwise.
#' When \code{name} is provided, the result is written as a table in the
#' DuckDB connection and \code{TRUE} is returned (invisibly).
#'
#' Results are in metres (square metres for area) for geographic (lon/lat) CRSs,
#' and in the CRS units for projected CRSs (e.g. \code{[US_survey_foot^2]} for
#' EPSG:2264), as in \code{sf}. Inputs without a CRS raise an error; set one
#' with \code{\link{ddbs_set_crs}}.
#'
#' For \code{ddbs_azimuth}: A numeric matrix of azimuth values (in the specified \code{unit})
#' with dimensions nrow(x) by nrow(y) when \code{mode = "sf"}, or a lazy
#' \code{tbl_duckdb_connection} with columns named after \code{id_x} and \code{id_y}, and \code{azimuth} otherwise.
#' Both inputs must contain only POINT geometries.
#' When \code{name} is provided, the result is written as a table in the
#' DuckDB connection and \code{TRUE} is returned (invisibly).
#'
#' @details
#' These functions automatically select the appropriate calculation method based on the input CRS:
#'
#' \strong{For geographic (lon/lat) CRSs, e.g. EPSG:4326:}
#' \itemize{
#'   \item Uses \code{ST_*_Spheroid} functions (e.g., \code{ST_Area_Spheroid}, \code{ST_Length_Spheroid})
#'   \item Leverages GeographicLib library for ellipsoidal earth model calculations
#'     on the WGS84 ellipsoid (a warning is raised for other datums)
#'   \item Highly accurate but slower than planar calculations
#'   \item For \code{ddbs_distance}: defaults to \code{"haversine"} for EPSG:4326 and
#'     to \code{"spheroid"} otherwise. Only POINT geometries are supported;
#'     transform other geometries to a projected CRS first
#' }
#'
#' \strong{For projected CRS (e.g., UTM, Web Mercator, State Plane):}
#' \itemize{
#'   \item Uses planar \code{ST_*} functions (e.g., \code{ST_Area}, \code{ST_Length})
#'   \item Faster performance, with results in the CRS units (e.g. metres, or US
#'     survey feet for EPSG:2264)
#'   \item For \code{ddbs_distance}: defaults to \code{"planar"}
#' }
#'
#' \strong{\code{ddbs_azimuth}} always uses the planar \code{ST_Azimuth}. On a
#' geographic CRS it is computed on raw longitude/latitude values (not a
#' geodesic bearing), so transform to a projected CRS first.
#'
#' \strong{Inside \code{dplyr::mutate()}:} \code{ddbs_area()}, \code{ddbs_length()}
#' and \code{ddbs_perimeter()} run as DuckDB macros, which use the spheroid only
#' when the geometry's CRS is \code{EPSG:4326}. Other geographic CRSs (e.g.
#' EPSG:4267, or WGS84 stored as OGC:CRS84) return planar results in degrees;
#' transform them to \code{EPSG:4326} or a projected CRS first.
#'
#' \strong{Distance calculation methods} (\code{dist_type} argument):
#' \itemize{
#'   \item \code{NULL} (default): Automatically selects best method for input CRS
#'   \item \code{"planar"}: Planar distance (for projected CRS)
#'   \item \code{"geos"}: Planar distance using GEOS library (for projected CRS)
#'   \item \code{"haversine"}: Great circle distance (requires EPSG:4326 and POINT geometries)
#'   \item \code{"spheroid"}: Ellipsoidal model using GeographicLib (most accurate, slowest)
#' }
#'
#' \strong{Distance type requirements:}
#' \itemize{
#'   \item \code{"planar"} and \code{"geos"}: Require projected coordinates (not degrees)
#'   \item \code{"haversine"} and \code{"spheroid"}: Require POINT geometries and EPSG:4326
#' }
#'
#' @section Performance:
#' Speed comparison (fastest to slowest):
#' \enumerate{
#'   \item Planar calculations on projected CRS
#'   \item Haversine (spherical approximation)
#'   \item Spheroid functions (ellipsoidal model)
#' }
#'
#' @references \url{https://geographiclib.sourceforge.io/}
#'
#' @examples
#' \dontrun{
#' library(duckspatial)
#' library(dplyr)
#' 
#' # Create a DuckDB connection
#' conn <- ddbs_create_conn(dbdir = "memory")
#' 
#' # ===== AREA CALCULATIONS =====
#' 
#' # Load polygon data
#' countries_ddbs <- ddbs_open_dataset(
#'   system.file("spatial/countries.geojson", package = "duckspatial")
#' ) |>
#'   ddbs_transform("EPSG:3857") |> 
#'   filter(NAME_ENGL != "Antarctica")
#' 
#' # Store in DuckDB
#' ddbs_write_table(conn, countries_ddbs, "countries")
#' 
#' # Calculate area (adds a new column - area by default)
#' ddbs_area("countries", conn)
#' 
#' # Calculate area with custom column name
#' ddbs_area("countries", conn, new_column = "area_sqm")
#' 
#' # Create new table with area calculations
#' ddbs_area("countries", conn, name = "countries_with_area", new_column = "area_sqm")
#' 
#' # Calculate area from sf object directly
#' ddbs_area(countries_ddbs)
#' 
#' # Calculate area using dplyr syntax
#' countries_ddbs |> 
#'   mutate(area = ddbs_area(geom))
#' 
#' # Calculate total area 
#' countries_ddbs |> 
#'   mutate(area = ddbs_area(geom)) |> 
#'   summarise(
#'     area = sum(area),
#'     geom = ddbs_union(geom)
#'   )
#' 
#' # ===== LENGTH CALCULATIONS =====
#' 
#' # Load line data
#' rivers_ddbs <- sf::read_sf(
#'   system.file("spatial/rivers.geojson", package = "duckspatial")
#' ) |> 
#'   as_duckspatial_df()
#' 
#' # Store in DuckDB
#' ddbs_write_table(conn, rivers_ddbs, "rivers")
#' 
#' # Calculate length (add a new column - length by default)
#' ddbs_length("rivers", conn)
#' 
#' # Calculate length with custom column name
#' ddbs_length(rivers_ddbs, new_column = "length_meters")
#' 
#' # Calculate length by river name
#' rivers_ddbs |> 
#'   ddbs_union_agg("RIVER_NAME") |> 
#'   ddbs_length()
#' 
#' # Add length within dplyr
#' rivers_ddbs |> 
#'   mutate(length = ddbs_length(geometry))
#' 
#' 
#' # ===== PERIMETER CALCULATIONS =====
#' 
#' # Calculate perimeter (returns sf object with perimeter column)
#' ddbs_perimeter(countries_ddbs)
#' 
#' # Calculate perimeter within dplyr
#' countries_ddbs |> 
#'   mutate(perim = ddbs_perimeter(geom))
#' 
#' 
#' # ===== DISTANCE CALCULATIONS =====
#' 
#' # Create sample points in EPSG:4326
#' n <- 10
#' points_sf <- data.frame(
#'   id = 1:n,
#'   x = runif(n, min = -180, max = 180),
#'   y = runif(n, min = -90, max = 90)
#' ) |>
#'   ddbs_as_spatial(coords = c("x", "y"), crs = "EPSG:4326")
#' 
#' # Option 1: Using sf objects (auto-selects haversine for EPSG:4326 points)
#' dist_matrix <- ddbs_distance(x = points_sf, y = points_sf)
#' head(dist_matrix)
#' 
#' # Option 2: Explicitly specify distance type
#' dist_matrix_harv <- ddbs_distance(
#'   x = points_sf,
#'   y = points_sf,
#'   dist_type = "haversine"
#' )
#' 
#' # Option 3: Using DuckDB tables
#' ddbs_write_table(conn, points_sf, "points", overwrite = TRUE)
#' dist_matrix_sph <- ddbs_distance(
#'   conn = conn,
#'   x = "points",
#'   y = "points",
#'   dist_type = "spheroid"  # Most accurate for geographic coordinates
#' )
#' head(dist_matrix_sph)
#' 
#' # Close connection
#' ddbs_stop_conn(conn)
#' }
NULL





#' @rdname ddbs_measure_funs
#' @export
ddbs_area <- function(
  x,
  new_column = "area",
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE) {
    
  template_measure(
    x = x,
    new_column = new_column,
    conn = conn,
    name = name,
    mode = mode,
    overwrite = overwrite,
    quiet = quiet,
    fun = "ST_Area"
  )
}





#' @rdname ddbs_measure_funs
#' @export
ddbs_length <- function(
  x,
  new_column = "length",
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE) {
  
  template_measure(
    x = x,
    new_column = new_column,
    conn = conn,
    name = name,
    mode = mode,
    overwrite = overwrite,
    quiet = quiet,
    fun = "ST_Length"
  )
}





#' @rdname ddbs_measure_funs
#' @export
ddbs_perimeter <- function(
  x,
  new_column = "perimeter",
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE) {
    
  template_measure(
    x = x,
    new_column = new_column,
    conn = conn,
    name = name,
    mode = mode,
    overwrite = overwrite,
    quiet = quiet,
    fun = "ST_Perimeter"
  )
}





#' @rdname ddbs_measure_funs
#' @export
ddbs_distance <- function(
  x,
  y,
  dist_type = NULL,
  conn = NULL,
  conn_x = NULL,
  conn_y = NULL,
  id_x = NULL,
  id_y = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE) {

  # 0. Handle errors
  .ddbs_assert_xy(x, "x")
  .ddbs_assert_xy(y, "y")
  .ddbs_assert_name(id_x, "id_x")
  .ddbs_assert_name(id_y, "id_y")
  .ddbs_assert_name(dist_type, "dist_type")
  .ddbs_assert_name(name)
  .ddbs_assert_mode(mode)
  .ddbs_assert_logic(overwrite, "overwrite")
  .ddbs_assert_logic(quiet, "quiet")


  # 1. Manage connection to DB

  ## 1.1. Pre-extract attributes (CRS and geometry column name)
  ## this step should be before .ddbs_normalize_input()
  crs_x <- if (is.null(conn_x)) ddbs_crs(x, conn) else ddbs_crs(x, conn_x)
  crs_y <- if (is.null(conn_y)) ddbs_crs(y, conn) else ddbs_crs(y, conn_y)
  sf_col_x <- attr(x, "sf_column")
  sf_col_y <- attr(y, "sf_column")

  ## 1.2. Resolve conn_x/conn_y defaults from 'conn' for character inputs
  if (is.null(conn_x) && !is.null(conn) && is.character(x)) conn_x <- conn
  if (is.null(conn_y) && !is.null(conn) && is.character(y)) conn_y <- conn

  ## 1.3. Normalize inputs: coerce tbl_duckdb_connection to duckspatial_df, 
  ## validate character table names
  x <- .ddbs_normalize_input(x, conn_x)
  y <- .ddbs_normalize_input(y, conn_y)

  ## 1.4. Get mode - If it's NULL, it will use the duckspatial.mode option
  mode <- .ddbs_get_mode(mode, name)


  # 2. Manage connection to DB

  ## 2.1. Resolve connections and handle imports
  resolve_conn <- .ddbs_resolve_conn(x, y, conn, conn_x, conn_y, quiet = quiet)
  target_conn  <- resolve_conn$conn
  x            <- resolve_conn$x
  y            <- resolve_conn$y
  ## register cleanup of the connection
  on.exit(resolve_conn$cleanup(), add = TRUE)

  ## 2.2. Get query list of table names
  x_list <- .ddbs_get_query_list(x, target_conn)
  on.exit(x_list$cleanup(), add = TRUE)
  y_list <- .ddbs_get_query_list(y, target_conn)
  on.exit(y_list$cleanup(), add = TRUE)
  
  ## check if id column name exists in x or y
  assert_predicate_id(id_x, target_conn, x_list$query_name)
  assert_predicate_id(id_y, target_conn, y_list$query_name)

  ## 2.3. CRS already extracted at start of function
  if (!is.null(crs_x) && !is.null(crs_y)) {
    if (!.ddbs_crs_equal(crs_x, crs_y)) {
      cli::cli_abort("The Coordinates Reference System of {.arg x} and {.arg y} is different.")
    }
  } else {
    assert_crs(target_conn, x_list$query_name, y_list$query_name)
  }

  ## 2.4. Get crs info and geom type for next checks
  crs_info <- crs_measure_info(crs_x)
  geom_type_x <- as.character(ddbs_geometry_type(x, conn = target_conn, by_feature = FALSE))
  geom_type_y <- as.character(ddbs_geometry_type(y, conn = target_conn, by_feature = FALSE))

  ## 2.4. Get the right distance type if user uses the default
  if (is.null(dist_type)) {
    if (crs_info$geographic) {
      ## Geographic CRS only supports haversine/spheroid, which need POINTs
      if (!all(c(geom_type_x, geom_type_y) == "POINT")) {
        cli::cli_abort(c(
          "Distances between non-POINT geometries are not supported in a geographic (lon/lat) CRS.",
          "i" = "Transform the inputs to a projected CRS with {.fn ddbs_transform}."
        ))
      }
      ## Default to haversine if it's EPSG:4326, spheroid otherwise
      dist_type <- if (crs_x$input == "EPSG:4326") "haversine" else "spheroid"
    } else {
      ## Otherwise, default to planar
      dist_type <- "planar"
    }
    ddbs_inform("Using {.arg dist_type = {.val {dist_type}}} by default.", quiet = quiet)
  }

  ## 2.5. Warnings/Errors for wrong election of dist_type
  ## Error: using an invalid distance type
  valid_types <- c("planar", "haversine", "geos", "spheroid")
  if (!dist_type %in% valid_types) {
      cli::cli_abort("{.arg dist_type} must be one of {.or {.val {valid_types}}}, not {.val {dist_type}}.")
  }

  ## Error: Using planar/geos on geographic coordinates
  if (crs_info$geographic && dist_type %in% c("planar", "geos")) {
      cli::cli_abort(
          "When using {.arg dist_type = {.val {dist_type}}}, inputs must be in projected coordinates (e.g., UTM), not geographic (degrees)."
      )
  }

  ## Error: haversine/spheroid require POINT geometries
  if (dist_type %in% c("haversine", "spheroid") && !all(c(geom_type_x, geom_type_y) == "POINT")) {
      cli::cli_abort(
          "When using {.arg dist_type = {.val {dist_type}}}, inputs must be POINT geometries."
      )
  }

  ## Error: Using haversine/spheroid on projected coordinates
  if (!crs_info$geographic && dist_type %in% c("haversine", "spheroid")) {
      cli::cli_abort(
          "When using {.arg dist_type = {.val {dist_type}}}, inputs must be in {.val EPSG:4326} coordinates, not projected coordinates."
      )
  }

  ## Warning: Geographic CRS but not WGS84 (spheroid/haversine might be less accurate)
  if (crs_info$geographic && dist_type %in% c("haversine", "spheroid") && !.ddbs_crs_equal(crs_x, 4326)) {
      cli::cli_warn(
          "Inputs are in {.val {crs_x$input}}, not {.val EPSG:4326}. Distance calculations may be less accurate. Consider transforming to {.val EPSG:4326} or a projected CRS."
      )
  }


  # 3. Prepare parameters for the query

  ## 3.1. Get names of geometry columns (use saved sf_col_x from before transformation)
  x_geom <- sf_col_x %||% .ddbs_get_geom_name(target_conn, x_list$query_name)
  y_geom <- sf_col_y %||% .ddbs_get_geom_name(target_conn, y_list$query_name)
  .ddbs_assert_geometry_column(x_geom, x_list)
  .ddbs_assert_geometry_column(y_geom, y_list)

  ## 3.2. Select the right DuckD's function
  st_distance_fun <- switch(
    dist_type,
    "planar"    = "ST_Distance",
    "geos"      = "ST_Distance_GEOS",
    "haversine" = "ST_Distance_Sphere",
    "spheroid"  = "ST_Distance_Spheroid"
  )

  ## 3.3. Select the right coordinates order
  # st_distance_fun <- glue::glue("{st_distance_fun}(x.{.ddbs_sql_ident(x_geom)}, y.{.ddbs_sql_ident(y_geom)})")
  if (dist_type %in% c("haversine", "spheroid")) {
    # Spheroid/sphere functions expect [lon, lat] (`geometry_always_xy = true`, set in ddbs_load())
    st_distance_fun <- glue::glue(
      "{st_distance_fun}(
        ST_Point(ST_X(x.{.ddbs_sql_ident(x_geom)}), ST_Y(x.{.ddbs_sql_ident(x_geom)})),
        ST_Point(ST_X(y.{.ddbs_sql_ident(y_geom)}), ST_Y(y.{.ddbs_sql_ident(y_geom)}))
      )"
    )
  } else {
    st_distance_fun <- glue::glue("{st_distance_fun}(x.{.ddbs_sql_ident(x_geom)}, y.{.ddbs_sql_ident(y_geom)})")
  }
  
  ## 3.2. Create query and get results based on mode
  if (mode == "sf") {

    ## Get number of rows
    nrowx <- get_nrow(target_conn, x_list$query_name)
    nrowy <- get_nrow(target_conn, y_list$query_name)
    nrowx_sql <- format(nrowx, scientific = FALSE)
    ## a 4-byte cell index halves its memory when the matrix fits in an integer index
    cell_type <- if (nrowx * nrowy <= .Machine$integer.max) "INTEGER" else "DOUBLE"

    ## Create the query. Each pair returns its cell index in the (column-major)
    ## result matrix, so the n x m rows don't need to be sorted
    tmp.query <- glue::glue("
      SELECT
        CAST((y.ddbs_rid_y - 1) * {nrowx_sql} + x.ddbs_rid_x AS {cell_type}) AS ddbs_cell,
        {st_distance_fun} AS distance
      FROM (SELECT *, row_number() OVER () AS ddbs_rid_x FROM {x_list$query_name}) x
      CROSS JOIN (SELECT *, row_number() OVER () AS ddbs_rid_y FROM {y_list$query_name}) y
    ")

    ## Retrieve results and fill the matrix
    data_tbl <- DBI::dbGetQuery(target_conn, tmp.query)
    dist_mat <- matrix(NA_real_, nrow = nrowx, ncol = nrowy)
    dist_mat[data_tbl[["ddbs_cell"]]] <- data_tbl[["distance"]]

    ## Set units and return the resulting matrix
    if (!is.null(crs_info$units)) {
      dist_mat <- units::set_units(dist_mat, crs_info$units, mode = "standard")
    }
    return(dist_mat)

  } else {

    ## Subqueries for generating row ids
    x_id_expr <- if (is.null(id_x)) "row_number() OVER () AS id_x" else glue::glue("{.ddbs_sql_ident(id_x)} AS id_x")
    y_id_expr <- if (is.null(id_y)) "row_number() OVER () AS id_y" else glue::glue("{.ddbs_sql_ident(id_y)} AS id_y")

    ## Generate the query
    base.query <- glue::glue("
        SELECT
            x.id_x,
            y.id_y,
            {st_distance_fun} AS distance
        FROM (SELECT {x_id_expr}, * FROM {x_list$query_name}) x
        CROSS JOIN (SELECT {y_id_expr}, * FROM {y_list$query_name}) y
    ")

    ## Write to `name` if provided; otherwise, create a temporary table and
    ## return a pointer to it
    return(write_or_temp_table(target_conn, base.query, name, overwrite, quiet))


  }

}




#' @rdname ddbs_measure_funs
#' @param unit Character. Output unit: \code{"radians"} (default) or \code{"degrees"}.
#' @export
#'
#' @examples
#' \dontrun{
#' library(duckspatial)
#'
#' # Create two sets of points in a projected CRS
#' origins <- sf::st_as_sf(
#'   data.frame(id = 1:2, x = c(0, 0), y = c(0, 0)),
#'   coords = c("x", "y"), crs = "EPSG:3857"
#' )
#' destinations <- sf::st_as_sf(
#'   data.frame(id = 1:2, x = c(0, 1), y = c(1, 0)),
#'   coords = c("x", "y"), crs = "EPSG:3857"
#' )
#'
#' # Returns a numeric matrix (nrow(origins) x nrow(destinations))
#' ddbs_azimuth(origins, destinations, mode = "sf")
#'
#' # In degrees
#' ddbs_azimuth(origins, destinations, unit = "degrees", mode = "sf")
#'
#' # Lazy tbl with all pairs (default mode)
#' ddbs_azimuth(origins, destinations)
#' }
ddbs_azimuth <- function(
  x,
  y,
  unit = "radians",
  conn = NULL,
  conn_x = NULL,
  conn_y = NULL,
  id_x = NULL,
  id_y = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE) {

  # 0. Validate inputs
  .ddbs_assert_xy(x, "x")
  .ddbs_assert_xy(y, "y")
  .ddbs_assert_name(unit, "unit")
  .ddbs_assert_name(id_x, "id_x")
  .ddbs_assert_name(id_y, "id_y")
  .ddbs_assert_name(name)
  .ddbs_assert_mode(mode)
  .ddbs_assert_logic(overwrite, "overwrite")
  .ddbs_assert_logic(quiet, "quiet")

  valid_units <- c("radians", "degrees")
  if (!unit %in% valid_units) {
    cli::cli_abort(
      "{.arg unit} must be one of {.or {.val {valid_units}}}, not {.val {unit}}."
    )
  }


  # 1. Manage connection to DB

  ## 1.1. Pre-extract attributes (CRS and geometry column name)
  ## this step should be before .ddbs_normalize_input()
  crs_x    <- if (is.null(conn_x)) ddbs_crs(x, conn) else ddbs_crs(x, conn_x)
  crs_y    <- if (is.null(conn_y)) ddbs_crs(y, conn) else ddbs_crs(y, conn_y)
  sf_col_x <- attr(x, "sf_column")
  sf_col_y <- attr(y, "sf_column")

  ## 1.2. Resolve conn_x/conn_y defaults from 'conn' for character inputs
  if (is.null(conn_x) && !is.null(conn) && is.character(x)) conn_x <- conn
  if (is.null(conn_y) && !is.null(conn) && is.character(y)) conn_y <- conn

  ## 1.3. Normalize inputs
  x <- .ddbs_normalize_input(x, conn_x)
  y <- .ddbs_normalize_input(y, conn_y)

  ## 1.4. Get mode
  mode <- .ddbs_get_mode(mode, name)


  # 2. Resolve connections and handle imports

  resolve_conn <- .ddbs_resolve_conn(x, y, conn, conn_x, conn_y, quiet = quiet)
  target_conn  <- resolve_conn$conn
  x            <- resolve_conn$x
  y            <- resolve_conn$y
  on.exit(resolve_conn$cleanup(), add = TRUE)

  ## 2.1. Get query lists
  x_list <- .ddbs_get_query_list(x, target_conn)
  on.exit(x_list$cleanup(), add = TRUE)
  y_list <- .ddbs_get_query_list(y, target_conn)
  on.exit(y_list$cleanup(), add = TRUE)

  ## 2.2. Check id columns exist
  assert_predicate_id(id_x, target_conn, x_list$query_name)
  assert_predicate_id(id_y, target_conn, y_list$query_name)

  ## 2.3. Check CRS compatibility
  if (!is.null(crs_x) && !is.null(crs_y)) {
    if (!.ddbs_crs_equal(crs_x, crs_y)) {
      cli::cli_abort("The Coordinates Reference System of {.arg x} and {.arg y} is different.")
    }
  } else {
    assert_crs(target_conn, x_list$query_name, y_list$query_name)
  }

  ## 2.4. Check both inputs are POINT geometries
  geom_type_x <- as.character(ddbs_geometry_type(x, conn = target_conn, by_feature = FALSE))
  geom_type_y <- as.character(ddbs_geometry_type(y, conn = target_conn, by_feature = FALSE))

  if (!all(geom_type_x == "POINT")) {
    cli::cli_abort("{.arg x} must contain POINT geometries, not {.val {geom_type_x}}.")
  }
  if (!all(geom_type_y == "POINT")) {
    cli::cli_abort("{.arg y} must contain POINT geometries, not {.val {geom_type_y}}.")
  }


  # 3. Prepare parameters for the query

  ## 3.1. Get geometry column names
  x_geom <- sf_col_x %||% .ddbs_get_geom_name(target_conn, x_list$query_name)
  y_geom <- sf_col_y %||% .ddbs_get_geom_name(target_conn, y_list$query_name)
  .ddbs_assert_geometry_column(x_geom, x_list)
  .ddbs_assert_geometry_column(y_geom, y_list)

  ## 3.2. Build the ST_Azimuth expression, with optional degree conversion
  st_azimuth_expr <- if (unit == "degrees") {
    glue::glue("ST_Azimuth(x.{.ddbs_sql_ident(x_geom)}, y.{.ddbs_sql_ident(y_geom)}) * 180.0 / pi()")
  } else {
    glue::glue("ST_Azimuth(x.{.ddbs_sql_ident(x_geom)}, y.{.ddbs_sql_ident(y_geom)})")
  }


  # 4. Execute query and return based on mode

  if (mode == "sf") {

    nrowx <- get_nrow(target_conn, x_list$query_name)
    nrowy <- get_nrow(target_conn, y_list$query_name)
    nrowx_sql <- format(nrowx, scientific = FALSE)
    ## a 4-byte cell index halves its memory when the matrix fits in an integer index
    cell_type <- if (nrowx * nrowy <= .Machine$integer.max) "INTEGER" else "DOUBLE"

    ## Each pair returns its cell index in the (column-major) result matrix,
    ## so the n x m rows don't need to be sorted
    tmp.query <- glue::glue("
      SELECT
        CAST((y.ddbs_rid_y - 1) * {nrowx_sql} + x.ddbs_rid_x AS {cell_type}) AS ddbs_cell,
        {st_azimuth_expr} AS azimuth
      FROM (SELECT *, row_number() OVER () AS ddbs_rid_x FROM {x_list$query_name}) x
      CROSS JOIN (SELECT *, row_number() OVER () AS ddbs_rid_y FROM {y_list$query_name}) y
    ")

    data_tbl <- DBI::dbGetQuery(target_conn, tmp.query)
    az_mat <- matrix(NA_real_, nrow = nrowx, ncol = nrowy)
    az_mat[data_tbl[["ddbs_cell"]]] <- data_tbl[["azimuth"]]
    return(az_mat)

  } else {

    x_id_expr <- if (is.null(id_x)) "row_number() OVER () AS id_x" else glue::glue("{.ddbs_sql_ident(id_x)} AS id_x")
    y_id_expr <- if (is.null(id_y)) "row_number() OVER () AS id_y" else glue::glue("{.ddbs_sql_ident(id_y)} AS id_y")

    base.query <- glue::glue("
      SELECT
        x.id_x,
        y.id_y,
        {st_azimuth_expr} AS azimuth
      FROM (SELECT {x_id_expr}, * FROM {x_list$query_name}) x
      CROSS JOIN (SELECT {y_id_expr}, * FROM {y_list$query_name}) y
    ")

    return(write_or_temp_table(target_conn, base.query, name, overwrite, quiet))

  }

}
