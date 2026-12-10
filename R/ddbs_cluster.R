#' Spatial clustering
#'
#' @description
#' Assign a cluster id to each geometry:
#'
#' * `ddbs_cluster_dbscan()` - Density-based clustering (DBSCAN)
#' * `ddbs_cluster_kmeans()` - K-means clustering into `k` clusters
#'
#' @template x
#' @param eps Numeric. Maximum distance between two geometries for them to be
#' neighbours, in the units of the coordinates. Must be `>= 0`.
#' @param min_points Integer. Minimum number of geometries within `eps`
#' (including the geometry itself) for a geometry to be a core geometry of a
#' cluster. Must be `>= 1`.
#' @param k Integer. Number of clusters. Must be `>= 1`.
#' @param by Character vector of one or more column names. When provided,
#' geometries are clustered separately within each group, and cluster ids
#' restart at 0 in each group. Default is `NULL` (cluster all geometries
#' together).
#' @param new_column Name of the new column with the cluster ids. Default is
#' `"cluster_id"`. Ignored with `mode = "sf"`.
#' @template conn_null
#' @template name
#' @template mode
#' @template overwrite
#' @template quiet
#'
#' @details
#' Clusters are numbered from 0 within each group (see `by`). `NULL` and empty
#' geometries get `NA`. Distances are planar, in the units of the input
#' coordinates: with a geographic CRS (e.g. EPSG:4326), `eps` is in degrees and
#' clusters are computed on longitude/latitude, so consider projecting the data
#' first with [ddbs_transform()].
#'
#' The output keeps the input row order. Results are deterministic for a given
#' row order.
#'
#' ## ddbs_cluster_dbscan(x, eps, min_points)
#' A geometry is added to a cluster if it is either:
#' * a *core* geometry: within `eps` of at least `min_points` geometries
#'   (including itself), or
#' * a *border* geometry: within `eps` of a core geometry.
#'
#' Clusters are numbered in the order of their first core geometry. A border
#' geometry near core geometries of several clusters is assigned to the cluster
#' of the first one. Geometries that are not part of any cluster (noise) get
#' `NA`.
#'
#' ## ddbs_cluster_kmeans(x, k)
#' Geometries are clustered by their centroid. The M value of a point (if any)
#' is used as its weight, and must be larger than 0. Clusters are numbered in
#' the order of their first geometry. There can be fewer than `k` clusters if
#' there are fewer distinct geometries. Initial centers are chosen with
#' k-means++ using a fixed seed.
#'
#' @template returns_mode
#'
#' @name ddbs_cluster_funs
#' @rdname ddbs_cluster_funs
#'
#' @examples
#' \dontrun{
#' library(duckspatial)
#'
#' ## random points in a projected CRS (meters)
#' set.seed(1)
#' pts_sf <- sf::st_as_sf(
#'   data.frame(
#'     grp = rep(c("a", "b"), each = 100),
#'     x   = c(rnorm(100, 0, 500), rnorm(100, 5000, 500)),
#'     y   = c(rnorm(100, 0, 500), rnorm(100, 5000, 500))
#'   ),
#'   coords = c("x", "y"),
#'   crs = 3035
#' )
#'
#' ## DBSCAN: neighbours within 250 m, at least 5 points per core point
#' ddbs_cluster_dbscan(pts_sf, eps = 250, min_points = 5)
#'
#' ## K-means with 4 clusters, separately for each group
#' ddbs_cluster_kmeans(pts_sf, k = 4, by = "grp")
#'
#' ## only the cluster ids
#' ddbs_cluster_kmeans(pts_sf, k = 2, mode = "sf")
#' }
NULL




#' @rdname ddbs_cluster_funs
#' @export
ddbs_cluster_dbscan <- function(
  x,
  eps,
  min_points,
  by = NULL,
  new_column = "cluster_id",
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE
) {

  .ddbs_assert_positive_numeric(eps, "eps")
  .ddbs_assert_integer_scalar(min_points, "min_points")
  if (min_points < 1) cli::cli_abort("{.arg min_points} must be >= 1.")

  template_cluster(
    x = x,
    by = by,
    new_column = new_column,
    conn = conn,
    name = name,
    mode = mode,
    overwrite = overwrite,
    quiet = quiet,
    fun_sql = function(geom) {
      glue::glue("ST_ClusterDBSCAN({geom}, {format(eps, scientific = FALSE, digits = 15)}::DOUBLE, {as.integer(min_points)})")
    }
  )

}




#' @rdname ddbs_cluster_funs
#' @export
ddbs_cluster_kmeans <- function(
  x,
  k,
  by = NULL,
  new_column = "cluster_id",
  conn = NULL,
  name = NULL,
  mode = NULL,
  overwrite = FALSE,
  quiet = FALSE
) {

  .ddbs_assert_integer_scalar(k, "k")
  if (k < 1) cli::cli_abort("{.arg k} must be >= 1.")

  template_cluster(
    x = x,
    by = by,
    new_column = new_column,
    conn = conn,
    name = name,
    mode = mode,
    overwrite = overwrite,
    quiet = quiet,
    fun_sql = function(geom) {
      glue::glue("ST_ClusterKMeans({geom}, {as.integer(k)})")
    }
  )

}
