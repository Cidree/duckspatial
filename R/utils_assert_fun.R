
#' Argument assertions for packages extending duckspatial
#'
#' For developers of packages extending duckspatial. These helpers validate
#' the arguments shared by `ddbs_*()` functions and abort with an informative
#' error (via [cli::cli_abort()]) when the check fails. They are part of the
#' developer API described in `vignette("extending-duckspatial")` and follow
#' the same deprecation rules as user-facing functions.
#'
#' * `.ddbs_assert_logic()`: `arg` is a single `TRUE` or `FALSE`.
#' * `.ddbs_assert_xy()`: `xy` is a supported spatial input: `sf`,
#'   `duckspatial_df`, a lazy table (`tbl_lazy`) or a table name.
#' * `.ddbs_assert_name()`: `name` is `NULL`, a table name, `"schema.table"`
#'   or `c(schema, table)` (the last two only if `allow_schema = TRUE`).
#' * `.ddbs_assert_mode()`: `mode` is `NULL`, `"duckspatial"` or `"sf"`.
#' * `.ddbs_assert_character_scalar()`: `arg` is a single string.
#' * `.ddbs_assert_numeric()`: `arg` is a single number.
#' * `.ddbs_assert_strict_positive_numeric()`: `arg` is a single number > 0.
#' * `.ddbs_assert_positive_numeric()`: `arg` is a single number >= 0.
#' * `.ddbs_assert_integer_scalar()`: `arg` is a single whole number.
#' * `.ddbs_assert_numeric_interval()`: all values of `arg` are within
#'   `[minn, maxx]`.
#' * `.ddbs_assert_conn_character()`: `conn` is not `NULL` when any of the
#'   inputs in `...` is a table name.
#' * `.ddbs_assert_conn_x_name()`: `conn`, `x` and `name` are consistent:
#'   with `conn`, `x` or `name` must be a table name; with `name`, `conn`
#'   must be given.
#' * `.ddbs_assert_geometry_column()`: `geom` (from [.ddbs_get_geom_name()])
#'   is not empty, i.e. the table has a geometry column.
#' * `.ddbs_assert_col_exists()`: all `cols` exist in `table`.
#' * `.ddbs_assert_geom_type()`: all geometries in `x` are of type `geom`
#'   (also the `MULTI` variants when `multi = TRUE`).
#'
#' @param arg Value to check.
#' @param ref Character. Name of the argument, used in the error message.
#' @param xy Spatial input to check.
#' @param name Table name to check, or `NULL`.
#' @param allow_schema Logical. Whether `name` may be schema-qualified.
#' @param mode Output mode to check, or `NULL`.
#' @param minn,maxx Numeric. Lower and upper bounds (inclusive).
#' @param conn A DuckDB connection, or `NULL`.
#' @param ... Inputs (typically `x` and `y`) that may be table names.
#' @param x Spatial input (for `.ddbs_assert_geom_type()`, anything accepted
#'   by [ddbs_geometry_type()]).
#' @param geom For `.ddbs_assert_geometry_column()`, the geometry column
#'   name(s) found. For `.ddbs_assert_geom_type()`, the allowed geometry
#'   type(s), e.g. `"POINT"`.
#' @param name_list List returned by [.ddbs_get_query_list()], used in the
#'   error message.
#' @param table Table name (as returned in `query_name` by
#'   [.ddbs_get_query_list()]).
#' @param cols Character vector of column names.
#' @param multi Logical. Whether to also allow the `MULTI` variant of `geom`.
#' @param call The execution environment of the function the error is
#'   reported from. Defaults to the caller of the assertion, so the error
#'   names your function rather than the helper. See [rlang::caller_env()].
#'
#' @returns `NULL` or `TRUE`, invisibly, when the check passes. Otherwise an
#'   error is raised.
#'
#' @name duckspatial-dev-assert
#' @keywords internal
#' @examples
#' my_fun <- function(quiet = FALSE) {
#'   duckspatial::.ddbs_assert_logic(quiet, "quiet")
#'   invisible(quiet)
#' }
#' my_fun(TRUE)
#' try(my_fun("yes"))
NULL


#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_logic <- function(arg, ref = "quiet", call = rlang::caller_env()) { # nocov start

    if (!is.logical(arg) || length(arg) != 1 || is.na(arg)) {
        cli::cli_abort(
            "{.arg {ref}} must be either TRUE or FALSE.",
            call = call
        )
    }
    invisible(TRUE)
} # nocov end


#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_xy <- function(xy, ref = "x", call = rlang::caller_env()) { # nocov start

    valid_types <- inherits(xy, "sf") ||
                   inherits(xy, "duckspatial_df") ||
                   inherits(xy, "tbl_sql") ||
                   inherits(xy, "tbl_lazy") ||
                   is.character(xy)

    if (!valid_types) {
        cli::cli_abort(
            "{.arg {ref}} must be an sf object, duckspatial_df, tbl_lazy, or a table name string.",
            call = call
        )
    }
    invisible(TRUE)
} # nocov end


#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_name <- function(name,
                              ref = "name",
                              allow_schema = identical(ref, "name"),
                              call = rlang::caller_env()) { # nocov start

    if (is.null(name)) return(invisible(TRUE))

    max_len <- if (isTRUE(allow_schema)) 2L else 1L
    valid <- is.character(name) && length(name) %in% seq_len(max_len) && !anyNA(name)

    if (!valid) {
        msg <- if (isTRUE(allow_schema)) {
            "{.arg {ref}} must be a character string (\"table\" or \"schema.table\"), a length-two character vector {.code c(schema, table)}, or NULL."
        } else {
            "{.arg {ref}} must be a single character string or NULL."
        }
        cli::cli_abort(msg, call = call)
    }
    invisible(TRUE)
} # nocov end


#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_mode <- function(mode, ref = "mode", call = rlang::caller_env()) { # nocov start

    if (is.null(mode)) return(invisible(TRUE))

    valid <- c("duckspatial", "sf")
    if (!is.character(mode) || length(mode) != 1 || is.na(mode) || !mode %in% valid) {
        cli::cli_abort(
            "{.arg {ref}} must be one of {.or {.val {valid}}}, not {.val {mode}}.",
            call = call
        )
    }
    invisible(TRUE)
} # nocov end


#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_character_scalar <- function(arg, ref, call = rlang::caller_env()) { # nocov start

    if (!is.character(arg) || length(arg) != 1) {
        cli::cli_abort(
            "{.arg {ref}} must be a single character string.",
            call = call
        )
    }
    invisible(TRUE)
} # nocov end


#' Check an extension name before it is written in INSTALL/LOAD
#'
#' Extension names are bare identifiers in SQL, so anything other than
#' letters, digits and underscores is refused.
#'
#' @keywords internal
#' @noRd
assert_extension_name <- function(extension, ref = "extension", call = rlang::caller_env()) { # nocov start
    .ddbs_assert_character_scalar(extension, ref, call = call)
    if (is.na(extension) || !grepl("^[A-Za-z0-9_]+$", extension)) {
        cli::cli_abort(
            "{.arg {ref}} must be an extension name (letters, digits and underscores), not {.val {extension}}.",
            call = call
        )
    }
    invisible(TRUE)
} # nocov end


#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_numeric <-function(arg, ref, call = rlang::caller_env()) { # nocov start

    if (!is.numeric(arg) || length(arg) != 1) {
        cli::cli_abort(
            "{.arg {ref}} must be a single numeric value.",
            call = call
        )
    }
    invisible(TRUE)
} # nocov end


#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_strict_positive_numeric <- function(arg, ref, call = rlang::caller_env()) { # nocov start

    if (!is.numeric(arg) || length(arg) != 1 || arg <= 0) {
        cli::cli_abort(
            "{.arg {ref}} must be a single positive numeric value (> 0).",
            call = call
        )
    }
    invisible(TRUE)
} # nocov end


#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_positive_numeric <- function(arg, ref, call = rlang::caller_env()) { # nocov start

    if (!is.numeric(arg) || length(arg) != 1 || arg < 0) {
        cli::cli_abort(
            "{.arg {ref}} must be a single positive numeric value (>= 0).",
            call = call
        )
    }
    invisible(TRUE)
} # nocov end


#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_integer_scalar <- function(arg, ref, call = rlang::caller_env()) { # nocov start

    if (!is.numeric(arg) || length(arg) != 1 || arg != as.integer(arg)) {
        cli::cli_abort(
            "{.arg {ref}} must be a single integer value.",
            call = call
        )
    }
    invisible(TRUE)
} # nocov end


#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_numeric_interval <- function(arg, minn, maxx, ref, call = rlang::caller_env()) { # nocov start

    if (!is.numeric(arg) || min(arg) < minn || max(arg) > maxx) {
        cli::cli_abort(
            "{.arg {ref}} must be a single numeric value between {minn} and {maxx}.",
            call = call
        )
    }
    invisible(TRUE)
} # nocov end


# whether the function takes sf of string as xy input
assert_connflict <- function(conn, xy, ref = "x") { # nocov start

    is_duckdn_conn <- .ddbs_conn_check(conn)


    if (inherits(xy, "sf") && is_duckdn_conn) {
        cli::cli_abort(
            "If you pass a {.arg {ref}}, it must be a string when {.arg conn} is provided.",
            .frame = parent.frame()
        )
    }
} # nocov end


#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_geometry_column <- function(geom, name_list, call = rlang::caller_env()) { # nocov start
    if (length(geom) == 0) {
        cli::cli_abort(
            "Geometry column wasn't found in table <{name_list$query_name}>.",
            call = call
        )
    }
    invisible(TRUE)
} # nocov end



## assert crs_column (needed for ddbs_filter and ddbs_join)
## cols can be a character vector or a collapsed string
assert_crs_column <- function(crs_column, cols) { # nocov start
    if (!is.null(crs_column)) {
        # Handle both vector and string inputs
        found <- crs_column %in% cols | any(grepl(crs_column, cols, fixed = TRUE))
        if (!found)
            cli::cli_abort("CRS column <{crs_column}> do not found in the table. If the data do not have CRS column, set the argument `crs_column = NULL`")
    }
} # nocov end


## assert id argument in predicate functions
assert_predicate_id <- function(id, conn, lst) { # nocov start
    if (!is.null(id)) {
        x_rest <- .ddbs_get_geom_name(conn, lst, rest = TRUE, collapse = FALSE)
        if (!id %in% x_rest) cli::cli_abort("<id> must be NULL or a column name of <x>")
    }
} # nocov end


## assert if the CRS of `x` and `y` is the same
assert_crs <- function(conn, x, y) { # nocov start

  ## get CRS using character method
  crs_x <- duckspatial::ddbs_crs(x, conn = conn)
  crs_y <- duckspatial::ddbs_crs(y, conn = conn)

  ## abort if CRS is different (use .ddbs_crs_equal for proper comparison)
  if (!.ddbs_crs_equal(crs_x, crs_y)) {
    cli::cli_abort("The Coordinates Reference System of `x` and `y` is different.")
  }

} # nocov end



#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_conn_character <- function(conn, ..., call = rlang::caller_env()) { # nocov start

  ## get inputs into a list
  inputs <- list(...)

  ## check if they are character
  inputs_check <- lapply(inputs, is.character) |> as.logical()

  if (any(inputs_check) & is.null(conn)) {
    cli::cli_abort(
      "If a table name is provided in `x` or `y`, the connection cannot be NULL.",
      call = call
    )
  }
  invisible(TRUE)

} # nocov end


#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_col_exists <- function(conn, table, cols, ref, call = rlang::caller_env()) { # nocov start

    avail <- DBI::dbGetQuery(conn, glue::glue("DESCRIBE {.ddbs_sql_table(table)}"))$column_name
    missing <- setdiff(cols, avail)
    if (length(missing) > 0) {
        # Rephrased to put the vector first, helping cli resolve pluralization quantity
        cli::cli_abort(
            "{.val {missing}} column{?s} not found in {.arg {ref}} table.",
            call = call
        )
    }
    invisible(TRUE)
} # nocov end

assert_threads <- function(threads, ref = "threads") { # nocov start
  if (!is.null(threads)) {
    valid <- is.numeric(threads) && length(threads) == 1 &&
             threads > 0 && as.integer(threads) == threads

    if (!valid) {
      cli::cli_abort("{.arg {ref}} must be a positive integer or NULL.")
    }
  }
} # nocov end

assert_memory_limit_gb <- function(memory_limit, ref = "memory_limit_gb") { # nocov start
  if (!is.null(memory_limit)) {
    valid <- is.numeric(memory_limit) && length(memory_limit) == 1 && memory_limit > 0

    if (!valid) {
      cli::cli_abort("{.arg {ref}} must be a positive number (GB) or NULL.")
    }
  }
} # nocov end


#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_geom_type <- function(x, conn, geom, multi = FALSE, call = rlang::caller_env()) { # nocov start

  ## add multi if required
  if (isTRUE(multi)) {
    geom <- c(geom, paste0("MULTI", geom))
  }

  ## get the unique geometry types
  geom_type <- ddbs_geometry_type(x, conn, by_feature = FALSE)

  ## check geometry type
  invalid_types <- setdiff(geom_type, geom)

  if (length(invalid_types) > 0) {
    cli::cli_abort(c(
      "Invalid geometry type{?s} found: {.val {invalid_types}}",
      "i" = "Allowed type{?s}: {.val {geom}}"
    ), call = call)
  }
  invisible(TRUE)

} # nocov end


#' @rdname duckspatial-dev-assert
#' @export
.ddbs_assert_conn_x_name <- function(conn, x, name, call = rlang::caller_env()) { # nocov start

  if (!is.null(conn) && is.null(name) && !is.character(x)) {
    cli::cli_abort(
      "If {.arg conn} is not NULL, {.arg x} or {.arg name} must be a table name.",
      call = call
    )
  }

  if (!is.null(name) && is.null(conn)) {
    cli::cli_abort(
      "If {.arg name} is not NULL, {.arg conn} must be a valid connection.",
      call = call
    )
  }
  invisible(TRUE)

} # nocov end
