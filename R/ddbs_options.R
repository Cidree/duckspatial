#' Get or set global duckspatial options
#'
#' @param output_type Character string. Controls the default return type for [ddbs_collect].
#'   Must be one of:
#'   \itemize{
#'     \item \code{"sf"} (default): Eagerly collected \code{sf} object (in-memory).
#'     \item \code{"tibble"}: Eagerly collected \code{tibble} without geometry.
#'     \item \code{"raw"}: Eagerly collected \code{tibble} with geometry as raw WKB bytes.
#'     \item \code{"geoarrow"}: Eagerly collected \code{tibble} with geometry as \code{geoarrow_vctr}.
#'   }
#'   If \code{NULL} (the default), the existing option is not changed.
#' @template mode
#' @template duckdb_storage_version
#' @param verbosity Character string. Controls which informational messages are
#'   shown. Must be one of:
#'   \itemize{
#'     \item \code{"quiet"}: Suppress all informational messages.
#'     \item \code{"info"} (default): Show useful notes (e.g. a CRS
#'       transformation or an assumed default), but not confirmations of
#'       successful operations.
#'     \item \code{"debug"}: Also show confirmations and diagnostic messages
#'       (e.g. \code{"Query successful"}, \code{"Table imported"},
#'       \code{"extension loaded"}).
#'   }
#'   Warnings and errors are always shown. Setting \code{quiet = TRUE} in a
#'   function call silences that call regardless of this option.
#'   If \code{NULL} (the default), the existing option is not changed.
#'
#' @return Invisibly returns a list containing the currently set options.
#' @export
#'
#' @examples
#' \dontrun{
#' # Return sf objects by default
#' ddbs_options(mode = "sf")
#'
#' # Set default output to tibble
#' ddbs_options(output_type = "tibble")
#'
#' # Show confirmation messages such as "Query successful"
#' ddbs_options(verbosity = "debug")
#'
#' # Silence all informational messages
#' ddbs_options(verbosity = "quiet")
#'
#' # Check current settings
#' ddbs_options()
#' }
ddbs_options <- function(output_type = NULL, mode = NULL, duckdb_storage_version = NULL,
                         verbosity = NULL) {
  
  # 1. SETTER logic
  if (!is.null(output_type)) {
    ## "duckspatial_df" was the stored default in earlier versions; collect() treats it as "sf"
    if (identical(output_type, "duckspatial_df")) output_type <- "sf"
    if (!output_type %in% c("sf", "tibble", "raw", "geoarrow")) {
      cli::cli_abort(paste0(
        "Invalid output_type: {.val {output_type}}. ",
        "Must be one of {.val sf}, {.val tibble}, {.val raw}, or {.val geoarrow}."
      ))
    }
    options(duckspatial.output_type = output_type)
  }

  if (!is.null(mode)) {
    .ddbs_assert_mode(mode)
    options(duckspatial.mode = mode)
  }

  if (!is.null(duckdb_storage_version)) {
    # Use internal helper to validate
    duckdb_storage_version <- match_duckdb_storage_version(duckdb_storage_version)
    options(duckspatial.duckdb_storage_version = duckdb_storage_version)
  }

  if (!is.null(verbosity)) {
    assert_verbosity(verbosity)
    options(duckspatial.verbosity = verbosity)
  }
  
  # 2. GETTER logic (Always retrieve current state)
  op <- list(
    duckspatial.output_type = getOption("duckspatial.output_type"),
    duckspatial.mode = getOption("duckspatial.mode"),
    duckspatial.duckdb_storage_version = getOption("duckspatial.duckdb_storage_version"),
    duckspatial.verbosity = getOption("duckspatial.verbosity")
  )

  # If we set a value, return invisibly. If just checking, return visibly.
  if (all(is.null(output_type), is.null(mode), is.null(duckdb_storage_version), is.null(verbosity))) {
    op
  } else {
    invisible(op)
  }
}


#' Report duckspatial configuration status
#'
#' Displays useful information about the current configuration, including global options
#' and the status of the default DuckDB connection.
#'
#' @return Invisibly returns a list with the current status configuration.
#' @export
#'
#' @examples
#' ddbs_sitrep()
ddbs_sitrep <- function() {
  
  cli::cli_h1("duckspatial Status Report")
  
  # 1. Global Options
  cli::cli_h2("Global Options")
  
  out_type <- getOption("duckspatial.output_type", "sf (default)")
  mode     <- getOption("duckspatial.mode", "duckspatial (default)")
  storage_ver <- getOption("duckspatial.duckdb_storage_version", duckspatial_storage_default())
  verbosity <- getOption("duckspatial.verbosity", "info (default)")
  cli::cli_ul()
  cli::cli_li("Output Type: {.val {out_type}}")
  cli::cli_li("Mode: {.val {mode}}")
  cli::cli_li("DuckDB Storage Version: {.val {storage_ver}}")
  cli::cli_li("Verbosity: {.val {verbosity}}")
  cli::cli_end()
  
  # 2. Connection Status
  cli::cli_h2("Default Connection")
  
  conn <- getOption("duckspatial_conn", NULL)
  
  if (is.null(conn)) {
    cli::cli_alert_warning("No default connection active (will be created on demand).")
    conn_status <- "NULL"
  } else {
    is_valid <- DBI::dbIsValid(conn)
    if (is_valid) {
      cli::cli_alert_success("Active DuckDB connection found.")
      
      # Check if memory or file
      # Generic way to check might be difficult without specific duckdb info, 
      # but dbGetInfo might reveal it or simple "Active" is enough.
      # duckdb connections don't easily reveal their path via public API usually?
      # We can try inspection if needed, but "Active" is good enough.
      conn_status <- "Active"
    } else {
      cli::cli_alert_danger("Connection object exists but is invalid (disconnected).")
      conn_status <- "Invalid"
    }
  }
  
  invisible(list(
    output_type = out_type,
    verbosity = verbosity,
    connection_status = conn_status
  ))
}



# Verbosity helpers ---------------------------------------------------------

#' Valid verbosity levels
#' @keywords internal
#' @noRd
ddbs_verbosity_levels <- c("quiet", "info", "debug")


#' Check a verbosity value
#' @keywords internal
#' @noRd
assert_verbosity <- function(verbosity) {
  if (!is.character(verbosity) || length(verbosity) != 1 || !verbosity %in% ddbs_verbosity_levels) {
    cli::cli_abort(c(
      "Invalid {.arg verbosity}: {.val {verbosity}}.",
      "i" = "Must be one of {.val {ddbs_verbosity_levels}}."
    ))
  }
  invisible(TRUE)
}


#' Get the current verbosity level
#'
#' Reads the `duckspatial.verbosity` option. The legacy `duckspatial.debug = TRUE`
#' option is treated as `"debug"`. Invalid values fall back to `"info"`.
#'
#' @return One of `"quiet"`, `"info"` or `"debug"`.
#' @keywords internal
#' @noRd
ddbs_get_verbosity <- function() {
  if (isTRUE(getOption("duckspatial.debug", FALSE))) return("debug")
  level <- getOption("duckspatial.verbosity", "info")
  if (!is.character(level) || length(level) != 1 || !level %in% ddbs_verbosity_levels) {
    cli::cli_warn(c(
      "Invalid {.code duckspatial.verbosity} option: {.val {level}}. Using {.val info}.",
      "i" = "Must be one of {.val {ddbs_verbosity_levels}}."
    ))
    return("info")
  }
  level
}


#' Emit an informational message (shown at "info" and "debug")
#'
#' @param ... Passed to [cli::cli_alert_info()].
#' @param quiet Logical. If `TRUE`, the message is never shown.
#' @param .envir Environment for glue interpolation.
#' @keywords internal
#' @noRd
ddbs_inform <- function(..., quiet = FALSE, .envir = parent.frame()) {
  if (isTRUE(quiet) || ddbs_get_verbosity() == "quiet") return(invisible(NULL))
  cli::cli_alert_info(..., .envir = .envir)
}


#' Emit a success confirmation (shown only at "debug")
#' @inheritParams ddbs_inform
#' @keywords internal
#' @noRd
ddbs_success <- function(..., quiet = FALSE, .envir = parent.frame()) {
  if (isTRUE(quiet) || ddbs_get_verbosity() != "debug") return(invisible(NULL))
  cli::cli_alert_success(..., .envir = .envir)
}


#' Emit a diagnostic message (shown only at "debug")
#' @inheritParams ddbs_inform
#' @keywords internal
#' @noRd
ddbs_debug <- function(..., quiet = FALSE, .envir = parent.frame()) {
  if (isTRUE(quiet) || ddbs_get_verbosity() != "debug") return(invisible(NULL))
  cli::cli_alert_info(..., .envir = .envir)
}
