#' @param name A character string of length one specifying the name of the table
#'        (optionally schema-qualified as `"schema.table"`), or a character
#'        vector of length two, `c(schema, table)`. If `NULL` (the default), no
#'        table is written and the result is returned as a \code{duckspatial_df}
#'        or \code{sf} object, depending on \code{mode}
