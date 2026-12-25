#' Assertions and Meaningful Error Messages for 'SciViews::R'
#'
#' The \{svAssert\} package provides fast and versatile assertion functions
#' using a couple `is_xxx()` and `stop_is_xxx()` to check function arguments or
#' other conditions (defensive programming). It also provides an enhanced
#' `stop()` to generate meaningful error messages.
#'
#' @section Important functions:
#'
#' - [stop_()] enhanced stop
#' - [is_numeric()]/[stop_is_numeric()]: assertion on numeric vectors
#' - [stopifnot_()] : enhanced `stopifnot()` for quick assertions.

#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @importFrom checkmate qtest
#' @importFrom cli format_inline
#' @importFrom rlang abort cnd_message is_interactive is_false is_null is_true
#'   local_options peek_option try_fetch
## usethis namespace: end
NULL
