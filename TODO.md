# svAssert To Do list

-   Translation of all stop reporting. Still missing translation of "Error:" and "Error in " (but currently, requires to reimplement a part of how rlang treats errors, see commented code in `stop_()`)

-   In RStudio, translated warnings are not correctly formatted in the Console (probably related to previous item).

-   More variants (matrix, array, factor/ordered, Date, POSIXct, ...) with short but informative description in `object_info()` (stop_.R)

-   Work to do in svAssert-internal.R

-   Better error class than just 'stopifnot__error' in `stopifnot_()`.

-   Rework the mechanism to get correct `.trace_bottom` in `stop_top_call()` for `stop_if_not_()` errors.

-   Replacement of 'and' and 'or' is done in two places (`stop_()` and `format_inline_()` in translate.R). This should be done in one place only, probably in the second one).
