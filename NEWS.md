# svAssert 0.1.2

-   Better handling for `.frame` and `.trace_bottom` arguments in `stop_()`. `call_expr()` added to get the expression associated with a call, which is mandatory for proper handling of `.frame` and `.trace_bottom` arguments in `rlang::abort()` called by `stop_()`. Also properly handles `withCallingHandlers(error = ...)` for more control on errors (and warnings).

- New `.translate_and_or` argument in `stop_()` to control translation of "and" and "or" in error messages. Default is `TRUE`, but can be set to `FALSE` for untranslated messages.

# svAssert 0.1.1

-   Starting the development of fast, parallelized C code for several checks. `get_threads()`/`set_threads()` functions to control the number of threads used by the C code. The default is 1 thread for non parallelized code.

-    `any_infinite(` similar to `checkmate::anyInfinite()`, but using parallel code for large vectors.

# svAssert 0.1.0

-   Initial version.
