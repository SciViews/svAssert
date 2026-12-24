# svAssert 0.1.2

*   Better handling for `.frame` and `.trace_bottom` arguments in `stop_()`. `call_expr()` added to get the expression associated with a call, which is mandatory for proper handling of `.frame` and `.trace_bottom` arguments in `rlang::abort()` called by `stop_()`.

# svAssert 0.1.1

*   Starting the development of fast, parallelized C code for several checks. `get_threads()`/`set_threads()` functions to control the number of threads used by the C code. The default is 1 thread for non parallelized code.

*    `any_infinite(` similar to `checkmate::anyInfinite()`, but using parallel code for large vectors.

# svAssert 0.1.0

*   Initial version.
