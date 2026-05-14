delayedAssign("LOG", logger_factory("Cache"))

#' Cache the value of an expression on disk
#'
#' Evaluate an expression once and persist its result to a cache file.
#' Subsequent calls return the cached value unless `update = TRUE`.
#'
#' File format is inferred from `filename`:
#' - `.rds` uses [base::readRDS()] / [base::saveRDS()]
#' - any other extension is treated as a `qs` cache and uses `qs::qread()` /
#'   `qs::qsave()`
#'
#' @param expressions Expression to cache. Use `{}` to group multiple statements.
#'   The expression is evaluated in a child environment of the caller.
#' @param filename Cache file name or path. If `filename` has no directory
#'   component, or points to the current working directory, the cache is stored
#'   under a local `cache/` subdirectory.
#' @param update Logical scalar. If `TRUE`, always recompute the value and
#'   overwrite any existing cache file.
#'
#' @return The evaluated result.
#'
#' @examples
#' \dontrun{
#' # Cache random numbers to cache/my_random_numbers.qs
#' rand_nums <- cache_result(
#'   {
#'     message("Generating random numbers...")
#'     rnorm(10)
#'   },
#'   "my_random_numbers.qs"
#' )
#'
#' # Reuse the cached value on later calls
#' rand_nums_again <- cache_result(rnorm(10), "my_random_numbers.qs")
#'
#' # Force recomputation
#' rand_nums_new <- cache_result(rnorm(10), "my_random_numbers.qs", update = TRUE)
#'
#' # Use RDS instead of qs
#' data_rds <- cache_result(data.frame(x = 1:5, y = letters[1:5]), "my_data.rds")
#' }
#' @export
cache_result <- function(expressions, filename, update = FALSE) {
  # Determine read/write functions based on file extension
  is_rds <- grepl("\\.rds$", filename, ignore.case = TRUE)
  if (is_rds) {
    readfile <- readRDS
    writefile <- saveRDS
  } else {
    # Use qs package for other extensions (implicitly .qs)
    # Ensure qs is available if needed
    if (!requireNamespace("qs", quietly = TRUE)) {
      stop("Package 'qs' needed for non-RDS caching. Please install it.", call. = FALSE)
    }
    readfile <- qs::qread
    writefile <- qs::qsave
  }

  # Construct the cache path
  # Place in 'cache' subdirectory if filename has no directory component or is '.'
  # Use fs::path_dir for robust directory extraction
  filename_dir <- fs::path_real(fs::path_dir(filename)) # Resolve path for comparison
  pwd <- fs::path_real(getwd())

  # Check if the file's directory is the current working directory or '.'
  # Use fs::path_norm to handle different path representations (e.g., trailing slashes)
  if (fs::path_norm(filename_dir) == fs::path_norm(pwd) || fs::path_dir(filename) == ".") {
    path <- fs::path("cache", fs::path_file(filename))
  } else {
    path <- filename # Use the provided path directly if it includes a directory
  }

  # Resolve symbolic links if the path points to one
  if (fs::is_link(path)) {
    path <- fs::link_path(path)
  }

  # Check if cache file exists and update is not forced
  if (fs::file_exists(path) && !isTRUE(update)) {
    # Read from cache file directly
    return(readfile(path))
  }

  # Ensure cache directory exists before writing
  path_dir <- fs::path_dir(path)
  if (!fs::dir_exists(path_dir)) {
    fs::dir_create(path_dir, recurse = TRUE) # Create recursively if needed
  }

  # Evaluate expressions in a new environment inheriting from the caller's environment
  # Use substitute() to capture the unevaluated expressions
  expressions_sub <- substitute(expressions)
  # Create a new environment with the parent frame as its parent
  eval_env <- new.env(parent = parent.frame(n = 1))
  # Evaluate the expressions within the new environment
  res <- eval(expressions_sub, envir = eval_env)

  # Write the result to the cache file directly
  # Consider adding error handling for the write operation if needed
  tryCatch(
    {
      writefile(res, path)
    },
    error = function(e) {
      LOG$warning("Failed to write cache file '", path, "': ", e$message)
    }
  )

  return(res)
}

cache_object_cachem <- function(name, expressions, cache, update) {
  if (isFALSE(update)) {
    res <- cache$get(name)
    if (!cachem::is.key_missing(res)) {
      return(res)
    }
  }

  expressions <- substitute(expressions)
  env <- new.env(parent = parent.frame(n = 1))
  res <- eval(expressions, envir = env)
  cache$set(name, res)
  return(res)
}

cache_object_environment <- function(name, expressions, env, update) {
  stopifnot(is.environment(env))
  if (utils::hasName(env, name) && isFALSE(update)) {
    return(get(name, env))
  }

  expressions <- substitute(expressions)
  eval_env <- new.env(parent = parent.frame(n = 1))
  res <- eval(expressions, envir = eval_env)
  assign(name, res, envir = env)
  return(res)
}


#' Cache an object in an environment or cachem backend
#'
#' Evaluate an expression and store its result under `name`. If a cached value is
#' already available and `update = FALSE`, that value is returned instead.
#'
#' `cache` can be either:
#' - an [environment()], where values are stored with [base::assign()]
#' - a `cachem` cache object, where values are stored with `$set()` / `$get()`
#'
#' @param name Character scalar. Cache key or object name.
#' @param expressions Expression to evaluate when the value is not already cached.
#'   Use `{}` to group multiple statements.
#' @param cache Storage backend. Defaults to the caller environment.
#' @param update Logical scalar. If `TRUE`, recompute and overwrite any cached
#'   value.
#'
#' @return The cached or newly computed value, returned invisibly.
#'
#' @examples
#' env <- new.env(parent = emptyenv())
#'
#' value <- cache_object(
#'   "x",
#'   {
#'     message("computing")
#'     1 + 1
#'   },
#'   cache = env
#' )
#'
#' value <- cache_object("x", stop("will not run"), cache = env)
#'
#' value <- cache_object("x", 3, cache = env, update = TRUE)
#' @export
cache_object <- function(name, expressions, cache = parent.frame(), update = FALSE) {
  if (inherits(cache, "cachem")) {
    invisible(cache_object_cachem(name, expressions, cache, update))
  } else {
    invisible(cache_object_environment(name, expressions, cache, update))
  }
}

#' Wrap a function with disk-backed caching and expiration
#'
#' Create a cached variant of `f` that stores results on disk, reuses previous
#' results for identical calls, and can refresh stale cache entries after a
#' configurable number of days.
#'
#' Cache files are stored below the XDG cache directory:
#' - `file.path(Sys.getenv("XDG_CACHE_HOME"), "R", "function", subdir)` when
#'   `XDG_CACHE_HOME` is set
#' - otherwise `file.path(Sys.getenv("HOME"), ".cache", "R", "function", subdir)`
#'
#' @param f Function to wrap.
#' @param subdir Optional cache subdirectory name. If `NULL`, a directory name is
#'   inferred from the function environment.
#' @param expire_days Positive numeric scalar. Cache entries older than this many
#'   days are considered expired.
#'
#' @return A function with the same arguments as `f`, plus a cache-control
#'   argument. By default that argument is named `update`; if `f` already has an
#'   argument named `update`, the added argument is renamed to `.update`.
#'
#' @details
#' In interactive sessions, expired cache entries trigger a prompt asking whether
#' to refresh the cached value. In non-interactive sessions, stale cache is used
#' unless the cache-control argument is explicitly set to `TRUE`.
#'
#' Results are stored together with a timestamp so expiration can be checked on
#' later calls.
#'
#' @examples
#' \dontrun{
#' slow_fetch <- function(id) {
#'   Sys.sleep(2)
#'   data.frame(id = id, value = rnorm(10))
#' }
#'
#' fast_fetch <- add_cache(slow_fetch, subdir = "myapp", expire_days = 14)
#'
#' # First call computes and caches
#' res1 <- fast_fetch(123)
#'
#' # Second call reuses the cache
#' res2 <- fast_fetch(123)
#'
#' # Force refresh
#' res3 <- fast_fetch(123, update = TRUE)
#' }
#' @export
add_cache <- function(f, subdir = NULL, expire_days = 7L) {
  # Input validation with informative error messages
  stopifnot(
    "f must be a function" = is.function(f),
    "expire_days must be numeric" = is.numeric(expire_days),
    "expire_days must be a single value" = length(expire_days) == 1L,
    "expire_days must be positive" = expire_days > 0
  )

  # Force evaluation of f to ensure proper closure capture
  force(f)

  # --- 0. Safety check: Prevent parameter name conflicts ---
  f_args <- formals(f)
  cache_arg_name <- "update"

  if (!is.null(f_args) && "update" %in% names(f_args)) {
    cache_arg_name <- ".update"
    LOG$info(
      "\n  The original function already includes the 'update' parameter,\n",
      sprintf("  the cache control parameter has been automatically renamed to '%s'.", cache_arg_name)
    )
  }

  # Determine cache subdirectory
  if (is.null(subdir)) {
    if (is.primitive(f) || is.null(environment(f))) {
      subdir <- "base"
    } else {
      top_env <- topenv(environment(f))
      env_name <- environmentName(top_env)
      subdir <- if (env_name == "R_GlobalEnv") "user_custom" else sub("^package:", "", env_name)
    }
    if (subdir == "user_custom") {
      LOG$info("󰄼  No package name detected, caching will be stored in the 'user_custom' directory.")
    }
  }

  # Determine cache path following XDG standard
  base_dir <- Sys.getenv("XDG_CACHE_HOME", unset = file.path(Sys.getenv("HOME"), ".cache"))
  cache_dir <- file.path(base_dir, "R", "function", subdir)
  if (!dir.exists(cache_dir)) {
    dir.create(cache_dir, recursive = TRUE)
  }

  # Initialize backend
  # fmt: skip
  qs_backend <- cachem::cache_disk(
    dir       = cache_dir,
    extension = ".qs",
    read_fn   = function(path) tryCatch(qs::qread(path), error = \(e) LOG$error("Cache corrupted")),
    write_fn  = function(obj, path) qs::qsave(obj, path, preset = "fast")
  )

  # Internal runner: executes function and packages result with timestamp
  internal_runner <- function(...) list(result = f(...), timestamp = Sys.time())

  # Memoize the internal runner
  memoized_runner <- memoise::memoise(internal_runner, cache = qs_backend)

  # Create the wrapper function body
  wrapper_body <- function(...) {
    # Extract and remove the update parameter from the call
    cl <- match.call(expand.dots = TRUE)
    cl[[1]] <- memoized_runner

    do_update <- FALSE
    if (cache_arg_name %in% names(cl)) {
      do_update <- cl[[cache_arg_name]]
      cl[[cache_arg_name]] <- NULL
    }

    # Scenario 1: Force update requested
    if (isTRUE(do_update)) {
      LOG$info("[Forced Update] Re-fetching data...")
      do.call(memoise::drop_cache(memoized_runner), as.list(cl)[-1], envir = parent.frame())
    }

    cached_obj <- eval(cl, envir = parent.frame())

    # Scenario 3: Check for expiration
    time_diff <- as.numeric(difftime(Sys.time(), cached_obj$timestamp, units = "days"))

    if (time_diff > expire_days) {
      cache_time_str <- format(cached_obj$timestamp, "%Y-%m-%d %H:%M")
      LOG$info(stringr::str_glue("Cache has expired! Last update: {cache_time_str} (over {expire_days} days ago)."))

      should_update <- FALSE

      # In interactive mode, prompt user
      if (interactive()) {
        choice <- utils::menu(
          c("Yes (update immediately)", "No (use old data)"),
          title = "Expired cache found, update?"
        )
        should_update <- (choice == 1L)
      } else {
        LOG$info("(Non-interactive mode: defaults to using old data. Set `update = TRUE` to update)")
      }

      # Update cache if requested
      if (should_update) {
        LOG$info("Updating cache...")
        do.call(memoise::drop_cache(memoized_runner), as.list(cl)[-1], envir = parent.frame())
        cached_obj <- eval(cl, envir = parent.frame())
      } else {
        LOG$info("Keeping old cache.")
      }
    }

    cached_obj$result
  }

  # Preserve original function arguments and add update parameter
  extra_arg <- list(FALSE)
  names(extra_arg) <- cache_arg_name

  final_args <- if (is.null(f_args)) {
    LOG$warning("The target function is a Primitive function, unable to retain parameter hints, will use (...)")
    do.call(alist, c(list(... = ), extra_arg))
  } else {
    c(f_args, extra_arg)
  }

  as.function(c(final_args, body(wrapper_body)), envir = environment())
}
