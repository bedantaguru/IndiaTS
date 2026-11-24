

.pkg_env <- new.env(parent = emptyenv())
.pkg_env$use_vector_optim <- TRUE
.pkg_env$has_collapse <- FALSE

.onLoad <- function(libname, pkgname) {
  # Actual loading test is omitted :: .pkg_env$has_collapse <- requireNamespace("collapse", quietly = TRUE)
  .pkg_env$has_collapse <- any(file.exists(file.path(.libPaths(), "collapse")))
}

