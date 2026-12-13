# The Linux blavaan binary searches for ../RcppParallel relative to its
# package directory. The renv cache separates these packages. If that
# lookup fails, put the same installed binaries side by side for this R
# session without writing to the cache or changing the library search path.
loadImageryBackend <- function() {
  if (Sys.info()[["sysname"]] != "Linux" || isNamespaceLoaded("blavaan")) return()
  tryCatch(loadNamespace("blavaan"), error = function(error) {
    if (!grepl("libtbb.so.2: cannot open shared object file", conditionMessage(error), fixed = TRUE))
      stop(error)
    tbb <- find.package("RcppParallel")
    if (!file.exists(file.path(tbb, "lib", "libtbb.so.2"))) stop(error)

    lib <- tempfile("blavaan-library-")
    dir.create(lib)
    stopifnot(file.copy(normalizePath(find.package("blavaan")), lib, recursive = TRUE),
              file.symlink(tbb, file.path(lib, "RcppParallel")))
    loadNamespace("blavaan", lib.loc = lib)
  })
}
