#' @import data.table
.onAttach <- function(libname, pkgname) {
  version <- tryCatch(
    utils::packageDescription("cstime", fields = "Version"),
    warning = function(w) {
      return(1)
    }
  )

  packageStartupMessage(paste0(
    "cstime ",
    version,
    "\n",
    "https://niphr.github.io/cstime/"
  ))
}
