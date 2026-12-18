# Retain the binary package repository configured by setup-r on Linux.
cran <- getOption("repos")["CRAN"]
if (is.na(cran) || !nzchar(cran) || cran == "@CRAN@") {
  options(repos = c(CRAN="https://cloud.r-project.org"))
}
pkgs <- c("shiny","lavaan","semTools","jsonlite","htmltools","withr","readxl","haven","officer","MASS","plspm","rsconnect")
needed <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly=TRUE)]
if(length(needed)) install.packages(needed, Ncpus=2L)
stopifnot(all(vapply(pkgs, requireNamespace, logical(1), quietly=TRUE)))
