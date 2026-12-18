options(repos = c(CRAN="https://cloud.r-project.org"))
pkgs <- c("shiny","lavaan","semTools","jsonlite","htmltools","withr","readxl","haven","rsconnect")
needed <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly=TRUE)]
if(length(needed)) install.packages(needed)
stopifnot(all(vapply(pkgs, requireNamespace, logical(1), quietly=TRUE)))
