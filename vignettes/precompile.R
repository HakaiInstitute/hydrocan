# Rebuild precomputed vignettes. Run from the package root:
#   source("vignettes/precompile.R")
#
# combining-sources queries live web services (and Hydro-Quebec keeps only
# ~10 days of data), so it is knitted locally and the resulting .Rmd and
# figures are committed. CRAN and CI then build it without network access.
# combining-sources-fr is its French translation and is rebuilt alongside it,
# under a French time locale so that month names in its figure are French.
# Requires a local HYDAT database for the tidyhydat section
# (tidyhydat::download_hydat()).

pkgload::load_all(".")

precomputed <- list(
  "combining-sources" = "C",
  "combining-sources-fr" = "fr_CA.UTF-8"
)

withr::with_envvar(c(TZ = "Etc/GMT+8"), {
  withr::with_dir("vignettes", {
    for (name in names(precomputed)) {
      withr::with_locale(c(LC_TIME = precomputed[[name]]), {
        knitr::knit(paste0(name, ".Rmd.orig"), paste0(name, ".Rmd"))
      })
    }
  })
})
