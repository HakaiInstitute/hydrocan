# NA

## Update internal station data (`R/sysdata.rda`)

``` r

source("data-raw/sysdata.R")
```

Commit the rebuilt `R/sysdata.rda` and note station additions/removals
in NEWS.

## Precompile vignettes

Requires a local HYDAT database
([`tidyhydat::download_hydat()`](https://docs.ropensci.org/tidyhydat/reference/download_hydat.html))
and network access.

``` r

## Rebuilds combining-sources and combining-sources-fr from their .Rmd.orig
source("vignettes/precompile.R")
```

## Rebuild README

``` r

devtools::build_readme()
```

## Check if version is appropriate

<http://shiny.andyteucher.ca/shinyapps/rver-deps/>

## Build and check within `R/devtools`

``` r

devtools::check_win_oldrelease()
devtools::check_win_devel()
devtools::check_win_release()
devtools::check_mac_release()
devtools::check() ## build locally
```

## Build and check on rhub

``` r

library(rhub)

rhub_check(gh_url = 'https://github.com/HakaiInstitute/hydrocan')
```

## Run this in the terminal

``` bash
R CMD build hydrocan
R CMD check hydrocan_[version].tar.gz --as-cran
```

## Documentation

- Update NEWS
- Update cran-comments

## Actually release it

``` r

devtools::release()
```

## Once it is released create signed release on github

``` bash
git tag -s [version] -m "[version]"
git push --tags
```
