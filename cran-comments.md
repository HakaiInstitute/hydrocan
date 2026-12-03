## hydrocan 0.0.3

- Fix the BC Aquarius adapter, which dropped the last requested day from both
  daily and sub-daily results because the upstream API treats the end time as an
  exclusive cutoff (#35, #36).
- Expand the combining-sources vignette (#27).

## R CMD check results


## Test environments
* win-builder (via `devtools::check_win_oldrelease()`, `devtools::check_win_devel()` and `devtools::check_win_release()`)
* local macOS, R 4.5.2 (via R CMD check --as-cran)
* ubuntu-20.04, r: 'release' (github actions)
* ubuntu-20.04, r: 'devel' (github actions)
* macOS,        r: 'release' (github actions)
* windows,      r: 'release' (github actions)
* ubuntu-devel, r: 'release' (rhub)

0 errors | 0 warnings | 0 notes
