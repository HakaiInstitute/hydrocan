## hydrocan 0.0.3

- BC Aquarius requests now include `end_date`. Previously the last requested
  day was dropped from both daily and sub-daily results, because the Aquarius
  API treats the end time as an exclusive cutoff at 00:00 UTC (#35, #36).
- Expand the combining-sources vignette (#27).
- BC Aquarius stations that were reporting when the station list was built now
  have `period_end` set to `NA`, matching the CEHQ and Hydro-Québec sources.
  Previously they carried the snapshot date, so `is.na(period_end)` found no
  active BC stations. The list is now rebuilt at each release.
- BC Aquarius daily results no longer include the current UTC day, which
  Aquarius returns as `NaN` or as a mean over a partial day.
- The BC Aquarius source description now explains that logger sites only
  update their reviewed (Working) series after field visits, so recent data
  can lag by months. Real-time stations are not affected.
- Rebuild the bundled BC Aquarius station list, which adds 18 stations.
  08HB0037 (Headquarters Creek Upstream of Tsolum River) is removed because
  the portal no longer publishes a Working discharge series for it.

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
