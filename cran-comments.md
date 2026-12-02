<!-- Before submitting, confirm the win-builder, local and reverse dependency results below and edit them if they differ. -->

## Update

This release, 1.9.0, replaces the trial design algorithm of `randomise()`
with a sequentially balanced design that uses base R only. 'lpSolve',
'Matrix', 'RSpectra' and 'methods' are removed from Imports.

Functions that download data now wait while the 'ClimMob' server builds a
data export, and the new function `getSurvey()` retrieves the survey
questions of a project.

Examples and the vignette that call the 'ClimMob' API run only in
interactive sessions or when the server answers at the first request, so
`R CMD check` does not depend on the server. Tests that call the API are
skipped on CRAN.

## Test environments

* GitHub Actions, ubuntu-latest, macos-latest and windows-latest, R release
* win-builder, R-devel
* local, R release

## R CMD check results

0 errors | 0 warnings | 0 notes

## Reverse dependencies

There are no reverse dependencies on CRAN.
