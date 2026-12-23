ClimMobTools (development version)
==================================

### BUG FIXES

* `exportTrialMetadata()` and `.get_trial_coordinates()` now set both
  `longitude` and `latitude` to `NA` when a coordinate pair is `(0, 0)`,
  preventing `0` from leaking into `ymin` or `ymax` of the bounding box
  (#27).

ClimMobTools 1.9.0 (2026-12-02)
=========================

This release introduces a new trial design algorithm, removes four
dependencies, keeps downloads going while 'ClimMob' builds a data export,
and fixes a bug that stopped the development version from installing.
Designs from `randomise()` differ from earlier versions for the same seed.

### NEW FEATURES

* `randomise()` and `randomize()` use a new design algorithm by Jacob van
  Etten. The design is sequentially balanced: every prefix stays close to
  balanced, so it remains good when only the first packages are distributed
  or returned. Blocks are chosen by replication schedule, then by the exact
  A-optimality gain, with availability as a hard limit. New arguments
  `ridge`, `polish` and `schedule`. Arguments of the previous algorithm,
  such as `comp`, are ignored with a warning.
* `getSurvey()` retrieves the survey questions of a 'ClimMob' project in a
  given language. It takes `key`, `project`, `userowner`, `language` and
  `server` in the same order as `getDataCM()`, works with any 'ClimMob'
  server, and returns `NULL` with a message when the request fails.
* New option `ClimMobTools.on_timeout`. With
  `options(ClimMobTools.on_timeout = "try-error")`, `getDataCM()` and
  `getProjectProgress()` return the same object as `try(..., silent = TRUE)`
  when the export is still not ready after all attempts, so long loops over
  projects keep going. Find those projects with `inherits(x, "try-error")`.
  The default, `"error"`, keeps stopping as before.
* `getProjectsCM()` returns `registration_status` and `assessment_status`
  (0 not started, 1 open, 2 closed), so projects without data can be
  dropped before downloading.
* Examples use the public `breadwheat` project on the `climmob3` server.

### DEPENDENCIES

* The new design algorithm uses base R only, so 'lpSolve', 'Matrix',
  'RSpectra' and 'methods' were removed from Imports.

### PRIVACY

* `rmGeoIdentity()` no longer prints the seed it uses. The random
  displacement does not depend on the original coordinates, so anyone who
  knows the seed can recover the exact locations. Leave `seed = NULL` for
  data that will be shared. A given seed no longer changes the caller's
  random number stream. The function now calls 'sf' by namespace, so 'sf'
  no longer needs to be attached.
* Tests read the API key from the environment variable `CLIMMOB_KEY`
  instead of a key written in the test files, and are skipped when it is
  not set.

### BUG FIXES

* `getDataCM()`, `getProjectProgress()` and `getProjectsCM()` no longer
  fail with "lexical error: invalid char in json text" while 'ClimMob' is
  still building a project's data export. They wait and try again, up to
  `getOption("ClimMobTools.tries", 10)` times with
  `getOption("ClimMobTools.wait", 30)` seconds between requests. Other
  non-JSON responses, such as an invalid API key, now give a clear error.
* `getDataCM()` and `getProjectProgress()` no longer wait for an export that
  will never come. When 'ClimMob' answers with the notice that the export is
  being built, they check once whether the project has registered
  participants, first from its registration status and then from its
  registry (`readRegistryData`). A project without any returns the usual
  "no associated data" result. This covers projects where registration
  never started and projects where it is open with no submissions. The
  project list behind the status check is cached for
  `getOption("ClimMobTools.cache", 600)` seconds, so loops over many
  projects request it once.
* `getDataCM()` and `getProjectProgress()` build the request body with
  'jsonlite', so quotes in project codes or user names no longer break the
  request, and stop with a clear message when the server returns an error
  status instead of failing while parsing the response.
* Removed scratch code at the end of `R/getSurvey.R` that ran when the
  package was loaded.
* `rankTricot()` stops with a clear message when 'PlackettLuce' is not
  installed. 'PlackettLuce' is a suggested package.
* `getProjectsCM()` reports a key without projects with a message and
  returns `NULL` invisibly, instead of printing with `cat()`.
* `print()` on 'CM_df' objects returns the object invisibly.

### TESTS AND DOCUMENTATION

* Corrected typos and unclear wording in the help pages and the vignette.

* Tests now run under `R CMD check` (they were excluded in `.Rbuildignore`).
  Outdated tests for removed functions and arguments were replaced by tests
  of the `randomise()` design: distinct items per package, equal item
  counts, balance across positions, a connected comparison network,
  availability limits, balanced prefixes, proportions and reproducibility.
  Added tests for `rmGeoIdentity()`.
* Added an R CMD check workflow for Linux, macOS and Windows, and
  `AGENTS.md`, a guide for AI agents working on the package.
* Examples for the `export*()` functions. Examples that call the API use
  the demo key of the public 'breadwheat' project and run only in
  interactive sessions.
* The vignette makes a single request to 'ClimMob' and is shown without
  running when the server is busy or 'PlackettLuce' is missing, so it never
  waits for an export during the package build.
* The help pages list all 'ClimMob' servers and give "climmob3" as the
  default. Corrected the Bailey and Cameron (2009) reference in
  `randomise()`.
* Added `CITATION.cff` and `.zenodo.json`. Every release is archived on
  Zenodo, <https://doi.org/10.5281/zenodo.6135962>.

ClimMobTools 1.8.2 (2025-11-26)
=========================

* Housekeeping improvements

* Fixes an error in `exportMeasuredTraits()` that occurred when no measured trait
  variables (ending in `"_a"`, `"_b"`, or `"_c"`) were present in the dataset. The
  function now returns a valid empty `CM_df` object instead of failing during the
  binding step.

ClimMobTools 1.8 (2025-11-14)
=========================

### NEW FEATURES

* Added a suite of data-export functions to simplify extraction of structured ClimMob project outputs:

  - `exportBlockData()`
  - `exportMeasuredTraits()`
  - `exportTrialMetadata()`
  - `exportTricotRanks()`
  - `exportVariablesDescription()`

These functions provide direct access to commonly used data structures in ClimMob projects, improving workflow efficiency for analysis and reporting.

### IMPROVEMENTS

* Internal codebase updated to support new export functions and maintain consistency across all data-handling utilities.
* Minor enhancements in internal helper functions for data parsing and formatting (no behavioural changes).

ClimMobTools 1.6.1 (2025-07-07)
=========================

### BUG FIXES

* Fixes an issue in handling column names with the overall characteristic. 


ClimMobTools 1.6 (2025-07-06)
=========================

### CHANGES IN BEHAVIOUR

* The `as.data.frame.CM_list()` method now defaults to pivot.wider = TRUE, returning a wide-format data frame.
* The `as.data.frame.CM_list()` method has a validation line to only coerce to data.frame objects with more than 1 data point.

### IMPROVEMENTS

* Re-factored internal code structure for improved readability and performance. Introducing modular helper functions to support the `as.data.frame.CM_list()` method, improving code clarity and reusability
  - `.replace_multichoice_codes()`
  - `.handle_geolocation_columns()`
  - `.replace_rankings()`
  - `.decode_assessments()`
  - `.merge_package_info()`
  - `.clean_column_names()`
  - `.drop_odk_system_fields()`
  - `.reorder_columns()`
  - `.safe_extract()`
* Enhanced column name cleaning logic when `as.data.frame.CM_list()` tidynames = TRUE, producing more consistent and informative names.
* Restructured column ordering in the output to prioritize project, package, and registration variables.
* Simplified logic for reshaping and labelling assessment variables, removing the dependency on `.set_long()` when pivot.wider = TRUE.
* Reordered output columns to prioritize key identifiers (`project`, `package`, `registration`, and assessments).

### BUG FIXES

* Fixed an issue where geolocation columns containing only missing values (e.g., `_longitude`, `_latitude`) would lead to the final data frame having zero columns. These are now removed conditionally and safely.

ClimMobTools 1.5 (2025-03-31)
=========================

### CHANGES IN BEHAVIOUR

* `getProjectsCM()` adds a new variable in the output `project_code` that will represent the previous `project_id`. The new variable `project_id` will represent the id from the ClimMob server database not the id from the user list of projects. 

ClimMobTools 1.4 (2025-01-15)
=========================

### BUG FIXES

* Fixes issues in vignetted building reported by CRAN.

ClimMobTools 1.2 (2024-01-25)
=========================

### BUG FIXES

* Improves indexing of technologies aliases in `ClimMobTools:::as.data.frame()`

ClimMobTools 1.1 (2023-11-28)
=========================

### BUG FIXES

* Fix an issue in `.smart.round()` to handle `NA` in the `randomize()` function  

ClimMobTools 1.0 (2023-11-10)
=========================

### BUG FIXES

* Fix an issue in `randomize()` to allocate blocks 


ClimMobTools 0.4.6 (2022-08-11)
=========================

### IMPROVEMENTS

* Adds the function `getTraitList()`
* Fix the call in `getProjectsCM()` to adapt to the new version of ClimMob

ClimMobTools 0.4.5 (2022-02-14)
=========================

### IMPROVEMENTS

* Add argument `userowner =` to  `getDataCM()` to specify the owner of a given ClimMob project
* Fix API call `getProjectsCM()`


ClimMobTools 0.4.3 (2021-11-20)
=========================

### BUG FIXES

* Fix an issue in `randomise()` to check for unbalanced designs
* Remove dependency to "PlackettLuce" and "climatrends" to avoid errors in CRAN check for Windows


ClimMobTools 0.4.2 (2021-11-08)
=========================

### IMPROVEMENTS

* `randomise()` deals with unbalanced proportions of technologies, meaning that we can test a whole set of technologies even when not all have equal availability 
* `rmGeoIdentity()` is added to offer an approach to remove geographical identity of participants
* `rankTricot()` builds a PlackettLuce rankings using the tricot data 


ClimMobTools 0.3.9 (2021-04-12)
=========================

### IMPROVEMENTS

* New function `getProjectProgress()` returns the progress in a given project

### BUG FIXES

* Fix the function to set the URLs for alternative servers in ClimMob


ClimMobTools 0.3.7 (2021-03-22)
=========================

### IMPROVEMENTS

* Method for `as.data.frame()` now handles ClimMob data without the assessment info.
* `as.data.frame()` decodes values from categorical variables
* `as.data.frame()` decodes ties in the ranking data 
* Handle alternative server addresses

ClimMobTools 0.3.5 (2020-05-08)
=========================

### CHANGES IN BEHAVIOUR

* Imports 'PlackettLuce' and 'climatrends' by default
* Use `httr::RETRY()` instead of `httr::GET()` as suggested by Anna Vasylytsya
* A `print()` method is added
* New integration with the 'testing' server enabling to gather data from this server with the argument `server`
* Minor changes in documentation

ClimMobTools 0.3.2 (2020-03-16)
=========================

### CHANGES IN BEHAVIOUR

* Migrating functions from **ClimMobTools** to **gosset** and **climatrends**. ClimMobTools will keep only the functions exclusively related to the 'ClimMob' platform. Other functions are transferred to **gosset** and **climatrends** to provide a better environment for data handling, analysis and visualization.
* Retain function `getDataCM()`, `getProjectCM()`, `randomise()` and `seed_need()`
* Changes in package description
* A S3 method `as.data.frame()` is provided to coerce CM_list into a data frame
* Internal functions for pivoting data.frames to avoid dependencies
* Change license to MIT

CliMobTools 0.2.8
=========================

### IMPROVEMENTS

* `temperature` and `rainfall` now deals with one single lonlat point 

CliMobTools 0.2.7
=========================

### IMPROVEMENTS

* Update `build_rankings` to work with the new implementations of PlackettLuce v0.2-8 

### CHANGES IN BEHAVIOUR
* Argument "grouped.rankings" is replaced by "group" in `build_rankings`


CliMobTools 0.1.0
=========================

* GitHub-only release of prototype package.
