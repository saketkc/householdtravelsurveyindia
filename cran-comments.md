## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Notes

* `mospiR` (Suggests) is not on CRAN; it is available from
  https://saketlab.r-universe.dev (declared in `Additional_repositories`).
  The package uses it only in `nhts_download()`, behind `requireNamespace()`.
* Examples and tests use a small bundled sample (`inst/extdata/sample`).
  The examples that download state and district boundaries are wrapped in
  `\donttest{}` and return `NULL` with a message when offline.
* The analysis articles need the full survey data, which MoSPI distributes
  after registration; they are on the package website only and are not
  part of the package.
