## Test environments

* Local: Ubuntu, R 4.6.2
* GitHub Actions: macOS (release), Windows (release), Ubuntu (devel, release,
  oldrel-1)

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Notes for the reviewer

* Tests that compile 'Typst' source or render 'Quarto' documents are skipped on
  CRAN, because together they run for several minutes and depend on the 'Typst'
  version bundled with 'Quarto'. They run on GitHub Actions on Linux, macOS and
  Windows.
