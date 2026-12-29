## Test environments

* Local: Ubuntu, R 4.6.2
* GitHub Actions: macOS (release), Windows (release), Ubuntu (devel, release,
  oldrel-1)

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Notes for the reviewer

* Tests that compile 'Typst' or 'LaTeX' source, render 'Quarto' documents or
  open a browser are skipped on CRAN, because together they run for several
  minutes and depend on the versions of those programs. They run on GitHub
  Actions.
* 'inst/tex/topiclongtable.sty' is a LaTeX package by Paolo Brasolin under the
  MIT license. Its author is credited in Authors@R, and its license and
  copyright are in 'inst/tex/LICENSE' and 'inst/COPYRIGHTS'.
