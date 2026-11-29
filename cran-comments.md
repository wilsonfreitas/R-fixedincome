## Resubmission

This is a resubmission. In this version I have:

* Added references for the parametric curve models to the Description field
  of DESCRIPTION, in the form authors (year) <doi:...>.
* Added \value to ggplot2-support.Rd and ggspotratecurveplot.Rd, describing
  the class and meaning of the returned objects.
* Removed \dontrun{} from the ggspotratecurveplot() example, which runs in
  less than 1 second.

I also replaced deprecated ggplot2 functions and arguments (aes_string(),
size for lines), added examples to the remaining exported functions, and
added the copyright holder role to Authors@R.

## Resubmission of an archived package

fixedincome was archived on 2024-08-25 because it did not use the suggested
package 'rb3' conditionally. This version fixes that: 'rb3' is no longer in
Suggests and the vignettes don't run 'rb3' code (they show it with
`eval = FALSE` and load saved data from `vignettes/*.rds`).

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission / Package was archived on CRAN: see above.
* Possibly misspelled words in DESCRIPTION: Siegel, Svensson. These are the
  names of the authors of the cited papers.

## Test environments

* Local: Ubuntu, R 4.5.2
* GitHub Actions: Ubuntu (R-devel, release, oldrel-1), Windows (release),
  macOS (release)
* win-builder: R-devel

## Reverse dependencies

There are no reverse dependencies on CRAN.
