## Submission

This is a new submission.

MRIcrotome draws figures from 3D volumes such as MRI scans, with grid
graphics. It is the plotting partner of the RMINC package (on GitHub), but
it does not depend on it: it draws plain R arrays.

## Test environments

* GitHub Actions: Ubuntu with R-devel, R-release, R-oldrel-1 and R 4.1;
  macOS and Windows with R-release.
* Local: Linux, R 4.6.2.
* win-builder (R-devel): TO DO before submission.
* macOS builder: TO DO before submission.

## R CMD check results

0 errors | 0 warnings | 1 note

* checking CRAN incoming feasibility ... NOTE
  Maintainer: 'Jason Lerch <jason.lerch@sickkids.ca>'
  New submission

## Notes for the reviewers

* `R/sysdata.rda` (653 KB, xz-compressed, version 2) holds four aligned
  98 x 117 x 80 (2 mm isotropic) human pediatric MRI volumes derived from
  the NIHPD Objective 2 asymmetric templates (`nihpd_obj2_asym_minc2`,
  <https://www.bic.mni.mcgill.ca/ServicesAtlases/NIHPD-obj2>, Fonov et al.
  2009 and 2011). The templates are distributed under the permissive
  `LicenseRef-HPND-MNI` licence; the full copyright and permission notice is
  in `inst/COPYRIGHTS` (referenced from `DESCRIPTION`). `exampleVolumes()`
  returns these arrays for the examples, tests, and vignette. `data-raw/nihpd.R`
  (excluded from the build) shows how `R/sysdata.rda` is built from the MINC2
  templates with `RMINC` and `mincresample`.
* The examples write only to the current graphics device or to `tempfile()`.
