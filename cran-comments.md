## Update

This release fixes the problem reported by the CRAN team on 2026-12-02
(deadline 2027-01-11): the `\donttest{}` example of `borg_to_mlr3()` failed
under `--run-donttest`. `borg_cv` objects now store the number of rows that
the converter needs; the example runs and a test covers it.

The release also contains correctness fixes in several fold generators and
diagnostics, listed in NEWS.md.

## R CMD check results

0 errors | 0 warnings | 0 notes

## Test environments

* local: Windows 11 x64, R 4.6.1, `--as-cran --run-donttest`
* win-builder: R-devel, R-release
