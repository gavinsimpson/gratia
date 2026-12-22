## gratia 0.12.2

This update corrects several bugs in the 0.12.1 release of gratia.

## R CMD check results

On macOS Tahoe 26.7.3 (arm64) with R 4.6.2, `R CMD check --as-cran`
reported 0 errors, 0 warnings and 0 notes for gratia 0.12.2. Elapsed
times were 27 seconds for examples and 14 seconds for the CRAN tests
using two workers. The [visual tests and HGAM paper examples](https://github.com/gavinsimpson/gratia/actions/runs/50634538178)
passed separately on GitHub Actions.

All three Win-builder checks of gratia 0.12.2 on Windows Server 2022 x64
reported 0 errors, 0 warnings and 0 notes. On
[R-release (4.6.2)](https://win-builder.r-project.org/7C7uZVyru60j/00check.log),
examples took 78 seconds and tests took 60 seconds. Across the
[first](https://win-builder.r-project.org/PX8Zy2y98ViB/00check.log) and
[second](https://win-builder.r-project.org/2Yia96CB5cgB/00check.log)
R-devel runs, examples took 75 to 78 seconds and tests took 66 to 67 seconds.

On Windows and [Linux with R-devel](https://github.com/gavinsimpson/gratia/actions/runs/50634535242/job/156240694756),
GitHub Actions reported a separate NOTE about example output. Loading
glmmTMB printed a warning because it was built with TMB 1.9.25 and the
runners had TMB 1.9.27. The same NOTE appeared locally and disappeared
when the same tarball was checked with glmmTMB rebuilt against TMB 1.9.27.

## Reverse dependency checks

The [comparison with gratia 0.12.1](https://github.com/gavinsimpson/gratia/actions/runs/50634542503/job/156249227788)
found no regressions across six CRAN reverse dependencies. Five passed
cleanly. In both runs, gratia and galamm each had a compiled-code NOTE
because `nm` found no symbols in their shared libraries.

With `_R_CHECK_FORCE_SUGGESTS_=FALSE`, the checks ran without cmdstanr and
INLA for gdpar and without gurobi for smimodel. The checks did not cover
functionality that requires these packages.
