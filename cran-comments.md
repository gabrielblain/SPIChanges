# SPIChanges v0.4.0

## Minor Changes

- Replaced the `dglm` dependencies with `gamlss` and `gamlss.dist`.
- Removed non-ASCII characters.


## Test environments

- local macOS Tahoe 26.6.2, R 4.5.2
- win-builder, R-devel (2026-11-17 r90926 ucrt), x86_64-w64-mingw32

## R CMD check results

0 errors \| 0 warnings \| 0 note

# SPIChanges v0.3.0

## Minor Changes

- Replaced the `gamlss` and `gamlss.dist` dependencies with `dglm`.
- Implemented Gamma models using double generalized linear models.
- Replaced GAMLSS Gamma distribution calculations with base R Gamma functions.

## Test environments

- local macOS Tahoe 26.6.2, R 4.5.2
- win-builder, R-devel (2026-09-10 r90519), x86_64-w64-mingw32

## R CMD check results

0 errors \| 0 warnings \| 0 note

# SPIChanges v0.2.1

## Patch Changes

- improved `TSAggreg()` so that it can be computed before the end of the month.

## Test environments

- local Microsoft Windows, Platform: x86_64-w64-mingw32 (64-bit), R 4.5.1
- win-builder, R Under development (unstable) (2025-10-22 r88967 ucr)

## R CMD check results

0 errors \| 0 warnings \| 0 note

# SPIChanges v0.2.0

## Minor Changes

- Improves functions instructions.
- Add internal data file
- update Vignette

## Test environments

- local Microsoft Windows, Platform: x86_64-w64-mingw32 (64-bit), R 4.5.0
- win-builder, R Under development (unstable) (2025-06-05 r88281 ucrt)

## R CMD check results

0 errors \| 0 warnings \| 0 note

- The words 'Blain', 'nonstationary', 'al', and 'et' in the DESCRIPTION file are not misspelled.

## revdepcheck results

We checked 0 reverse dependencies, comparing R CMD check results across CRAN and dev versions of this package.

- We saw 0 new problems
- We failed to check 0 packages
