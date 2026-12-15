# Minimum R version: move from 4.2.0 to 4.3.0

Status: bage changes done on `dev` (2026-12-16); rvec and poputils to follow at their next releases. GitHub issue: #137.

## Need

bage, rvec and poputils all declare `R (>= 4.2.0)`, and test it in
CI with R 4.2.2. The only known user of R 4.2 has moved to R 4.5.0,
so supporting R 4.2 no longer serves anyone.

The R 4.2.2 CI job now fails on every push to bage `dev`. The cause
is an old version of Matrix, not bage itself:

- Current Matrix (1.7-x) requires R >= 4.4, so R 4.2.2 is stuck
  with the Matrix that shipped with it, 1.5-1.
- With Matrix 1.5-1, `Matrix::sparseMatrix()` fails in
  `make_matrix_perm_agesex_from_front()` (R/mapping-matrices.R).
  The error is "assignment of an object of class "numeric" is not
  valid for @'Dim'". Two tests fail: `generate()` for `SVD_RW` and
  for dynamic SVD priors with `con = "by"` and `n_by = 1`
  (test-bage_prior-methods.R:10673 and 11041).

Every other CI job passes. They are release on macOS, Windows and
Ubuntu, devel, and oldrel-1 (4.5).

## Proposed cutoff: R 4.3.0

R 4.3.0 (April 2023) is the right cutoff. R 4.4.0 would gain nothing
concrete.

**What R 4.3.0 brings that the packages use.** The `matrixOps` group
generic lets S3 classes define `%*%`. rvec registers
`matrixOps.rvec` only on R >= 4.3.0. bage works around its absence
with `rvec_matmult()`. All of the packages' version-dependent code
exists because of this one feature (see "Code to remove").

**What R 4.4.0 would add.** Nothing the packages need:

- `%||%` in base. rlang already provides it.
- Matrix 1.7. bage uses only long-standing Matrix features.

**Coverage.** R 4.6 is the current release. With a 4.3.0 cutoff, the
packages support the current release and three before it. The
tidyverse supports the current release and four before it, which
would still include 4.2. A 4.3.0 cutoff is slightly stricter than
the tidyverse, but covers every R a user is likely to have.

**Dependencies.** No current CRAN dependency of bage, rvec or
poputils requires more than R 4.4. The exception is Matrix 1.7, which
users of R 4.3 don't get: R 4.3 has Matrix 1.6-5 at most. Raising
the cutoff to 4.3.0 therefore leaves bage running with Matrix 1.6.

## Matrix on R 4.3

On R 4.3, users have the Matrix that shipped with their R. That is
1.5-4 with R 4.3.0, and up to 1.6-5 if they have updated. The
failure above may also occur with Matrix 1.5-4 or 1.6.x. This is
not yet tested. Two steps make bage safe whatever Matrix is
installed:

1. Fix the cause. `make_matrix_perm_agesex_from_front()` probably
   passes a double where Matrix 1.5 expects an integer (`j`, or a
   dimension computed from it). Coerce it with `as.integer()`. Check
   the other `sparseMatrix()` calls in R/ for the same pattern.
2. Test it. Replace the R 4.2.2 CI job with R 4.3 (the latest 4.3.x
   patch release). If 4.3 still fails with its Matrix, consider
   requiring `Matrix (>= 1.6-0)` in `Imports` as well.

## Code to remove

### bage

- `rvec_matmult()` (R/util.R): replace its calls with `%*%`. There
  are 45 calls in R/forecast.R, R/make-outputs.R and
  R/bage_prior-methods.R, and 28 in two test files. This works with the
  current rvec (1.0.5), which registers `matrixOps.rvec` on
  R >= 4.3.0. It needs no new rvec release.
- Tests of `rvec_matmult()` (tests/testthat/test-util.R:1356–1370),
  including the `skip_if(getRversion() < "4.3.0")`.
- DESCRIPTION: `R (>= 4.2.0)` becomes `R (>= 4.3.0)`.
- .github/workflows/R-CMD-check.yaml: the `4.2.2` job becomes `4.3`.
- NEWS: one entry under a heading for changes to requirements.

No vignette, example or C++ code depends on the R version.

### rvec

- R/zzz.R: delete `.onLoad()` (conditional registration of
  `matrixOps.rvec`) and `.onAttach()` (startup message on R < 4.3.0).
- R/matrixOps.R: register `matrixOps.rvec` in NAMESPACE as an ordinary
  S3 method (`@exportS3Method base::matrixOps`). Delete the
  `getRversion()` check in the method. That check's error message
  also has a typo: "4.30".
- Help for `rvec-matrix-mult`: drop "provided that the version of R
  in use is version 4.3.0 or higher", and drop the `if
  (getRversion() >= "4.3.0")` wrapper in the example.
- tests/testthat/test-matrixOps.R: drop the `skip_if()`.
- DESCRIPTION, CI workflow and NEWS, as for bage.

### poputils

There is no version-dependent code. Only DESCRIPTION, the CI workflow
and NEWS change.

## Strategy for the three packages

The order of changes doesn't matter for correctness. A package may
require a later R than its dependencies, but not an earlier one in
practice. bage requiring 4.3.0 while rvec and poputils still allow
4.2.0 is valid. So:

1. **bage first, on `dev`, now.** These changes fix bage's red CI and
   need no new version of rvec or poputils. They go out in the
   bug-fix CRAN release.
2. **rvec and poputils at their next ordinary release.** Don't make
   a release just for the R version. CRAN asks for releases to be
   spaced out, and a version bump alone isn't worth a submission. The
   rvec 1.0.5 now on CRAN works with bage on R >= 4.3 as it is. Until
   then, drop the R 4.2.2 job from their CI, or move it to 4.3, so
   that their CI stays green and tests the versions users will have.
3. **Bump DESCRIPTION, CI and NEWS together in each package.** That
   way the declared minimum and the tested minimum never disagree.
4. **Raising rvec's minimum doesn't oblige bage to require a newer
   rvec.** bage's `rvec (>= 1.0.0)` can stay until bage needs
   something new from rvec.

## Later cutoffs

Revisit when a package needs a feature from a later R, or when the
CI job for the minimum version starts failing because a dependency
has moved on. Matrix requiring R 4.4 is the first sign of the
latter. Test the declared minimum in CI (as a pinned version, such
as `4.3`), so that drift shows up as a failing job, not as a user's
bug report.
