# Memory checks: Valgrind and sanitizers

The files in this folder are small model fits that are run under
three memory checkers, to find errors in bage's C++ code (the TMB
template in `src/`):

- [Valgrind](https://valgrind.org/) (memcheck);
- clang's AddressSanitizer (ASAN);
- clang's UndefinedBehaviorSanitizer (UBSAN).

CRAN runs the same three checkers on packages after they are
accepted, and reports problems as "Additional issues" on the
package's check page, sometimes followed by an email asking for a
fix within a few weeks. Running the checkers before a submission
means CRAN's checks find nothing new.

`R CMD check` does not run these files, because it runs only the
test files at the top level of `tests/`.

## What each checker finds

| Checker | Finds | Slows R by |
|---|---|---|
| Valgrind | reads and writes outside allocated memory, use of uninitialised values, memory leaks | 20 to 50 times |
| ASAN | reads and writes outside allocated memory (heap, stack and globals), use after free | 2 to 3 times |
| UBSAN | undefined behaviour, such as integer overflow, invalid shifts, misaligned pointers, out-of-range casts | under 2 times |

Valgrind and ASAN overlap, but each finds errors the other misses:
Valgrind finds uninitialised values, and ASAN finds overruns of
arrays on the stack.

## What the tests cover

The tests check that fitting works under the checkers, not that
results are correct. Correctness is the job of `tests/testthat`.
Each test fits a small model with a different combination of
features, so that the main branches of the template are run:

| File | Features |
|---|---|
| `test-pois.R` | Poisson models: with and without exposure, dispersion, RR3, exposure data model |
| `test-binom.R` | binomial models: dispersion, RR3, undercount data model |
| `test-norm.R` | normal models: with and without weights, noise data model |
| `test-priors.R` | families of priors: random walks, damped random walks, seasonal and infant priors, AR priors with two coefficients, SVD priors, all with t-distributed innovations where they allow them |

`helper.R` builds the models.

Because Valgrind is slow, it runs only these files. The sanitizers
are fast enough to run the full test suite in `tests/testthat` as
well, which is closer to what CRAN does: CRAN runs the examples,
tests and vignettes.

## When to run them

- Before every CRAN submission.
- After any substantial change to `src/`, such as a new prior or
  data model in the template, or a change to how parameters are
  indexed.

When a release adds a prior, a data model, or an option that reaches
the template (such as `df` for t-distributed innovations), add a test
that exercises it to the file for its family (`test-priors.R` for
priors). The tests stay in the folder after the release, so that
every later check covers the feature too.

## How to run them

Run them on GitHub, through the workflow
`.github/workflows/valgrind.yaml`, which runs all three checkers, as
three jobs, in parallel. It runs only when triggered by hand. Either:

- on GitHub, go to Actions, then "valgrind and sanitizers", then Run
  workflow, and choose the branch; or
- from the package root, run:

  ```sh
  gh workflow run valgrind.yaml -R bayesiandemography/bage --ref dev
  gh run watch -R bayesiandemography/bage
  ```

A run takes one to two hours. Most of the time in the sanitizer jobs
goes on compiling bage's dependencies from source.

### Valgrind

The Valgrind job installs Valgrind and bage on Ubuntu, then runs:

```sh
R -d "valgrind --tool=memcheck --leak-check=full \
  --show-leak-kinds=definite,possible --errors-for-leak-kinds=definite \
  --track-origins=yes --error-exitcode=1" \
  -q -e 'testthat::test_dir("tests/valgrind")'
```

The job fails if Valgrind finds a memory error or a definite leak.
Possible leaks are listed in the log but do not fail the job. When it
fails, search the log for `Invalid read`, `Invalid write`,
`uninitialised` or `definitely lost` to find the report, and the
stack trace beneath it.

Expect a few "possibly lost" blocks (a few kilobytes in all) inside
TMB's `tmb_core.hpp`: in the constructor of `objective_function`, and
in `pushParname()`. They come from Eigen's aligned allocation, which
keeps a pointer into the middle of each block, and from TMB objects
that are freed by finalizers, which may not run before R exits. They
are not leaks in bage. A "possibly lost" report elsewhere, or one
that grows with the number of fits, is worth investigating.

### Sanitizers

The sanitizer jobs run in R-hub's `clang-asan` and `clang-ubsan`
containers, in which R is built with the sanitizers, as in CRAN's
checks, and packages are compiled with them. Each job installs bage's
dependencies and bage, then runs this folder and `tests/testthat`.
Leak detection is turned off (`ASAN_OPTIONS=detect_leaks=0`), as in
CRAN's checks, since Valgrind covers leaks.

The job fails if a test fails, or if the log contains
`ERROR: AddressSanitizer` or `runtime error:`. ASAN stops R at the
first error; UBSAN reports each error and carries on. Search the log
for those strings to find the report, and the stack trace beneath it.

### On your own machine

Valgrind does not run on macOS with Apple Silicon, and R must be
built with the sanitizers for them to work. To run the checks on
your own machine, use a Linux system or container: for Valgrind, the
command above, from the package root, with bage installed; for the
sanitizers, R-hub's containers (`ghcr.io/r-hub/containers/clang-asan`
and `ghcr.io/r-hub/containers/clang-ubsan`).
