# Valgrind tests

These tests run small model fits under
[Valgrind](https://valgrind.org/) to find memory errors in bage's C++
code: the TMB template in `src/`. `R CMD check` does not run them,
because it runs only the test files at the top level of `tests/`.

## What they test for

Valgrind's memcheck tool reports:

- reads and writes outside allocated memory, such as an index past
  the end of a vector;
- use of uninitialised values;
- memory leaks (definite and possible).

The tests check that fitting works under Valgrind, not that results
are correct. Correctness is the job of `tests/testthat`. Each test
fits a small model (5 ages by 5 periods) with a different combination
of features, so that the main branches of the template are run:

| File | Model | Features |
|---|---|---|
| `test-pois.R` | Poisson | with and without exposure, dispersion, RR3, exposure data model |
| `test-binom.R` | binomial | dispersion, RR3, undercount data model |
| `test-norm.R` | normal | with and without weights, noise data model |

`helper.R` builds the models.

## When to run them

- Before every CRAN release. CRAN runs its own memory checks after
  a package is accepted, and a problem found there means a quick
  resubmission.
- After any substantial change to `src/`, such as a new prior or
  data model in the template, or a change to how parameters are
  indexed.
- When adding a feature that uses a new branch of the template, add
  a test here that exercises it.

## How to run them

Run them on GitHub, through the workflow
`.github/workflows/valgrind.yaml`. It runs only when triggered by
hand. Either:

- on GitHub, go to Actions, then valgrind, then Run workflow, and
  choose the branch; or
- from the package root, run:

  ```sh
  gh workflow run valgrind.yaml -R bayesiandemography/bage --ref dev
  gh run watch -R bayesiandemography/bage
  ```

The workflow installs Valgrind and bage on Ubuntu, then runs:

```sh
R -d "valgrind --tool=memcheck --leak-check=full \
  --show-leak-kinds=definite,possible --errors-for-leak-kinds=definite \
  --track-origins=yes --error-exitcode=1" \
  -q -e 'testthat::test_dir("tests/valgrind")'
```

The job fails if Valgrind finds a memory error or a definite leak.
Possible leaks are listed in the log but do not fail the job. A run takes much longer
than an ordinary check, because Valgrind slows R down by a factor of
20 to 50. When it fails, search the log for `Invalid read`,
`Invalid write`, `uninitialised` or `definitely lost` to find the
report, and the stack trace beneath it.

Expect a few "possibly lost" blocks (a few kilobytes in all) inside
TMB's `tmb_core.hpp`: in the constructor of `objective_function`, and
in `pushParname()`. They come from Eigen's aligned allocation, which
keeps a pointer into the middle of each block, and from TMB objects
that are freed by finalizers, which may not run before R exits. They
are not leaks in bage. A "possibly lost" report elsewhere, or one
that grows with the number of fits, is worth investigating.

Valgrind does not run on macOS with Apple Silicon. To run the tests
on your own machine, use a Linux system or a Linux container, and the
command above from the package root, with bage installed.
