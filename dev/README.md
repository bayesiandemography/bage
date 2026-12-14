# dev

Development scripts that are not part of the package (excluded from
builds by `.Rbuildignore`). One folder per piece of work, named after
its spec in `spec/`.

- `rw-robust/`: validation of t-distributed random-walk innovations
  (see `spec/rw-robust.md`).
- `optimizer-fallback/`: a data set on which `fit()` fails with the
  default optimizer (see `spec/optimizer-fallback.md`).
