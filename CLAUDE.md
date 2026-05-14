# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project purpose

`rlib.lbs` is the maintainer's **personal research utilities package** — a collection of R helpers reused across research projects. It is not intended for CRAN; APIs evolve to fit the maintainer's day-to-day workflow.

At the time of writing the package is still being bootstrapped:

- `DESCRIPTION` declares the intended `Imports:` (data.table, rlang, purrr, stringr, box) and `Suggests:` (testthat, devtools), but `Authors@R` and `License` are still placeholders — fill these with `usethis::use_mit_license()` (or `use_gpl3_license()`) and a real `person(...)` before any release.
- `NAMESPACE` is empty apart from the roxygen2 header.
- `R/` contains no source files yet.
- No `tests/`, `man/`, `vignettes/`, or `README.md`.

When adding a new dependency, use `usethis::use_package("<pkg>")` rather than editing `DESCRIPTION` by hand — it keeps the Imports list sorted and validated. Prefer `@importFrom pkg fn` only when the function is used many times in one file; otherwise reach for `pkg::fn` to keep call sites explicit.

## Dependencies

Declared (intended) runtime and dev dependencies:

| Package      | Role |
|--------------|------|
| `data.table` | Primary data-frame engine — prefer over base/tibble for performance |
| `rlang`      | Tidy evaluation, error signalling (`abort`/`warn`), defusing |
| `purrr`      | Functional iteration (`map`/`reduce`/`pluck`) |
| `stringr`    | String manipulation (preferred over base regex) |
| `box`        | Modular code loading (see note below) |
| `testthat`   | Unit tests (Suggests) |
| `devtools`   | Local development (Suggests) |

### `data.table` + `rlang` interaction

These two NSE systems do not compose automatically. Inside `dt[i, j, by]`, **do not** use `{{ var }}` / `!!sym(var)` — those are tidy-eval forms and `data.table` will not see them. Use `data.table`'s own idioms (`get(var)`, `mget()`, `..var`, `eval(parse())`) or pass column names as strings and reference via `..`. Reserve `rlang` quoting for non-`data.table` code paths (S3 methods, validation helpers, etc.).

### `box` note

If the project uses `box::use(./module)` for internal organisation, the same `R/*.R` files can be loaded **two different ways**: by `devtools::load_all()` (as package exports) and by `box::use()` (as modules). Keep this in mind:

- Functions intended as `box` modules should not rely on package-level side effects (e.g. `.onLoad` setting options).
- Avoid `library()` / `require()` inside source files; let `DESCRIPTION` and `box::use()` handle imports.

## R package workflow

`DESCRIPTION` declares `Roxygen: list(markdown = TRUE)`, so all exported functions must be documented with roxygen2 markdown tags (`@export`, `@param`, etc.). The standard development loop:

```r
devtools::load_all()      # reload changes interactively
devtools::document()      # regenerate NAMESPACE + man/ from roxygen comments
devtools::test()          # run testthat suite (once tests/ is added)
devtools::check()         # full R CMD check (use before any release/commit)
devtools::install()       # install into the current library
```

To run a single test file once `tests/testthat/` exists:

```r
devtools::test_active_file("tests/testthat/test-<name>.R")
# or
testthat::test_file("tests/testthat/test-<name>.R")
```

After editing roxygen comments, **always** run `devtools::document()` before committing — `NAMESPACE` and `man/*.Rd` are generated artifacts and must stay in sync with the source.

## Naming convention

The package name `rlib.lbs` follows the pattern `rlib.<initials>` (lbs = the maintainer's initials). Treat this as a personal/utility R package rather than a public library; APIs can change freely until a real version is cut.
