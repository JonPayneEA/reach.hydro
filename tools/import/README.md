# Moving pdmS7 into reach.hydro

This folder holds what `tools/import-pdms7.py` needs to move pdmS7 into reach.hydro. The script
is re-runnable, because pdmS7 is still changing. Your "go" is the freeze point.

## Decisions

| # | Decision |
|---|----------|
| 1 | pdmS7 replaces the original reach.hydro PDM wholesale. |
| 2 | pdmS7's git history is kept, by merging it (unrelated histories). |
| 3 | The package is `reach.hydro`. The name `pdmS7` is dropped, with no stub package. |
| 4 | The FEH, ReFH2 and FSR code stays in the package. It is secondary in documentation and ordering only. |
| 5 | The import is a pure lift of the code. The `pdmS7.*` options become `reach.hydro.*` and the `PDMS7_*` variables become `REACH_HYDRO_*`, with no fallback. HydroData dispatch for the new PDM entry points is the follow-up. |
| 6 | Preparation is done. The import runs when told to go. |
| 7 | Licence is MIT. The author is the Forecasting and Warning Team. |

## Order of work

1. **Now (done on this branch).** The old PDM tests are separated into `test-legacy-*.R`, so the
   import deletes whole files and edits no test by hand. DESCRIPTION and LICENSE carry the real
   metadata. `.Rbuildignore` covers `tools/`. The `design/` notes for the retired PDM are deleted. The templates in this folder are ready.
2. **Dry run, any time.** `python3 tools/import-pdms7.py --dry-run` runs the whole import in a
   throwaway clone, prints the preflight report and the static checks, and discards the clone.
3. **Go.** Stop merging to pdmS7. Run `python3 tools/import-pdms7.py` on a working branch. It makes
   six commits: the merge, the retirement of the old PDM, the package files, the rename, pkgdown.
4. **Verify on a machine with R.** See the checklist below.
5. **Archive pdmS7** with a pointer to reach.hydro, so the two never diverge.
6. **Follow-up.** Wire the `reach.io` adapters (`as_pdm_input()` and friends) to `sim_pdm()` and the
   calibration entry points.

## What the script checks before it merges

- the tree is clean and the branch is not `main` or `master`;
- the source is pdmS7;
- no top-level name is defined both in a reach.hydro file that stays and in pdmS7. `.onLoad` is the
  one known overlap, and the package-documentation template resolves it;
- every kept export has a definition in a kept file.

## What it checks afterwards (static, without R)

Every export is defined; `Collate` lists exactly the files in `R/`; no name is defined twice; the
old PDM files are gone; the compiled-code symbols in `R/cpp11.R` match `src/cpp11.cpp` and
`R_init_reach_hydro` exists; no `pdmS7` is left outside the built site, the lockfile, `NEWS.md`
and `tools/`.

None of this replaces R. The checks cannot see a broken example, a failed test or a namespace
that does not match the roxygen comments.

## Checklist after the import, on a machine with R

- [ ] `devtools::document()`, then look at the diff of `NAMESPACE` and `man/`
- [ ] `R CMD build .` then `R CMD check --as-cran` on the tarball
- [ ] the whole testthat suite, including the golden-file tests in `inst/golden`
- [ ] the pdmS7 test count before and after: nothing should be lost except the legacy files
- [ ] `pkgdown::check_pkgdown()`; rebuild the site, because `docs/` still holds the pdmS7 site
- [ ] `inst/examples/*.R` run, and the articles build
- [ ] compare a calibration against the last pdmS7 run: numbers should match to the golden tolerance
- [ ] the NEWS entry is written by the script; the version is pdmS7's (`--version` overrides it)
- [ ] search scripts, `.Rprofile`, `.Renviron` and CI for the old option and variable names

## Known things the script leaves alone

- `docs/` is pdmS7's built site and is not renamed. Rebuild it.
- `NEWS.md` keeps its history. A note at the top says to read `pdmS7` as `reach.hydro`.
- The `README.md` quick start for the old `pdm()` is replaced by pdmS7's README.
- The root-level notes from pdmS7 (`dev/roadmap.md`, `dev/validation.md` and so on) are not in
  `.Rbuildignore`, as in pdmS7. R CMD check will note them.
- Saved calibration logs and project folders may record `pdmS7`; the readers do not depend on it, but check.
