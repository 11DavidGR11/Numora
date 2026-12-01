# Numora — development

This folder is not distributed. The application itself is `../../Numora`, which
is self-contained. Its root keeps only what a user needs: `Abrir Numora.bat`,
`README.md`, `LICENSE`, the folder icon (`desktop.ini`), `www/` and
`ejemplos/`. All the code, with `app.R` and `run.R`, is in `Numora/R/`, as
are `DESCRIPTION`, `CITATION.cff` and `versiones_paquetes.tsv`; the quick guide,
`README.en.md` and `CHANGELOG.md` are in `Numora/manuales/`.

```
tests/testthat/     automated tests (testthat, or the minimal built-in runner)
tests/simulation/   simulation study of the statistical engine
tests/fixtures/     sample packages of the biotracker-numora-v1 contract
herramientas/       scripts that rebuild what Numora ships: the Excel and CSV
                    examples of Numora/ejemplos (make_bt_examples.R,
                    make_examples_t2a.R) and Numora/R/versiones_paquetes.tsv (versiones.R)
guia/               the source of the quick guide (Numora/manuales/) and its screenshots
PLAN_AMPLIACION.md  the plan of the statistical extensions (phases A-D)
```

## Checks

From the root of the repository (`My-Experiments`):

```bash
Rscript Developer/Numora/tests/run_tests.R
Rscript Developer/Numora/tests/simulation/validate_engine.R
```

The first runs the automated tests (with `testthat` if it is installed, with a
minimal built-in runner otherwise), each file in its own R process and several
at a time; `run_tests.R io refs` runs only the files whose name contains those
words, and `-j 1` one file at a time. The total also counts the tests skipped
because a package is not installed, and names the packages: a skipped test was
not run, so a green total with skips has not checked everything. The second is a
simulation study of type I
error, power, coverage and bias across 56 scenarios (about a quarter of an
hour with the default 1000 replicates on 24 cores; `--reps=`, `--cores=`,
`--scenario=S21,S22`); the rates of the last full run are kept in
`tests/simulation/results/`, explained in its `LEEME.md`.

## Git

Since 27-09-2026 this folder no longer has a `.git` of its own: the whole of
`My-Experiments` (BioTracker, Numora, MOSAIC and `Developer/`) is a single
repository, and `git status` is run from its root. All the exclusions are in the
root `.gitignore` (since 18-10-2026 also the ones of this folder, which had its
own); the earlier history was kept separately, outside the project.
