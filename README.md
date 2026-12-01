<div align="center">
  <img src="Numora/www/logo.svg" width="84" alt="">
  <h1>Numora</h1>
  <p><strong>Group comparison, on your own computer.</strong></p>
  <p><a href="https://doi.org/10.5281/zenodo.24720508"><img src="https://zenodo.org/badge/DOI/10.5281/zenodo.24720508.svg" alt="DOI 10.5281/zenodo.24720508"></a></p>
</div>

Numora is a local, bilingual (English and Spanish) Shiny application for
comparing groups of experimental units. It follows the design of the question
rather than the result of a pre-test: first the experimental unit, then the
estimand (difference in means, trimmed means or a rank-based shift), and only
then the model. Every estimate comes with its confidence interval,
multiplicity is corrected within hypothesis families, the robustness of each
result is checked, and the application explains why each method was selected.

Besides independent groups (Welch's t-test and ANOVA with Games-Howell, Yuen,
Mann-Whitney, Kruskal-Wallis), it handles two-factor designs (Welch-James
tests), blocks, numeric doses, repeated measures, growth curves of several
units, and **a single reactor through its stages** (generalised least squares
with continuous-time autocorrelation and one variance per stage). It reads the
"Excel for Numora" exported by BioTracker, and it is also the statistical
engine of BioTracker's *Statistics › Analysis* module.

Your data never leave your computer: they are read from disk and processed in
memory, with no external services and no telemetry.

## Run it

You need R (≥ 4.2) and the packages listed in `Numora/R/deps.R`. Numora never
installs anything without asking.

- **Windows:** double-click `Numora/Abrir Numora.bat`.
- **Any system:** from the `Numora` folder, run `Rscript R/run.R`, or open
  `R/run.R` in RStudio and press *Source*.

The full guide is in [`Numora/README.md`](Numora/README.md) (Spanish) and
[`Numora/manuales/README.en.md`](Numora/manuales/README.en.md) (English); the
quick guide with screenshots is `Numora/manuales/Guia rapida Numora.html`.
What changes in each version is in
[`Numora/manuales/CHANGELOG.md`](Numora/manuales/CHANGELOG.md).

## What is in this repository

```
Numora/                 the application
  R/                    the engine and the interface
  www/                  styles and icons
  ejemplos/             synthetic example data sets (no real experiment)
  manuales/             guides and change log
Developer/Numora/       how it was built and checked
  tests/testthat/       automated tests of the engine
  tests/simulation/     validation simulations (Type I error, coverage, power)
  herramientas/         scripts that rebuild the examples
  guia/                 sources of the quick guide
```

The folders keep the layout of the development repository, so every path
cited in the code, the change log and the simulation notes is valid here.

## Tests and validation

```
Rscript Developer/Numora/tests/run_tests.R
```

runs every test file from the root of this repository (several at a time;
`-j 1` for one at a time). The validation simulations are in
`Developer/Numora/tests/simulation/`, each folder with its `LEEME.md`
(Spanish): for example, `fase_a/` validates the comparison of the stages of a
single reactor. The workflow `.github/workflows/numora-tests.yml` runs the
tests on Linux on demand (*Actions › Pruebas de Numora › Run workflow*).

## Cite it

Numora is archived in Zenodo. Please cite the version you used:

- **Numora 2.0.0:** Garrido Rodríguez, D. (2026). *Numora: adaptive group
  comparison with estimation and sensitivity analysis* (version 2.0.0)
  [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.24720509
- **All versions** (always resolves to the latest):
  https://doi.org/10.5281/zenodo.24720508

GitHub shows the same reference as *Cite this repository*, from
[`CITATION.cff`](CITATION.cff). State the seed and the exclusion criteria you
used as well: Numora writes them into the methods paragraph and the analysis
record it exports.

## Licence

GPL-3.0-or-later: see [LICENSE](LICENSE).
