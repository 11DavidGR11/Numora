<div align="center">
  <img src="../www/logo.svg" width="84" alt="">
  <h1>Numora</h1>
  <p><strong>Group comparison, on your own computer.</strong></p>
  <p><a href="../README.md">Versión en español</a></p>
</div>

Numora takes a table of measurements and compares groups with an adaptive
engine: first the design and the experimental unit, then the question you want
answered, and only then the model. Every effect comes with its confidence
interval, multiplicity is corrected within hypothesis families, the robustness of
the result is always checked, and the application explains why each method was
selected and declares everything it did. The interface is available in English
and Spanish — switch language with the ES | EN buttons in the top bar, without
losing anything you have already entered.

Your data **never leaves your computer**: it is read from disk, processed in
memory, and only what you download yourself is written. No external services, no
telemetry, no content delivery network. Nothing is installed without asking you
first.

To get started, open the **quick guide**, `Guia rapida Numora.html` (in
Spanish), in this same folder: it walks through an analysis step by step with
screenshots. What changes in each version is in [CHANGELOG.md](CHANGELOG.md)
(in Spanish).

---

## ⚠️ First things first: what this does NOT apply to

It is the first thing you will see when you open it, and the most useful text
here. Numora is **not** for general random effects (a fixed block yes; the curves
of several units, below, yes), long time series, or multivariate
analysis.

In any of those cases Numora **would still produce a p-value**, and that number
would be wrong without looking wrong: the tests would run, the tables would fill
in, and nothing in the file would betray that the observations are not
independent. No validation rule can catch it, because the structure of an
experiment is not in its columns. You are the one who knows it.

It **is** for comparing independent groups on a numeric response, with one or
two categorical factors, even with unbalanced designs or small samples, also
set up in blocks (inocula, batches). It also estimates the slope
against a numeric dose and the correlation between responses, and
compares the **same units before and after** a change, or under several
conditions in turn, each with itself, also as a ratio on the log
scale for proportional changes. And it is for **describing the stages of one reactor** with a model of the
serial correlation between samplings: the result holds for that reactor, not
for others. With **three or more units per condition** followed over time,
it compares their **curves** (level and trend) with a mixed model; if the
curves bend, with the value of each unit.

It also analyses **counts, successes out of n trials and
categories** (Poisson, binomial, χ² or Fisher), **non-linear curves**
(four-parameter log-logistic with the EC50, Monod and modified Gompertz),
**covariates** (ANCOVA and multiple regression), **three factors** and
**censored values** with survival methods (Kaplan-Meier, Turnbull and
Peto-Peto). Step 4 has optional **complementary analyses** (Bland-Altman,
partial correlation, Friedman, two factors on ranks and Bayes factors), and
the **Plan** page works out, before the experiment, how many units you need.
A covariate and a third factor cannot be combined yet.

## Installation

You need **R 4.2 or later**, on Windows, macOS and Linux. Download it from
[cran.r-project.org](https://cran.r-project.org).

Copy the whole `Numora/` folder to your computer (from a USB stick, a shared
folder or the ZIP file you were given) and always work from that copy.

Numora needs these R packages. To install them yourself, open R (or RStudio)
and run this line once:

```r
install.packages(c("shiny", "bslib", "DT", "ggplot2", "car", "multcompView",
                   "readxl", "openxlsx", "jsonlite", "htmltools", "survival"))
```

You can also skip this step. Numora never installs anything without asking:
when you start it with `Abrir Numora.bat` or `R/run.R` and a package is missing
or too old, it says which one and asks whether to download it from CRAN. It only
does so if you answer yes; if you answer no, it changes nothing and shows the
line above. Numora does not look for updates on its own: contacting a repository
over the internet every time you open the application is precisely what it
avoids.

## Running it

**On Windows, with a double click:** open `Abrir Numora.bat`. A window with R
opens and Numora appears in your browser. Keep that window open while you work;
closing it closes Numora. Each application has its own window, so Numora and
BioTracker can be open at the same time.

The Numora folder carries its icon (`www/Numora.ico`, described in
`desktop.ini`). Windows only shows it when the folder is read-only and
`desktop.ini` is a system file, and copying or unzipping the folder loses
both, so `Abrir Numora.bat` sets them again on every start: the icon appears
after the first run (press F5 in Explorer if it does not). For a desktop
shortcut: right-click `Abrir Numora.bat` › Show more options › Send to ›
Desktop, then in the shortcut's Properties › Change Icon… pick
`www\Numora.ico`.

**In RStudio:** open `R/run.R` and press *Source*. This keeps the RStudio console
busy until the application stops. To run BioTracker alongside it, use *Source as
Background Job* (in the menu next to *Source*) or the double-click launcher.

**From a terminal**, inside the Numora folder:

```bash
Rscript R/run.R
```

Every way opens the application in your browser. To close it, close the tab and
stop R (or close the launcher's window).

## What your data must look like

Long format: **one row per observation**, one column per experimental factor
(with the level as a value, never one column per level) and one column per
response variable.

| sample_id | group | condition | time | measurement_1 | measurement_2 |
|-----------|-------|-----------|------|---------------|---------------|
| S001      | G1    | 4         | 1    | 51.2          | 22.8          |
| S002      | G1    | 4         | 2    | 53.7          |               |
| S003      | G2    | 10        | 1    | 60.1          | 25.4          |

A different number of observations per condition is fine, and so are empty
cells, as long as they are truly empty. CSV, TXT and Excel (`.xlsx`, `.xls`,
`.xlsm`) are accepted.

A CSV saved by **Excel in Spanish** (Windows-1252, ";" and decimal comma) is
read as it is: the encoding, the separator and the decimal mark (**Automatic**,
the default) come from the file itself, and a line below the controls says how
it was read. If it cannot be read, Numora names the file and the reason, and
does not leave the previous data on screen.

If you do not have a file to try it with yet, **Load an example (synthetic
data)** opens one of the bundled examples (in `ejemplos/`): three Excel for
Numora files exported by BioTracker and six generic CSV files.

**Large files.** The limit is **500 MB** per file. A larger one is rejected
before it is sent, with a message that gives its size and what to do: save
only the columns and rows you are going to analyse, or a CSV instead of an
Excel file. From **10 000 rows** on, the analysis runs in a second R process:
the page keeps responding, says "Analysing in the background" and opens the
Results by itself when it ends. If you change the data before it ends, that
result is discarded. With fewer rows everything works as usual, with its
progress bar.

## Data from BioTracker

### The Excel for Numora

Since BioTracker 2.4, the export for Numora is an **Excel for Numora** (sheets
`data`, `variables`, `notes` and `manifest`; in Spanish `datos`, `variables`,
`notas` and `manifiesto`) or a CSV with the data only. It is opened like any
other file, under **Data file**, and Numora recognises it by its fixed columns
(Sample, Experiment, Unit, Treatment, Role…; in Spanish Muestra, Experimento,
Unidad, Tratamiento, Papel…):

- the **Source** card says which experiment it comes from, which BioTracker
  version computed it and its SHA-256 fingerprint (from the `manifest` sheet);
  the report and the provenance record cite it;
- step 2 proposes the Unit column as the **experimental unit** (when several
  experiments reuse the same codes, an "Experiment · Unit" column that Numora
  adds), the Treatment as the **factor** when it has two levels or more
  (otherwise, with several experiments, the Experiment; never the Stage) and
  the Day as the **time**. Everything can be changed;
- each row is a sampling: with the Unit as experimental unit, the samplings of
  one unit do not count as replicates, and step 2 explains how to keep one
  value per unit: in step 3, the stability filter used as "Value of each
  unit", with the **BioTracker marks** (the "Steady state" and "Steady-state
  period" columns) or with **Steady periods** (the criterion of BioTracker: N
  consecutive samplings varying no more than X, 2% by default, and without a
  trend); each unit enters with the mean of its steady state (the last
  period, all of them or the n-th; one per stage with a Stage column). "Last
  observations" with 1 keeps the last sampling;
- each response takes its label and unit from the `variables` sheet (in the
  CSV, from its "Label (unit)" header) in tables, figures and the report;
- the "· state" columns are never offered as a response or a factor: a
  censored value (< LOD) is marked "< LOD" and goes through the censored-values
  card of step 2; an invalid one stays empty, and the other states
  (extrapolated, imputed…) are shown as information;
- the pseudoreplication warning and, when there is one, BioTracker's error
  stamp are shown in Data; the rows of the blanks (Role = Blank) are left out
  unless "Include the blanks" is ticked.

A positive control (the cellulose of a BMP test, with Role = Positive control)
validates the assay: it is never proposed as the reference of the comparisons.

Numora is not limited to BioTracker: CSV, TXT and Excel files from any source
are analysed in the same way. The `.zip` packages of the first versions of
BioTracker (`biotracker-numora-v1`) are no longer opened in Numora:
export the experiment again as an Excel for Numora.

## Limitations worth keeping in mind

The **About** page spells them all out, and it is worth reading in full before
your first analysis. The ones that most change how the results must be read:

* Rows with no value in the variable being analysed are dropped. Nothing is
  imputed.
* With very small groups no formal assumption test has any power: the analysis
  relies on the design, graphical diagnostics and robust inference, and the
  diagnostic confidence grade drops. Below three observations per group no test
  is interpretable.
* Outside their own designs (blocks, paired, curves, one reactor), repeated
  measures and random effects are not modelled. The
  identifier column names the **experimental unit**, and N is always the
  number of units, never the number of rows. If the identifier repeats you
  must classify the repetition: technical and biological replicates are
  averaged per unit, and repeated measures block the analysis. If the time
  changes within each identifier (the same bottle sampled several times),
  **"Curves"** are offered (from 3 units per condition); otherwise first build
  one value per unit (final value, maximum, rate, area under the curve), in
  BioTracker or by hand. Rows without an identifier are not units: they are left out of the
  analysis with a warning that says how many and which, and the report
  records it. If they come from merged cells in Excel (the identifier only in
  the first row of each unit), "Fill the identifier down" gives them the one
  of the row above in their condition, which is recorded too.
* Autocorrelation between consecutive observations is diagnosed, but not
  corrected.
* Observations may be excluded only for a documented quality-control reason,
  never because of the value of the response. A filter that depends on the
  response (the MAD criterion) can only be a sensitivity scenario. What is
  changed in Cleaning only counts once you press **Apply and continue**; until
  then, Analysis, Results and Export say so.
* The p-value correction is applied within each hypothesis family of a single
  run, not across runs and not across subsets.
* If you change the variables or an analysis option after running it, the
  results are withdrawn (with a notice) until you run it again, so a result
  that no longer matches the selection is never exported.
* **Gompertz with 3 bottles per group.** P, Rm and λ are corrected together,
  and with so few bottles that costs a lot of power: in the simulation, the
  power for P fell from 0.21 to 0.08 and for Rm from 0.30 to 0.15. A "no
  significant difference" says little there: read the intervals.
* **ANCOVA with 3 or 4 units per group.** The robust test (HC2 and HTZ)
  controls the error well with unequal variances, but when the most variable
  group is that small its type I error is about 6–7 % instead of 5 %. The
  Johnson-Neyman region and the comparisons at values of the covariate still
  use the classical t, which assumes equal variances.
* **The R script** redoes the effects, intervals, p-values and adjustments,
  but not the figures nor some diagnostics and warnings. The exact list is
  in the "limits" part of each section of the script and in Export.

## The six steps

| Step | What it does |
|------|--------------|
| 1 · Data | Reads the file and shows rows, columns, types, empty cells and a preview. |
| 2 · Variables | You assign a role to each column, including the experimental unit identifier, and classify any repetition it reveals. Only compatible columns are offered (the rule behind "Usable as factor" is explained below the table), and every problem is reported immediately. |
| 3 · Cleaning | *(Optional)* You decide which rows go in, always with a documented quality-control reason. The stability filter picks the steady state of each unit (steady periods with the criterion of BioTracker, BioTracker marks, last observations, consecutive change or MAD) and can be the value of each unit (the mean of its steady state), a sensitivity scenario or quality control. |
| 4 · Analysis | You choose the question (difference in means, trimmed means or a rank-based shift), the hypothesis family of each response and the options. With a second factor, the two-way analysis is the default when it is possible. Nothing is computed until you press **Analyse**. |
| 5 · Results | One card per variable, titled with its label and unit. It opens with the effect that answers the question (the contrast, each treatment against the control, or the pairs) with its CI and a single p, adjusted within its family; the global test, the unadjusted p, the permutation p and the robust analysis are under **Details**. Then "Why was this analysis selected?", tables, figures, diagnostics, sensitivity and provenance. |
| 6 · Export | Tables as CSV (**Excel in Spanish** or **Standard**; by default, the one of the interface language) and Excel, figures as PNG, PDF or SVG, a self-contained HTML report, a ready-to-paste methods paragraph and a machine-readable analysis record (JSON). |

The strip of circles at the top shows which step you are on, which are already
settled and which cannot be opened yet. You can click any of the available ones.

## What statistics it applies

The engine works in a fixed order, and no normality or variance test chooses the
method:

```
design → experimental unit → estimand → sample size and balance → diagnostics
       → primary model → effect + CI + p → multiplicity → sensitivity
       → interpretation
```

The **estimand** (the question you ask of the data) decides the model:

| Estimand | k = 2 | k > 2 | Pairwise |
|----------|-------|-------|----------|
| Difference in means (default) | Welch's t · mean difference, d with the average SD (d_av) | Welch's ANOVA · ω² | Games-Howell |
| Difference in 20% trimmed means | Yuen · AKP robust d | Heteroscedastic trimmed-mean ANOVA | Yuen + Holm |
| Rank-based shift | Mann-Whitney · Hodges-Lehmann shift, probability of superiority | Kruskal-Wallis · ε² | Mann-Whitney + Hodges-Lehmann, Holm (Dunn with an exact p when Mann-Whitney cannot reach α) |

* The rank-based tests compare whole distributions, not only their location.
  With unequal spreads **and** unequal group sizes their type I error drifts
  (about 0.10 instead of 0.05 in the validation study), so that combination
  lowers the confidence grade and the trimmed-mean estimand is suggested.
* The Hodges-Lehmann interval is the exact one (Bauer, 1972) with fewer than 50
  units per group, with its actual level and the same in any version of R:
  with 4 and 4 units it is a 97.1% interval, and with 3 and 3 there is no 95%
  interval. With ties the level is a lower bound ("at least X%").
* Every estimate and every effect size is reported **with its confidence
  interval**. Magnitude labels (small, medium, large) are optional and off by
  default.
* Shapiro-Wilk and Levene are reported **for information only**. The
  diagnostics that matter (skewness, extreme observations, influence, variance
  ratio) decide whether a robust sensitivity analysis is added and feed the
  **diagnostic confidence grade** (high, moderate, low), never the choice of test.
* Multiplicity is corrected **within hypothesis families**: Holm for the primary
  and secondary families, Benjamini-Hochberg for the exploratory one. With two
  groups, the intervals of the difference and of the effect size carry the same
  adjustment as the p-value (Bonferroni with Holm; FCR-adjusted with
  Benjamini-Hochberg), and the table gives their level. With three groups or
  more and several responses in a family with Holm, the pairs are also
  corrected across the responses: with means, each response at α/m
  (Games-Howell, with its simultaneous intervals at 1 − α/m); with trimmed
  means and ranks, each pair with its own test and Holm over every pair of
  the family, with Bonferroni intervals.
* **Rank-based pairs with small groups: Dunn's test.** With three groups or
  more and few units (three groups of 3, four of 4, five of 5), no
  Mann-Whitney pair with Holm can ever be significant. In those cases, and
  only in them, the pairs use Dunn's test (1964) on the ranks of all the
  units, with its **exact permutation p**, and Holm. The rule depends only on
  the sizes: Dunn is used when m × the smallest possible Mann-Whitney p is
  not below α. The table says so ("Dunn (Holm)"). With three groups of 2 not
  even Dunn can reach α, and a note says so.
* Every comparison comes with a **sensitivity analysis**: the alternative robust
  estimand (except with 4 units or fewer in the smallest group, where the 20%
  trimmed mean trims nothing, which is said), the extreme observations excluded, the full data (when quality-control
  exclusions were made) and the stability filter. Each scenario is classified as
  consistent, shifted or reversed.
* An optional **permutation-based sensitivity analysis** uses a studentized
  statistic (Welch, trimmed Welch or Kruskal-Wallis) and never replaces the
  primary model. When the groups are small it is exact (all the allocations,
  1680 for three groups of three) and reports the smallest p it can reach.
* **Against a control.** A reference level (one named like a control, or the
  first; never a positive control)
  makes every contrast read
  treatment − control. Instead of every pair, each treatment can be compared
  with it alone. With means and two treatments or more, the k − 1
  comparisons use the **maximum of the Welch |t|** (Dunnett-type; Dunnett,
  1955; Hasler & Hothorn, 2008): each treatment with its Welch t, and the
  adjusted p and the interval come from the distribution of the smallest
  Welch p of the family, computed with 20 000 replicates of a parametric
  bootstrap and the seed of the analysis ("Welch (Dunnett)" in the table).
  So the interval excludes zero exactly when the adjusted p is significant,
  and the intervals are narrower than Bonferroni's. With a single treatment
  it is Welch's t. Also the **percentage change** with its Fieller interval
  ("+18% [95% CI: 6%, 31%]") at the same level and, optionally, an
  **equivalence test** (TOST on the ratio, with Holm; margin ±10% of the
  control mean by default). The minimum detectable difference for the next
  trial is shown with the observed SD.
* **Very small groups** (n ≤ 4) are said, not hidden: the 20% trimmed mean
  trims nothing and is marked not applicable, a Hodges-Lehmann interval that
  does not exist is "not estimable with this n", the figures always show the
  units (box plots only from five per group), and the results open with the
  reminder that the interval, not the p-value, is the main information.
* With two factors: `y ~ A*B` with Welch-James tests (Johansen, 1980), which
  allow a different variance in each cell like the one-way Welch test (when
  that is not possible, for example with a cell of a single unit, the
  classical type III F, and it is said), cell means with CIs (not adjusted
  for the number of cells), simple effects and interaction contrasts; the
  partial η² is descriptive. The hypotheses are always type III: with
  unequal cells, each main effect compares the unweighted cell means. With
  several responses, the note "the interaction is significant" looks at the
  p-value already corrected across responses. If the one-factor analysis is
  run with a second factor, a warning says that it pools its levels.

In the results and in the report, **"Why was this analysis selected?"** spells
out each decision in plain sentences, for example:

> Welch's two-sample t-test was selected because the outcome is continuous, the
> observations were classified as independent, the target estimand is the
> difference in means, and the method does not require equal variances.

Above 5000 observations Shapiro-Wilk is not computed; nothing else changes,
because no assumption test decides the method.

### One reactor

A reactor sampled through several stages is one unit: its samplings are not
replicates, and consecutive samplings resemble each other. With **«One
reactor: describe its stages»** (step 2):

- **The model:** generalised least squares (`nlme::gls`) with the stage as
  the factor, continuous-time autocorrelation (CAR1) and one variance per
  stage.
- **The autocorrelation used:** with few samplings the estimated one comes
  out low and would give p-values that are too small. The intervals and
  p-values are computed with the highest one compatible with the data: the
  upper limit of its 75 % profile likelihood interval.
- **The safeguards:**
  - a stage with fewer than 3 samplings is left out of the contrasts; those
    contrasts say up to which correlation between consecutive samplings they
    would be significant (p < 0.05, uncorrected);
  - with a correlation between consecutive samplings above 0.95 there is no
    p-value;
  - the trend within each stage is measured.
- **The validation simulation:** two and three stages, 6 to 20 samplings per
  stage and a correlation between consecutive samplings of 0 to 0.8. The
  type I error stayed at or below 0.047 (a t-test on the samplings reached
  0.56) and the coverage at or above 0.94. A correlation of 0.85 to 0.95
  was checked separately: 0.032–0.062, compatible with 0.05. A 90 % profile
  gave the same and took away almost half of the power, so the 75 % stays
  (the model table says so). Details in
  `Developer/Numora/tests/simulation/fase_a/LEEME.md` and `nb10/LEEME.md`.
- **With 3 to 5 samplings per stage** (04-11-2026, `fase_a/fase_a_pocos.R`,
  also with samplings every one or two days; validated with 1000 series in
  `fase_a_pocos_app.R`): with two stages, the worst type I error was 0.036
  with 3, 0.041 with 4 and 0.065 with 5 (0.063 with 6), and the coverage
  stayed at or above 0.95 with 3. With 3 the power is
  minimal (a difference of 1 SD comes out significant at most 2 % of the
  time). That is why the minimum is 3.
- **Known limit:** with three stages, samplings every one or two days and a
  strong correlation (0.8), the familywise error reached 0.06–0.08, also
  with 6 and 8 samplings; each contrast on its own, at most 0.043.
- **What the result says:** every card carries **«Describes this reactor
  only»**. It says how much that reactor changed from one stage to another,
  not whether another reactor would respond the same way. The stage goes with
  its own period of time, so a difference can also come from a drift.

### Experiments in blocks

A BMP test repeated with three inocula, or bottles set up in two batches:
each batch moves all its units at once. With **Block** (step 2):

- **The model:** additive treatment + block, with HC2 robust standard errors
  and, for each contrast, the Bell-McCaffrey degrees of freedom (Bell &
  McCaffrey, 2002; Imbens & Kolesár, 2016; they have decimals). It is the
  analogue of Welch: it does not assume that every treatment and block varies
  equally, and with a single unit per cell it is not as conservative as HC3.
- **The comparisons:** every pair or against the control, with Holm or BH in
  their family and the intervals at the matching level.
- **The warnings:** with replicates in every cell, an F test says whether the
  effect changes from block to block. Numora also warns about incomplete
  blocks and about blocks with a single treatment, and refuses when block and
  treatment go together.
- **The validation simulation:** 2 to 4 blocks, 1 to 3 units per cell, block
  effects of 0 to 3 SD and one treatment or one block three times as
  variable. The familywise error stayed at or below 0.056 (0.050 with one
  unit per cell).
  - the classical additive model reached 0.078;
  - a GLS with one variance per treatment, 0.15.

  Details in `Developer/Numora/tests/simulation/fase_b/LEEME.md` and
  `na8/LEEME.md`.

### Dose–response and correlation

**Dose.** When the levels of the factor are numbers (0, 1, 2, 4 g/L), the
**«The factor is a numeric dose»** box of step 2 changes the question: how
much the response changes per unit of dose.

- **The slope:** that of the dose means, with each dose's own variance and
  Satterthwaite df, as Welch.
- **Is a line enough?** With four doses or more, a Welch-James test checks
  whether the means depart from it.
- **The validation simulation:** 4 and 5 doses, 2 to 5 units per dose.
  - The type I error of the slope was 0.03 to 0.05, and 0.06 to 0.08 with
    the SD growing five-fold along the doses. The classical line reached 0.18
    in that case, and Numora warns when it happens.
  - The lack of fit stayed at or below 0.054.

**Correlation.** The «Correlation between responses» module of step 4
measures whether two responses go together, one row per unit.

- **Spearman** with its interval (Fisher z with the variance of Fieller,
  Hartley and Pearson, 1957) and Holm across the pairs.
- **Pearson** beside it. In the simulation, the Spearman interval covered
  95 % from 8 units with normal or lognormal data; the Pearson one only 84 %
  with skewed data.

Details in `Developer/Numora/tests/simulation/fase_c/LEEME.md`.

### Before and after with ranks

With the rank estimand, the same units in two conditions are compared with
the Wilcoxon signed-rank test. Below 50 pairs, also **with ties or zero
differences**, the p-value is the **exact** one, conditional on the mid-ranks,
and the Hodges-Lehmann interval comes from inverting that same test. As the
distribution is discrete, the table gives the actual level of the interval,
equal to or above the requested one. Without ties or zeros it is the usual
exact test. With ties, the interval covers what it says (0.98–1.00 at 95 % in
the simulation, previously from 0.935), at the cost of some power with very
few pairs (`na12/LEEME.md`).

### Covariates and three factors

- **ANCOVA.** Each term (the group, the covariate, the interactions) is
  tested on the **type III** hypotheses with **HC2** standard errors and the
  approximate Hotelling T² of Pustejovsky & Tipton (2018), the **HTZ test**,
  which does not assume equal variances in the groups. The table says which
  test was used and keeps the classical type III F for the partial η². The
  adjusted means, the slopes and the comparisons between groups (the emmeans
  ones) use **HC2** with the Bell-McCaffrey degrees of freedom of each
  contrast. Whether the slopes are parallel is tested with a wild bootstrap
  (1999 replicates, fixed seed: the p-value repeats). When the robust fit is
  not possible (a unit with leverage 1), the classical type III F and t are
  used, with a warning.
  - **Unequal groups and unequal variances.** In the simulation, with groups
    of 3, 6 and 12 and the group of 3 three times as variable, the classical
    F rejected a true null 23 % of the time; the HTZ test, 6 %. Across all the
    scenarios it stayed between 0.039 and 0.071, and the pairs at most at
    0.064 (`ancova-hetero/LEEME.md`).
  - **What does not change:** the Johnson-Neyman region and the comparisons
    at values of the covariate still use the classical t.
- **Multiple regression:** type II F of each term (car::Anova), its
  coefficients with their interval and the VIF.
- **Three factors:** Welch-James; when that is not possible, the classical
  type III F.
- **Two factors with ranks (ATS):** the relative effects are the unweighted
  ones (Brunner et al., 2017), so they do not depend on the size of the cells
  (`na15/LEEME.md`).

### Non-linear curves and censored values

- **Modified Gompertz (P, Rm, λ).** The comparisons of the three parameters
  of a response form **a single family**: Holm (or BH in the exploratory
  family) over P, Rm and λ of every pair, with the intervals at that level.
  Before they were corrected together, with no real difference one of the
  three came out significant in 10–16 % of the trials; now, in 2–5 %. The
  price is power: with 3 bottles per group it is a lot (see
  [Limitations](#limitations-worth-keeping-in-mind)). A bottle that does not
  produce counts as P = 0 (`gompertz/LEEME.md`).
- **Censored values (Peto-Peto).** When the smallest group has fewer than 15
  units, the p-value of the Peto-Peto test, and that of each pair, is a
  **permutation** p of the labels: exact with two groups and up to 200 000
  allocations, otherwise Monte Carlo with 9999 permutations and the seed of
  the analysis. With more units, the asymptotic χ². The "p computed by"
  column says which one was used (`peto/LEEME.md`).

## Reproducibility

The report ends with a **provenance** table (application and package versions, an
MD5 fingerprint of the data file, the seed, the random number generator and the
options), and step 6 exports the whole analysis as a JSON record. The version
("Numora x.y.z") identifies a behaviour: what changes in each one is in
[CHANGELOG.md](CHANGELOG.md).

The JSON record holds **the results of every design** (one, two and three
factors, reactor, paired, curves, dose, correlation, blocks, categorical,
non-linear curves, ANCOVA, regression, censored values and each
complementary analysis), as numbers and codes only, the same in both
languages. It can be **reopened** in step 1: Numora restores the data, the
variables, the exclusions and the options, and recomputes the same results.

Export also gives a commented **R script** and the analysed data as CSV,
which redo the analysis without Numora, only with R, car and nlme, **in
every design**. Each design has an automated test that runs the script in a
second R process and compares its numbers with those of the application.
The script redoes the effects, intervals, p-values and adjustments; it does
not redo the figures, the sensitivity analysis, the autocorrelation nor some
diagnostics and warnings (for example, the Johnson-Neyman region). The exact
list for each analysis is in the "limits" part of its section of the script
and in the Export panel. The analyses are also checked against independent packages (WRS2, emmeans,
effectsize, survival, BayesFactor…) and against published examples, in the
tests only.

The statistical engine has been checked with an automated test suite and with a
simulation study of type I error, power, coverage and bias across 55 scenarios
(1000 replicates each), run with the same functions as the
application.

With two groups, the mean estimand (Welch) kept its type I error between 0.034
and 0.065 and its coverage between 0.935 and 0.966 (0.055 and 0.945 when the
hardest scenario, a small group with a threefold SD, was repeated with 5000
replicates; there Student's t rejected a true null 21% of the time). Trimmed
means drifted to 0.07-0.09 with a small, highly variable group. Ranks drifted
to 0.10-0.12 with unequal spreads and unequal sizes, which is why that
combination is flagged, and with three units per group they were
conservative. With one group of 3 among larger groups (3, 5, 8 and 12),
Welch's test and Games-Howell rejected too often: 0.07 and 0.08.

Five of the scenarios are the usual trial of three groups of three units, one
of them the control. There, the comparisons with the control kept their
familywise error between 0.031 and 0.041, the simultaneous coverage of the
differences and of the percentage changes stayed between 0.959 and 0.975, the
equivalence test declared equivalent a true change on or beyond the ±10%
margin in at most 2.9% of the replicates, and the exact permutation test
rejected a true null between 4.2% and 7.0% of the time. It is also a reminder
of how little three units can see: with treatments one and two SDs above the
control, at least one difference was detected in only 26% of the replicates.

With two factors, Welch-James kept the type I error between 0.025 and 0.06
(0.065 with one cell with a threefold SD and 3 units per cell, against 0.09 for
the classical F). The intervals of d_av, Hedges' g, the robust d and the
probability of superiority covered between 0.94 and 0.97 (0.93 for the last
one with 3 + 3), and the interval of d_av excluded zero exactly when the test
was significant, also in the Games-Howell pairs. Hodges-Lehmann with ties,
technical replicates averaged per unit, several responses with two groups and
censored values with a common limit kept their level. The details are in
`Developer/Numora/tests/simulation/results/LEEME.md`.

## Privacy

Your data does not leave this computer.

* The file is read from disk and processed in memory.
* Nothing is uploaded, cached, logged or sent anywhere.
* There are no external services, no telemetry, no analytics and no content
  delivery network: the HTML report is self-contained and opens offline.
* The application installs nothing without asking: a missing package is
  downloaded only if you answer yes when you start it.
* The only data shipped with it are synthetic (the examples of "Load an
  example"), and they are never loaded on their own.

## What is in the Numora folder

```
Abrir Numora.bat          start it with a double click (Windows)
README.md                 this document, in Spanish
LICENSE                   the licence
desktop.ini               the folder icon on Windows (set up by the launcher)
manuales/                 the documents to read:
  Guia rapida Numora.html   the quick guide, with screenshots (in Spanish)
  README.en.md              this document
  CHANGELOG.md              what changes in each version (in Spanish)
R/                        all the code: the statistical engine and the interface
R/run.R                   start it from here
R/app.R                   the application's entry point
R/pipeline.R              the whole analysis as one function, shared by app and tests
R/DESCRIPTION             the R version and the packages it needs
R/CITATION.cff            how to cite it
R/versiones_paquetes.tsv  the exact versions of R and the packages last checked
ejemplos/                 the examples of "Load an example" (synthetic data)
www/                      the emblem and the icon
```

Two rules keep the code readable, in case you want to change it:

1. **The statistical core never produces a finished sentence.** It returns
   numbers and language-neutral keys (test names, note keys, validation keys)
   that the table layer translates. That is why the bilingual interface
   duplicates not one line of logic, and why every statistical function can be
   tested from a plain R console.
2. **No module reaches into another.** They all read from and write to a single
   shared `reactiveValues`, and a module *asks* to navigate rather than
   navigating itself.

## How to cite it

The details for citing it (author, title, version and licence) are in
`R/CITATION.cff`, in the Numora folder. Also state the version, the seed and
the cleaning criterion you used — the application writes them for you in the
methods paragraph it exports in step 6, and the JSON record keeps all of them.

## Bugs and suggestions

Tell its author, David Garrido Rodríguez. If it is a bug, include what the **Analysis
warnings** tab says and, if you can, reproduce it with one of the
**examples** rather than with your own data: they are synthetic, so you share
nothing.

## Licence

**GPL-3.0-or-later** — see [LICENSE](../LICENSE).

It is the licence consistent with the dependencies: `shiny`, `car` and `DT`
are GPL, and an application that loads them at run time is normally
considered a derivative work. You may use, copy and modify it freely, including
commercially; if you redistribute a modified version, you must publish its
source under the same licence.
