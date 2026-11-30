# Long-term care need, family care, and disability trends in China, 2020–50: a modelling study

This code estimates dependence in activities of daily living (ADL), reported family care and future care need in China. It produces national and age-specific projections, within-survey comparisons and the numerical data behind the tables and figures. CHARLS supplies the projection baselines. CLASS and CLHLS are analysed separately.

## Requirements

The study used R 4.6.1 on Windows. `renv::restore()` installs the R packages recorded in the lockfile. The 2013 task comparison uses Python (tested with 3.14.7 and NumPy 2.5.4) for the county resampling sequence. The analysis uses CPU workers.

## Data

[CHARLS](https://charls.pku.edu.cn/), [CLASS](https://class.ruc.edu.cn/) and [CLHLS](https://opendata.pku.edu.cn/) provide access to registered users under their respective terms. Individual and household records are not redistributed here. [Harmonized CHARLS, version D](https://g2aging.org/) supplies the historical child-count comparison and the lunar calendar conversion. The public demographic schedules are based on [UN World Population Prospects 2024](https://population.un.org/wpp/), [DemoKin](https://cran.r-project.org/package=DemoKin) and the Chinese census. Education scenarios are from the [Wittgenstein Centre](https://dataexplorer.wittgensteincentre.org/wcde-v3/). [Input files and configuration keys](data/README.md) are listed by survey and release.

## How to run

From the repository root, the following commands restore the environment and create the local configuration:

```r
renv::restore()
file.copy("config/config_template.yml", "config/config.yml")
```

In the local configuration, the survey paths point to original releases; the private working directory is writable and outside the repository and survey directories. Education uses the CSV produced by `Rscript scripts/fetch_education.R PATH_TO_NEW_CSV`. After filling in the configuration, the entry point is:

```r
source("run_all.R")
```

The published intervals use `n_boot: 1000`; `n_boot: 50` runs the same analyses with shorter resampling. The seed defaults to 20260909 and can be changed in the configuration. The temporal Brier assessment uses its specified 300 draws. The number of workers does not determine the draw seed.

On a 16-logical-processor Intel Core Ultra X7 358H workstation with 32 GB RAM, the 1,000-draw run took about 42 minutes with six workers, and the 50-draw run about 14 minutes with four. These times include environment restoration and input preparation; other work shared the machine.

The distributed population, kin and spouse schedules stay fixed during resampling. Each has a separate preparation command, using paths in the same configuration:

```sh
Rscript scripts/prepare_population.R
Rscript scripts/prepare_kin.R
Rscript scripts/prepare_spouse.R
```

Each command writes its configured aggregate output. The default entry uses the three distributed schedules and independently computes the single-age kin series needed for the survey comparison.

## Code structure

| Manuscript item | Calculation | Main output(s) under `results/` |
|---|---|---|
| Main table; Figures 1, 4 | `02_projections.R`: annual need, care, rates and planning goals | `annual.csv`, `planning.csv`, education and trend projections; figure extracts |
| Figure 2; S6, S7 | Child regressions, marginal effects, out-of-time scoring, standardisation and sources | `child_*.csv`, `adjusted_care.csv`, `care_sources.csv`, `supplement.csv` |
| Figure 3; S33, S34, S35 | Separate within-survey comparisons, common age-sex standard population and annual changes | `survey_comparisons.csv`, `trend.csv`, `rate_grid.csv`, figure extracts |
| S1, S2 | `00_history.R`, `00_followup.R`, `01_prepare_samples.R`, supplementary sample descriptions | `prevalence.csv`, `supplement.csv` |
| S3, S4, S5; Figures S2, S3 | Age-sex prevalence, sources of family care and calibration | `age_prevalence.csv`, `care_by_wave.csv`, `supplement.csv` |
| S8, S9; Figure S4 | Observed and projected surviving children; census-anchored spouse availability | `supplement.csv`, demographic schedules, figure extract |
| S10, S11, S12, S13, S14, S15; Figures S5, S6, S7, S10 | Main and pooled baselines, annual and age-sex results, decomposition and planning | `annual.csv`, `age_sex.csv`, `decomposition.csv`, `composition.csv`, `planning.csv` |
| S16, S17; Figure S8 | Sensitivity projections and county-resampled intervals | `supplement.csv`, `figure_data/appendix_figureS8.csv` |
| S18, S19, S20, S21 | Severe dependence, task-specific helpers, residence and re-calibration | `supplement.csv` |
| S22, S23, S24, S25 | `03_prevalence_trends.R` and supplementary estimates: trends, dependent spouses, ADL bounds and age-specific child care | `prevalence.csv`, `trend.csv`, `supplement.csv` |
| S26, S27, S28, S29 | Follow-up fieldwork, care bounds, validation, family size and response models | `supplement.csv`, `child_model.csv`, `child_ame.csv` |
| S30, S31, S32; Figure S9 | Follow-up baseline projections and age-sex composition | `annual.csv`, `age_sex.csv`, `planning.csv`, `supplement.csv` |
| S36, S37, S38, S39 | `education_inputs.R`, education projections, prevalence paths and thresholds | `education*.csv`, `threshold.csv`, `rate_grid.csv`, `supplement.csv` |
| S40, S41 | `05_reported_help.R` and supplementary estimates: spouse linkage, helper types, external care gradients | `helpers.csv`, `supplement.csv` |
| Figure S1 | Projection structure | `figure_data/appendix_figureS1.csv` (connections, not estimates) |
| Main text and table note; supplementary method 17; notes to S6, S23 and S27 | `07_narrative_values.R`: population totals, fold changes, coverage differences, sample counts and the literature-search count | `narrative_values.csv` |

Scripts are in `scripts/`; `scripts/06_appendix.R` runs the supplementary analyses. Functions in `R/` implement the estimators and the demographic input calculations.

## Outputs

Counts in projection files are in millions; prevalences and coverage are percentages. A blank confidence limit denotes an unavailable or unreported interval. Each supplementary cell has a key: `panel` (table and successive subtable), `row` and `column` (one-based, including header rows), and `component`. Row zero denotes a table note. Counts, percentages and standard deviations in the same manuscript cell have separate components. Numeric results are exported before manuscript rounding. `results/figure_data/` contains plotting coordinates, not rendered figures.

## License

[MIT](LICENSE) applies to the code. The source datasets retain their providers' terms.

## Contact

Correspondence: the corresponding author of the manuscript

