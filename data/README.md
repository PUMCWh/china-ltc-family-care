# Obtaining and arranging the inputs

Individual survey files are held in private storage. The configuration uses the original release directories and a separate writable working directory. On Windows, YAML accepts forward slashes or single-quoted paths with backslashes.

| Configuration key | Files to provide |
|---|---|
| `demographics`, 2011, 2013, 2015, 2018, 2020 | Each entry is its wave's demographic background DTA in the full extracted release. The loader also reads health, family, roster, weight, interview and PSU modules, constructed child, parent and household-member files for 2011 and 2015, and the corresponding 2013 loops. The expected layout is in `scripts/history/survey_rosters.R` and `child_counts.R`. |
| `demographics`, 2021, 2022, 2023 | Each entry is an original `CHARLS-W6-YYYY.zip`. The three interview years form one follow-up. |
| `lunar_calendar` | The `lunar2solar.mmat` table distributed with the Harmonized CHARLS construction code by the [Gateway to Global Aging Data](https://g2aging.org/). |
| `class` | The 2014 individual DTA and the 2016, 2018, 2020 and 2023 individual SAV files from the [Chinese Longitudinal Aging Social Survey](https://class.ruc.edu.cn/). The 2023 filename may have a space before the extension. |
| `clhls` | Baseline records from the 2008, 2011 and 2014 longitudinal-release SAV files, and the dedicated 2018 cross-sectional SAV, from [CLHLS 1998–2018](https://doi.org/10.18170/DVN/WBO7LK); `CLHLS2021_released.dta` from the [2021 PKU release](https://doi.org/10.18170/DVN/UNYEL1). The paths identify the extracted publisher files. |
| `education_population` | China's age-, sex- and education-specific population for SSP1, SSP2 and SSP3, [Wittgenstein Centre version 3](https://dataexplorer.wittgensteincentre.org/wcde-v3/). The configuration key points to the CSV created by `Rscript scripts/fetch_education.R PATH_TO_NEW_CSV`. |
| `wpp_population` | Female and male WPP 2024 F01 single-age population workbooks, including estimates, medium and constant mortality. |
| `wpp_survival`, `wpp_fertility` | Both parts of each sex-specific WPP F06 period life table; the WPP single-year age-specific fertility workbook. |
| `wpp_bounds` | UN probabilistic projections, population by five-year age group for males and females, with lower and upper 95% sheets. |
| `census_marital` | 2020 Chinese census table B0503 (age, sex and marital status). |
| `harmonized_children` | Original Harmonized CHARLS D Stata release, including household-level living-son and living-daughter counts. |
| `kin_single_age` | Writable CSV destination for the optional kin preparation script. |
| `python` | Python executable with NumPy for the county multinomial draws. |
| `population`, `kin_schedule`, `spouse_schedule` | The default paths point to the aggregate files distributed below. |

[The 2011 CHARLS release](https://charls.pku.edu.cn/en/Data/a2011_CHARLS_Wave1__Baseline_.htm) lists separate constructed files. The [2013 release note, p. 1](https://charls.pku.edu.cn/en/data/Release2013.pdf) identifies the interview modules and constructed loops. The [2015 release page](https://charls.pku.edu.cn/sj/a2015nqgzzdc.htm) lists its constructed files separately too. The loaders use the published filenames and labelled survey codes.

## Aggregate inputs and attribution

`literature/pubmed_records.txt` contains the public article links returned in the archived PubMed search on 12 September 2026 (supplementary methods, section 17). The entry counts distinct publication records, not participants. The original export had a 1900 publication-date lower bound; a repeat with no database-era exclusion returned the same identifiers. PubMed reported that the quoted phrase "years lived caregiving" was not found.

- `public/population.csv`: United Nations, Department of Economic and Social Affairs, Population Division. *World Population Prospects 2024*, China, medium projection and population estimates. Extracted from the female and male F01 single-age workbooks; counts are persons, by year and sex, ages 65 to the open 100+ group (stored as 100). The extract changes the layout and units, not the estimates. Source: [World Population Prospects](https://population.un.org/wpp/). Licensed [CC BY 3.0 IGO](https://creativecommons.org/licenses/by/3.0/igo/).
- `public/kin.csv`: study-derived mean surviving sons and daughters and the equal-weight kin ratio, by age-sex cell and year, using demographic projections from [DemoKin](https://cran.r-project.org/package=DemoKin). These are demographic schedules, not observed family rosters.
- `public/spouse.csv`: study-derived, census-anchored proportion with a living spouse, by age-sex cell and year. Both family schedules are fixed inputs to the survey resampling. The separate preparation scripts reproduce the distributed schedules.
- CHARLS, Harmonized CHARLS, CLASS and CLHLS retain their release-specific terms for access, acknowledgement and sharing. The MIT licence covers the analysis code.

