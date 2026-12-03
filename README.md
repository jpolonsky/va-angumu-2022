# va-angumu-2022

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24777856.svg)](https://doi.org/10.5281/zenodo.24777856)

Analysis code for a validation study nested in a retrospective mortality survey in Angumu health zone, Ituri province, Democratic Republic of the Congo (Epicentre and Médecins Sans Frontières Operational Centre Geneva). Households that reported a death at the baseline survey (March–April 2022) were revisited in October–December 2022 to validate each death and conduct a verbal autopsy (VA). The respondent-reported cause of death is compared with clinician-coded VA, and InterVA-5 and InSilicoVA (run through [`openVA`](https://cran.r-project.org/package=openVA)) are compared with clinician coding.

The scripts reproduce the tables, figures, supplementary tables and in-text results of the manuscript, in the order they appear:

| Script | Reproduces |
|---|---|
| `code/01_fit_algorithms.R` | InterVA-5 and InSilicoVA fits; InSilicoVA convergence diagnostics (Supplementary Methods, Algorithm settings) |
| `code/02_participants.R` | Figure 1 (flow), Table 1, Supplementary Tables S1, S1b, S1c (death validation, unlinked VA records), S3 (linkage) and S13 (eligibility window, death-to-VA interval) |
| `code/03_clinician_reliability.R` | Supplementary Table S7 (agreement between two clinicians on double-coded records) |
| `code/04_agreement.R` | Table 2 (panel A and the category distributions of panel C), Figure 2, Supplementary Tables S2 (map of causes to categories), S4, S5 (sensitivity and PPV), S6 (CSMF accuracy), S8 (alternative maps) and S12 (by sex) |
| `code/05_malaria_anaemia.R` | Table 2 (malaria/anaemia paired difference, panel C), Supplementary Table S9 (clinician-coded malaria alone; quantitative bias analysis) |
| `code/06_reasked_cause.R` | Table 2 (panel B, re-asked cause), agreement between the baseline and re-asked answers |
| `code/07_algorithms.R` | Table 3, Supplementary Tables S10 and S11, agreement between the algorithms, InterVA-5 with the low HIV setting (Supplementary Results) |

`code/functions.R` holds the map of causes to categories and the helpers shared by the scripts (household-clustered bootstrap, agreement and CSMF accuracy, table formatting). `code/prep.R` documents how the input files are built from the study team's internal data store, including the validation status of each reported death and the linkage of VA records to reported deaths; it cannot be run outside that store.

Values that are not tables or figures are written to `output/tables/` beside the tables: for example `participant_flow.csv` (cohort counts), `agreement.csv`, `algorithm_agreement.csv`, `reasked_between_visits.csv` and `insilicova_convergence.csv`.

## Running

Run the scripts in order from the repository root, with R 4.5 or later, Java (for InSilicoVA), the packages loaded at the top of each script installed, and the files in `data/` in place (see below). Outputs are written to `output/figures/`, `output/tables/` and `output/fits/`.

```
Rscript code/01_fit_algorithms.R
Rscript code/02_participants.R
Rscript code/03_clinician_reliability.R
Rscript code/04_agreement.R
Rscript code/05_malaria_anaemia.R
Rscript code/06_reasked_cause.R
Rscript code/07_algorithms.R
```

`01_fit_algorithms.R` fits InSilicoVA four times (50,000 iterations each, extended to 200,000 where the convergence check fails), which takes about 15 minutes; the later scripts read its top causes from `output/fits/top_causes.csv`. The published results used openVA 1.2.0, InterVA5 1.1.3 and InSilicoVA 1.4.2; every random step is seeded, so the same package versions reproduce them exactly. Intervals are household-clustered percentile bootstrap intervals with 10,000 resamples.

## Inputs

The data files are not included (see Data access).

- `data/deaths.csv`: the 438 deaths reported at baseline, with health area, household code, sex, age, date of death, the household's baseline interview date, the respondent-reported cause, the cause re-asked at the follow-up visit, and the derived validation status.
- `data/va_records.csv`: the 340 VA records, with the reported death each is linked to and the linkage step, second-interview and unlinked-record classes, age group, sex, the items that identify a VA-recorded stillbirth, fever and a health worker's malaria diagnosis, the clinician-coded causes (final, first and second coder, first coder's certainty and rating of the narrative), and the VA dates.
- `data/va_openva.csv`: the openVA (WHO 2016) input of the 272 VA records of the analytic cohort.

Identifiers are integers. Two values come from records not in these files and are entered as fixed values in `02_participants.R`: the counts of Annex 3 of the study report (Supplementary Table S1b), and the 31 deaths first recorded at the follow-up visit within the recall period (Results).

## Data access

Data used in this study are subject to restrictions arising from participant informed consent and privacy protections for identifying and potentially stigmatising health information, and cannot be deposited in a public repository. Anonymised individual-level data are available to qualified researchers upon request to the [Epicentre Data Sharing Committee](https://epicentre.msf.org/en/our-projects/study-data-access-request), which reviews all requests independently of the study authors in accordance with [Epicentre's Data Sharing Policy](https://epicentre.msf.org/sites/default/files/2020-02/Epicentre-Data%20Sharing%20Policy-EN-2020.pdf).

## Citation

If you use this code, please cite the manuscript and the code itself:

Polonsky J, Grout L, Mbengue MAS, Jakisa Uluba H, Incerti A, Ciglenecki I, Gignoux E. Respondent-reported cause of death compared with verbal autopsy in a conflict-affected setting, Ituri, Democratic Republic of the Congo: a validation study. Submitted to BMJ Global Health (citation details will be updated on publication).

Jonathan Polonsky. (2026). jpolonsky/va-angumu-2022: v1.0.0 [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.24777857

The DOI 10.5281/zenodo.24777856 always resolves to the latest archived version.

## Contact

Jonathan Polonsky, Geneva Centre of Humanitarian Studies, University of Geneva (jonathan.polonsky@unige.ch).
