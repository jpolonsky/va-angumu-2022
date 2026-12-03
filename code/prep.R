# Builds the de-identified analysis files read by the public code release
# (github.com/jpolonsky/va-angumu-2022), from this project's internal data store. It is copied into that
# repository as code/prep.R, where it documents how the released files are derived; it cannot run there.
#
# Inputs (all in this project):
# - output/data/prep/analysis_data.rds (code/prep/01_prep_analysis_data.R): the 340 VA records with the
#   clinician-coded cause, the record linkage to baseline deaths (look-up table, reviewed fuzzy, household
#   and reviewed matches, link swaps) and the second-interview flags.
# - code/manuscript/00_cohort_manuscript.R: health area backfilled from the linked death.
# - output/data/analysis/validation_status_records.csv and validation_new_deaths.csv
#   (code/manuscript/00_validation_status_manuscript.R): validation status of each reported death, derived
#   by record matching of the follow-up visit, which uses first names and GPS and so stays internal.
# - The baseline death and household sheets, the crosswalk, the WHO 2022 VA export and the clinician-review
#   export in data/.
#
# Released files (written to output/data/public/):
# - deaths.csv: the 438 deaths reported at baseline.
# - va_records.csv: the 340 VA records, linked or not, with the fields the analysis uses.
# - va_openva.csv: the openVA (WHO 2016) input for the analytic VA records, converted from the WHO 2022
#   instrument with code/functions_va.R (CrossVA's odk2openVA_v141 without its Id10120 duration rule).
#
# Identifiers become integers that keep the C-locale sort order of the originals; household codes keep the
# order of the household keys the bootstrap resamples, so the seeded resamples are unchanged. Names, free
# text, GPS, interviewer fields and Kobo/REDCap metadata are dropped.

options(java.parameters = "-Xmx8g")
pacman::p_load(here, janitor, readxl, CrossVA, openVA, stringi, tidyverse, tidytable)
source(here("code/functions_va.R"))
source(here("code/functions.R"))

out_dir <- here("output/data/public")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

prep_path <- here("output/data/prep/analysis_data.rds")
prep_dep_files <- here(c(
 "code/functions.R",
 "code/prep/01_prep_analysis_data.R",
 "data/2022_WHO_Verbal_Autopsy_instrument_20221212_code_anonym.xlsx",
 "data/VerbalAutopsiesAngum-FinalData_DATA_LABELS_20231107.xlsx",
 "data/20220426_FormulaireMDA_Survey1_final_clean_v8_Deces_v2_AS.xlsx",
 "data/20241223_ALL_DC_VA.xlsx"
))
stopifnot("analysis_data.rds is stale: rerun code/prep/01_prep_analysis_data.R" = !cache_is_stale(prep_path, prep_dep_files))
d_prep <- readRDS(prep_path)
source(here("code/manuscript/00_cohort_manuscript.R"))

code_id <- \(x) match(x, sort(unique(x), method = "radix"))
strip_cause_code <- \(x) x |> stringr::str_remove("^[0-9.&-]+\\s*") |> stringr::str_trim()
survey_labels <- c(
 `1` = "Malaria/anaemia", `2` = "Cough/respiratory", `3` = "Diarrhoea/vomiting", `4` = "Measles",
 `5` = "Malnutrition", `6` = "Oedema", `7` = "Accident", `8` = "Violence",
 `9` = "Complications during delivery", `99` = "Other", `-1` = "Does not know"
)

# Reported deaths ---------------------------------------------------------

validation <-
 read_csv(here("output/data/analysis/validation_status_records.csv"), show_col_types = FALSE) |>
 dplyr::transmute(b_index = baseline_death_index, health_area, validation_status = status, status_family, baseline_interview_date)

baseline_deaths <-
 here("data/20220426_FormulaireMDA_Survey1_final_clean_v8_Deces_v2_AS.xlsx") |>
 read_excel(sheet = "ALL_DCD") |>
 clean_names() |>
 dplyr::transmute(
  b_index = index, b_hh = menage_index,
  date_of_death = as.Date(date_dcd),
  sex = dplyr::if_else(sexe3 == 1, "male", "female"),
  age_years = age_in_year,
  self_report_cause = unname(survey_labels[as.character(cause_deces)])
 )

# The crosswalk lacks baseline death 440 and has one row without `_index` (household 1320, no date of
# death) whose sex and age do not match it; that row's follow-up fields are attributed to death 440, as in
# the analysis. Dates of death come from the baseline sheet, which equals the crosswalk on the other 437.
crosswalk <- read_excel(here("data/20241223_ALL_DC_VA.xlsx"), sheet = "Feuil1", .name_repair = "unique_quiet")
reasked_labels <- c(
 "Malaria et/or anemia" = "Malaria/anaemia", "Cough(aonda) and/or repiratory problem" = "Cough/respiratory",
 "Diarhea(ichakaya) and/or vomitting(knok)" = "Diarrhoea/vomiting", "Malnutrition_Marasma" = "Malnutrition",
 "oedema" = "Oedema", "Accident" = "Accident", "Complication during delivery" = "Complications during delivery",
 "Does not know" = "Does not know", "Other" = "Other", "Diabète" = "Other"
)
crosswalk_fields <-
 crosswalk |>
 dplyr::transmute(
  b_index = dplyr::coalesce(`_index`, setdiff(baseline_deaths$b_index, `_index`)),
  reasked_cause = unname(reasked_labels[CauseDC_v2])
 )
stopifnot(
 "every re-asked answer must map to a survey category" = all(is.na(crosswalk$CauseDC_v2) | crosswalk$CauseDC_v2 %in% names(reasked_labels)),
 "crosswalk and baseline must hold the same 438 deaths" = setequal(crosswalk_fields$b_index, baseline_deaths$b_index)
)

deaths <-
 baseline_deaths |>
 dplyr::left_join(validation, by = "b_index") |>
 dplyr::left_join(crosswalk_fields, by = "b_index")
stopifnot(nrow(deaths) == 438, !anyNA(deaths$status_family), !anyNA(deaths$b_hh))

# VA records --------------------------------------------------------------

va_raw <-
 here("data/2022_WHO_Verbal_Autopsy_instrument_20221212_code_anonym.xlsx") |>
 read_excel(guess_max = 5000) |>
 dplyr::transmute(
  `_id`,
  va_date_of_death = as.Date(stringr::str_sub(as.character(Id10023), 1, 10)),
  interview_date = as.Date(Id10012),
  form_start_date = as.Date(start),
  submission_date = as.Date(`_submission_time`)
 )

clinician_export <- read_excel(here("data/VerbalAutopsiesAngum-FinalData_DATA_LABELS_20231107.xlsx"), .name_repair = "minimal")
redcap_col <- \(code) clinician_export[[which(stringr::str_starts(names(clinician_export), stringr::fixed(paste0("(", code, ")"))))]]
clinician_review <-
 tibble::tibble(
  `_id` = clinician_export$id,
  coder1_cause = strip_cause_code(redcap_col("Id10503")),
  coder2_cause = strip_cause_code(redcap_col("Id10512")),
  coder1_certainty = redcap_col("Id10505"),
  coder1_narrative = redcap_col("Id10506"),
  final_cause_recorded = !is.na(redcap_col("Id10520"))
 )

# Unlinked VA records that are not second interviews are classed by ruling (`unlinked_rulings`: VA of a
# death first recorded at the revisit, or pending review, by record id); every other unlinked record has no
# accepted candidate.
source(here("code/public/unlinked_va_rulings.R"))

va <-
 df_va_all |>
 tibble::as_tibble() |>
 dplyr::left_join(va_raw, by = "_id") |>
 dplyr::left_join(clinician_review, by = "_id") |>
 dplyr::left_join(unlinked_rulings, by = "_id") |>
 dplyr::mutate(
  unlinked_class = dplyr::case_when(
   va_linked ~ NA_character_,
   va_second_interview ~ "Second interview",
   !is.na(unlinked_class) ~ unlinked_class,
   .default = "No candidate"
  ),
  clinician_cause = dplyr::na_if(strip_cause_code(cod_smol), ""),
  hw_malaria = as.character(Id10435) %in% "yes" &
   stringr::str_detect(stringr::str_to_lower(dplyr::coalesce(as.character(Id10436), "")), "palu|malaria")
 )
stopifnot(nrow(va) == 340, !anyDuplicated(va$`_id`), !anyNA(va$va_date_of_death[va$va_linked]))

# Household codes ----------------------------------------------------------

# Bootstrap clusters are household keys as character strings (a record with no household is its own
# cluster). The codes follow the sorted keys, so the clusters resample in the same order.
va_key <- dplyr::if_else(!is.na(va$index_hh), as.character(va$index_hh), paste0("singleton_", va$`_id`))
death_key <- as.character(deaths$b_hh)
all_keys <- sort(unique(c(va_key, death_key)), method = "radix")
stopifnot(
 "C-locale order of the household keys must equal the session's factor order" =
  identical(levels(factor(va_key)), intersect(all_keys, va_key)) &&
   identical(levels(factor(death_key)), intersect(all_keys, death_key))
)

# Released files ----------------------------------------------------------

va_id <- code_id(va$`_id`)
death_id_of <- \(b_index) match(b_index, sort(unique(deaths$b_index), method = "radix"))

deaths_out <-
 deaths |>
 dplyr::transmute(
  death_id = death_id_of(b_index),
  household = match(death_key, all_keys),
  health_area, sex, age_years, date_of_death, baseline_interview_date,
  self_report_cause, reasked_cause, validation_status, status_family
 ) |>
 dplyr::arrange(death_id)

va_out <-
 va |>
 dplyr::transmute(
  va_id = va_id,
  death_id = death_id_of(crosswalk_index),
  link_type = self_report_link_type,
  second_interview = va_second_interview,
  unlinked_class,
  household = match(va_key, all_keys),
  health_area = as,
  age_grp_va = as.character(age_grp_va),
  age_grp5 = as.character(age_grp5),
  sex = as.character(Id10019),
  Id10104 = as.character(Id10104), Id10109 = as.character(Id10109), Id10110 = as.character(Id10110), Id10114 = as.character(Id10114),
  clinician_cause, coder1_cause, coder2_cause, coder1_certainty, coder1_narrative, final_cause_recorded,
  fever = as.character(Id10147), hw_diagnosis = as.character(Id10435), hw_malaria,
  date_of_death = va_date_of_death, interview_date, form_start_date, submission_date
 )
stopifnot(
 "linked records must point to reported deaths" = all(va_out$death_id[!is.na(va_out$death_id)] %in% deaths_out$death_id),
 "VA identifiers keep the order of the openVA input identifiers" = identical(order(va_out$va_id), order(va$meta.instanceID))
)

# openVA input for the analytic cohort, in the analysis order. The conversion works record by record, so
# converting the cohort at once equals converting each age group, as the fits do.
openva <- convert_odk_2022(df)
by_group <- split(df, df$age_grp_va) |> purrr::map(\(g) as.data.frame(convert_odk_2022(g)))
stopifnot(
 "conversion must not depend on the records converted with it" =
  all(purrr::imap_lgl(by_group, \(g, nm) isTRUE(all.equal(g, as.data.frame(openva)[as.character(df$age_grp_va) == nm, ], check.attributes = FALSE))))
)
openva$ID <- as.character(va_id[match(df$`_id`, va$`_id`)])

write_csv(deaths_out, file.path(out_dir, "deaths.csv"), na = "")
write_csv(va_out, file.path(out_dir, "va_records.csv"), na = "")
write_csv(openva, file.path(out_dir, "va_openva.csv"), na = "")

# Deaths listed at the follow-up visit, attributed to no reported death, in the recall period: a fixed value
# in the public code, since the follow-up records are not released.
new_deaths <- read_csv(here("output/data/analysis/validation_new_deaths.csv"), show_col_types = FALSE)
message("Deaths first recorded at the revisit, in the recall period: ", sum(new_deaths$e10_in_recall_window %in% TRUE))
