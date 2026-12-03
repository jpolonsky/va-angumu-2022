# Re-asked cause at the follow-up visit: Table 2 (panel B), and the agreement between the baseline and
# re-asked answers (Results).

pacman::p_load(tidyverse)

source("code/functions.R")

dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)

deaths <- read_deaths()

# Paired deaths with a re-asked cause; households are those of the VA records.
reasked <-
  read_paired() |>
  left_join(deaths |> select(death_id, reasked_cause), by = "death_id") |>
  filter(!is.na(reasked_cause)) |>
  mutate(reasked_survey = factor(reasked_cause, levels = survey_categories))

# Agreement between the baseline and re-asked answers --------------------------

# Households here are those of the reported deaths.
between_visits <-
  deaths |>
  filter(death_id %in% reasked$death_id) |>
  mutate(baseline = factor(self_report_cause, levels = survey_categories), reasked = factor(reasked_cause, levels = survey_categories))

agreement_between_visits <-
  bootstrap_ci(between_visits, agreement_statistic("baseline", "reasked", survey_categories)) |>
  filter(metric %in% c("individual_agreement", "kappa")) |>
  mutate(
    n_agree = sum(between_visits$baseline == between_visits$reasked),
    p_baseline_malaria_anaemia = mean(between_visits$baseline == "Malaria/anaemia"),
    p_reasked_malaria_anaemia = mean(between_visits$reasked == "Malaria/anaemia")
  )
write_csv(agreement_between_visits, "output/tables/reasked_between_visits.csv")

# Agreement of each answer with clinician coding (Table 2, panel B) ---------------

subsets <- c("all" = "all paired deaths with a re-asked cause", "specific" = "clinician-coded cause has a specific category")
answers <- c(reasked_survey = "Re-asked cause", respondent_survey = "Baseline answer, same deaths")
subset_data <- \(age_grp, subset) reasked |> stratum(age_grp) |> (\(x) if (subset == "specific") filter(x, clinician_specific) else x)()
# Agreement only in the subset defined by the reference standard
metrics_for <- \(subset) if (subset == "all") c("individual_agreement", "kappa") else "individual_agreement"

reasked_agreement <-
  expand_grid(age_grp = age_groups, subset = names(subsets), answer = names(answers)) |>
  pmap(\(age_grp, subset, answer) {
    x <- subset_data(age_grp, subset)
    n_agree <- sum(as.character(x[[answer]]) == as.character(x$clinician_survey))
    bootstrap_ci(x, \(d) agreement_statistic("clinician_survey", answer, survey_categories)(d)[metrics_for(subset)]) |>
      mutate(age_grp = age_grp, subset = subset, answer = answers[[answer]], n_agree = n_agree, .before = 1)
  }) |>
  list_rbind()

reasked_difference <-
  expand_grid(age_grp = age_groups, subset = names(subsets)) |>
  pmap(\(age_grp, subset) {
    statistic <- \(d) {
      agreement_statistic("clinician_survey", "reasked_survey", survey_categories)(d)[metrics_for(subset)] -
        agreement_statistic("clinician_survey", "respondent_survey", survey_categories)(d)[metrics_for(subset)]
    }
    bootstrap_ci(subset_data(age_grp, subset), statistic) |>
      mutate(age_grp = age_grp, subset = subset, answer = "Difference, re-asked minus baseline", .before = 1)
  }) |>
  list_rbind()
write_csv(bind_rows(reasked_agreement, reasked_difference), "output/tables/reasked_agreement.csv", na = "")

table2b <-
  bind_rows(reasked_agreement, reasked_difference) |>
  mutate(
    cell = case_when(
      metric == "kappa" ~ est_ci(estimate, lower, upper, 2),
      answer == "Difference, re-asked minus baseline" ~ paste0(pct_ci(estimate, lower, upper), " pp"),
      .default = paste0(pct_ci(estimate, lower, upper), "; ", n_agree, "/", n_deaths)
    ),
    Metric = paste0(answer, ", ", if_else(metric == "kappa", "Cohen's kappa", "individual agreement, %"), " (95% CI), ", subsets[subset]),
    row = match(subset, names(subsets)) * 100 + match(metric, c("individual_agreement", "kappa")) * 10 + match(answer, c(answers, "Difference, re-asked minus baseline"))
  ) |>
  select(row, Metric, age_grp, cell) |>
  pivot_wider(names_from = age_grp, values_from = cell) |>
  arrange(row) |>
  select(Metric, `All ages` = All, `Under 5 years` = under5, `5 years and older` = `5plus`)
write_table(table2b, "table2b")

# Where the additional agreements of the re-asked cause fall (Results) ------------

agreement_type <- \(answer, clinician) {
  case_when(
    as.character(answer) != as.character(clinician) ~ NA,
    clinician == "Other" ~ "Other-Other",
    clinician == "Does not know" ~ "Does not know-Does not know",
    .default = "Specific category"
  )
}
additional_agreements <-
  age_groups |>
  map(\(age_grp) {
    x <- stratum(reasked, age_grp)
    tibble(
      age_grp = age_grp,
      reasked = agreement_type(x$reasked_survey, x$clinician_survey),
      baseline = agreement_type(x$respondent_survey, x$clinician_survey)
    ) |>
      pivot_longer(-age_grp, names_to = "answer", values_to = "agreement_type") |>
      filter(!is.na(agreement_type)) |>
      count(age_grp, answer, agreement_type) |>
      pivot_wider(names_from = answer, values_from = n, values_fill = 0) |>
      mutate(additional = reasked - baseline)
  }) |>
  list_rbind()
write_csv(additional_agreements, "output/tables/reasked_additional_agreements.csv")
