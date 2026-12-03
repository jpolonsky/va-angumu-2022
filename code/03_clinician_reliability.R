# Reliability of clinician coding: Supplementary Table S7 (agreement between the two clinicians on the
# double-coded records, and characteristics of double-coded and single-coded records).

pacman::p_load(tidyverse)

source("code/functions.R")

dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)

analytic <- read_analytic()

coding <-
  analytic |>
  mutate(
    coding = case_when(
      !is.na(coder1_cause) & !is.na(coder2_cause) ~ "Double-coded",
      !is.na(coder1_cause) ~ "Single-coded",
      .default = "No first-coder code"
    ) |>
      factor(levels = c("Double-coded", "Single-coded", "No first-coder code"))
  )

# Supplementary Table S7a: agreement between the two clinicians ----------------

double_coded <-
  coding |>
  filter(coding == "Double-coded") |>
  mutate(
    across(c(coder1_cause, coder2_cause), \(x) map_cause(x, "clinician", "survey"), .names = "{.col}_survey"),
    across(c(coder1_cause, coder2_cause), \(x) map_cause(x, "clinician", "extended"), .names = "{.col}_extended")
  )
exact_causes <- sort(unique(c(double_coded$coder1_cause, double_coded$coder2_cause)))

clinician_agreement <-
  list(
    "Survey list (11 categories)" = agreement_statistic("coder1_cause_survey", "coder2_cause_survey", survey_categories),
    "Extended list (13 categories)" = agreement_statistic("coder1_cause_extended", "coder2_cause_extended", extended_categories),
    "Exact ICD-10-SMoL cause" = agreement_statistic("coder1_cause", "coder2_cause", exact_causes)
  ) |>
  imap(\(statistic, resolution) bootstrap_ci(double_coded, statistic) |> mutate(resolution = resolution, .before = 1)) |>
  list_rbind() |>
  filter(metric %in% c("individual_agreement", "kappa")) |>
  mutate(n_agree = if_else(metric == "individual_agreement", round(estimate * n_deaths), NA))
write_csv(clinician_agreement, "output/tables/clinician_agreement.csv", na = "")

table_s07a <-
  clinician_agreement |>
  mutate(cell = if_else(metric == "kappa", est_ci(estimate, lower, upper, 2), pct_ci(estimate, lower, upper))) |>
  select(resolution, metric, cell, n_deaths) |>
  pivot_wider(names_from = metric, values_from = cell) |>
  transmute(
    Resolution = recode(resolution, `Survey list (11 categories)` = "Survey's 11 categories"),
    `Double-coded records, n` = num(n_deaths),
    `Same category or cause, % (95% CI)` = individual_agreement,
    `Cohen's kappa (95% CI)` = kappa
  )
write_table(table_s07a, "table_s07a")

# Supplementary Table S7b: double-coded, single-coded and uncoded records -------

composition <-
  coding |>
  transmute(
    coding,
    `Health area` = if_else(health_area %in% c("Lanyi", "Ugodu-Zii"), "Lanyi or Ugodu-Zii", "Other health areas"),
    `Age group` = age_label[as.character(age_grp5)],
    `First coder's certainty` = str_to_sentence(coalesce(coder1_certainty, "Not recorded")),
    `First coder's rating of the narrative` = str_to_sentence(coalesce(coder1_narrative, "Not recorded")),
    `Final cause recorded` = if_else(final_cause_recorded, "Yes", "No")
  ) |>
  pivot_longer(-coding, names_to = "Characteristic", values_to = "Category") |>
  count(Characteristic, Category, coding, .drop = FALSE) |>
  complete(nesting(Characteristic, Category), coding, fill = list(n = 0)) |>
  mutate(n_group = sum(n), .by = c(Characteristic, coding))
write_csv(composition, "output/tables/clinician_coding_composition.csv")

table_s07b <-
  composition |>
  filter(Characteristic != "Final cause recorded") |>
  mutate(cell = n_pct(n, n / n_group), column = paste0(coding, " (n=", n_group, "), n (%)")) |>
  arrange(coding) |>
  select(Characteristic, Category, column, cell) |>
  pivot_wider(names_from = column, values_from = cell) |>
  arrange(
    match(Characteristic, c("Health area", "Age group", "First coder's certainty", "First coder's rating of the narrative")),
    match(Category, c("Under 5 years", "5 years and older", "High", "Low", "Adequate", "Inadequate")), Category
  )
write_table(table_s07b, "table_s07b")
