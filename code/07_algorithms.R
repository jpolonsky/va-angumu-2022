# Computer-coded causes against clinician coding: Table 3, Supplementary Tables S10 and S11, agreement
# between the two algorithms, and InterVA-5 with the low HIV setting (Supplementary Results).

pacman::p_load(tidyverse)

source("code/functions.R")

dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)

algorithm_cohort <- read_algorithm_cohort()
n_label <- \(age, n) paste0(age_label[age], " (n=", n, ")")
methods <- c(respondent = "Respondent report", interva = "InterVA", insilicova = "InSilicoVA")

# Against clinician coding on the extended list (Table 3A, S11) and the 11 survey categories (S10).
# Respondents keep the 13 extended categories (an Oedema answer counts as disagreement); the algorithms
# use the 12 without Oedema. CSMF accuracy is chance-corrected against random allocation of the same deaths.
comparisons <- tribble(
  ~method, ~category_list, ~ref, ~alt, ~levels,
  "Respondent report", "Extended list", "clinician_extended", "respondent_extended", list(extended_categories),
  "InterVA", "Extended list", "clinician_algorithm", "interva_extended", list(algorithm_categories),
  "InSilicoVA", "Extended list", "clinician_algorithm", "insilicova_extended", list(algorithm_categories),
  "Respondent report", "Survey list", "clinician_survey", "respondent_survey", list(survey_categories),
  "InterVA", "Survey list", "clinician_survey", "interva_survey", list(survey_categories),
  "InSilicoVA", "Survey list", "clinician_survey", "insilicova_survey", list(survey_categories)
)

algorithm_agreement <-
  comparisons |>
  expand_grid(age_grp = age_groups) |>
  pmap(\(method, category_list, ref, alt, levels, age_grp) {
    x <- stratum(algorithm_cohort, age_grp)
    rows <- bootstrap_ci(x, agreement_statistic(ref, alt, levels[[1]], csmf = TRUE)) |> mutate(subset = "Algorithm cohort")
    # Where the clinician-coded cause has a survey category: agreement only
    if (category_list == "Survey list") {
      rows <- bind_rows(rows, bootstrap_ci(filter(x, clinician_specific), \(d) c(individual_agreement = mean(as.character(d[[ref]]) == as.character(d[[alt]])))) |>
        mutate(subset = "Clinician cause has a specific survey category"))
    }
    rows |> mutate(method = method, category_list = category_list, age_grp = age_grp, .before = 1)
  }) |>
  list_rbind()

# Agreement between the two algorithms on the extended list
inter_algorithm <-
  age_groups |>
  map(\(age_grp) bootstrap_ci(stratum(algorithm_cohort, age_grp), agreement_statistic("interva_extended", "insilicova_extended", algorithm_categories)) |>
    mutate(method = "InterVA vs InSilicoVA", category_list = "Extended list", subset = "Algorithm cohort", age_grp = age_grp, .before = 1)) |>
  list_rbind()

# InterVA-5 with the low HIV setting
interva_hiv_low <-
  age_groups |>
  map(\(age_grp) {
    x <- stratum(algorithm_cohort, age_grp) |> mutate(interva_low = map_cause(interva_hiv_low, "algorithm", "extended"))
    bootstrap_ci(x, agreement_statistic("clinician_algorithm", "interva_low", algorithm_categories, csmf = TRUE)) |>
      bind_rows(tibble(metric = "hiv_tb_share", estimate = mean(x$interva_low == "HIV/TB"), n_deaths = nrow(x))) |>
      mutate(method = "InterVA, low HIV setting", category_list = "Extended list", subset = "Algorithm cohort", age_grp = age_grp, .before = 1)
  }) |>
  list_rbind()

write_csv(bind_rows(algorithm_agreement, inter_algorithm, interva_hiv_low), "output/tables/algorithm_agreement.csv", na = "")

# Table 3A --------------------------------------------------------------------

table3_metrics <- tribble(
  ~metric, ~Metric, ~scale, ~digits,
  "individual_agreement", "Individual agreement, % (95% CI)", 100, 1,
  "kappa", "Cohen's kappa (95% CI)", 1, 2,
  "csmf_accuracy", "CSMF accuracy (95% CI)", 1, 2
)
table3a <-
  algorithm_agreement |>
  filter(category_list == "Extended list") |>
  inner_join(table3_metrics, by = "metric") |>
  mutate(cell = est_ci(scale * estimate, scale * lower, scale * upper, digits), `Age group` = n_label(age_grp, n_deaths)) |>
  select(metric, Metric, age_grp, `Age group`, method, cell) |>
  pivot_wider(names_from = method, values_from = cell) |>
  arrange(match(metric, table3_metrics$metric), match(age_grp, age_groups)) |>
  select(Metric, `Age group`, `Respondent-reported cause` = `Respondent report`, `InterVA-5` = InterVA, InSilicoVA)
write_table(table3a, "table3a")

# Table 3B: CSMFs by category ---------------------------------------------------

csmf <-
  list(Clinician = "clinician_algorithm", InterVA = "interva_extended", InSilicoVA = "insilicova_extended") |>
  imap(\(col, method) {
    bind_rows(mutate(algorithm_cohort, age_grp = "All"), mutate(algorithm_cohort, age_grp = as.character(age_grp5))) |>
      count(age_grp, category = .data[[col]], name = "n_deaths") |>
      complete(age_grp, category, fill = list(n_deaths = 0L)) |>
      mutate(method = method, n_total = sum(n_deaths), csmf = n_deaths / n_total, .by = age_grp)
  }) |>
  list_rbind()
write_csv(csmf, "output/tables/algorithm_csmf.csv")

table3b <-
  csmf |>
  select(age_grp, n_total, category, method, n_deaths, csmf) |>
  pivot_wider(names_from = method, values_from = c(n_deaths, csmf)) |>
  arrange(match(age_grp, age_groups), category) |>
  transmute(
    `Age group` = n_label(age_grp, n_total),
    Category = category,
    `Clinician coding, n (%)` = n_pct(n_deaths_Clinician, csmf_Clinician),
    `InterVA-5, n (%)` = n_pct(n_deaths_InterVA, csmf_InterVA),
    `InSilicoVA, n (%)` = n_pct(n_deaths_InSilicoVA, csmf_InSilicoVA),
    `InterVA-5 minus clinician coding, pp` = fmt(100 * (csmf_InterVA - csmf_Clinician)),
    `InSilicoVA minus clinician coding, pp` = fmt(100 * (csmf_InSilicoVA - csmf_Clinician))
  )
write_table(table3b, "table3b")

# Supplementary Table S10: the 11 survey categories ------------------------------

s10_rows <- tribble(
  ~subset, ~metric, ~Metric, ~scale, ~digits,
  "Algorithm cohort", "individual_agreement", "Individual agreement, % (95% CI)", 100, 1,
  "Algorithm cohort", "kappa", "Cohen's kappa (95% CI)", 1, 2,
  "Algorithm cohort", "share_other_other", "Both coded Other (counted as agreement), % (95% CI)", 100, 1,
  "Clinician cause has a specific survey category", "individual_agreement", "Agreement where the clinician-coded cause has a specific category, % (95% CI)", 100, 1,
  "Algorithm cohort", "csmf_accuracy", "CSMF accuracy (95% CI)", 1, 2
)
table_s10 <-
  algorithm_agreement |>
  filter(category_list == "Survey list") |>
  inner_join(s10_rows |> mutate(row = row_number()), by = c("subset", "metric")) |>
  mutate(cell = est_ci(scale * estimate, scale * lower, scale * upper, digits), `Age group` = n_label(age_grp, n_deaths)) |>
  select(row, Metric, age_grp, `Age group`, method, cell) |>
  pivot_wider(names_from = method, values_from = cell) |>
  arrange(row, match(age_grp, age_groups)) |>
  select(Metric, `Age group`, `Respondent-reported cause` = `Respondent report`, `InterVA-5` = InterVA, InSilicoVA)
write_table(table_s10, "table_s10")

# Supplementary Table S11: chance-corrected CSMF accuracy ------------------------

s11_rows <- c(csmf_accuracy = "CSMF accuracy (95% CI)", benchmark = "Random-allocation benchmark (95% CI)", csmf_accuracy_chance_corrected = "Chance-corrected CSMF accuracy (95% CI)")
table_s11 <-
  algorithm_agreement |>
  filter(category_list == "Extended list", method != "Respondent report", metric %in% names(s11_rows)) |>
  mutate(cell = est_ci(estimate, lower, upper, 2), `Age group` = n_label(age_grp, n_deaths)) |>
  select(metric, age_grp, `Age group`, method, cell) |>
  pivot_wider(names_from = method, values_from = cell) |>
  arrange(match(metric, names(s11_rows)), match(age_grp, age_groups)) |>
  transmute(Metric = s11_rows[metric], `Age group`, `InterVA-5` = InterVA, InSilicoVA)
write_table(table_s11, "table_s11")
