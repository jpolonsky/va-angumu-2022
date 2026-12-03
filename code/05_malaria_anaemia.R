# Malaria/anaemia: Table 2 (paired difference, panel C), the clinician-coded causes and VA records of the
# combined malaria/anaemia responses, and Supplementary Table S9 (clinician-coded malaria alone, and the
# quantitative bias analysis of clinician sensitivity and specificity).

pacman::p_load(tidyverse)

source("code/functions.R")

dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)

paired <-
  read_paired() |>
  mutate(
    respondent_malaria = respondent_survey == "Malaria/anaemia",
    clinician_malaria_anaemia = clinician_survey == "Malaria/anaemia",
    clinician_malaria = clinician_cause == "Malaria"
  )

# Paired difference: proportion with the combined malaria/anaemia response minus the proportion with the
# clinician-coded comparator.
paired_difference <- function(comparator) {
  age_groups |>
    map(\(age_grp) {
      x <- stratum(paired, age_grp)
      bootstrap_ci(x, \(d) c(paired_difference = mean(d$respondent_malaria) - mean(d[[comparator]]))) |>
        mutate(age_grp = age_grp, p_respondent = mean(x$respondent_malaria), p_clinician = mean(x[[comparator]]), .before = 1)
    }) |>
    list_rbind()
}

differences <-
  bind_rows(
    paired_difference("clinician_malaria_anaemia") |> mutate(comparator = "Clinician-coded malaria or anaemia", .before = 1),
    paired_difference("clinician_malaria") |> mutate(comparator = "Clinician-coded malaria alone", .before = 1)
  )
write_csv(differences, "output/tables/malaria_anaemia_difference.csv")

# Table 2, panel C (second part) -------------------------------------------------

table2d <-
  differences |>
  filter(comparator == "Clinician-coded malaria or anaemia") |>
  transmute(
    Comparison = "Malaria/anaemia (combined survey category vs clinician-coded malaria or anaemia)",
    `Age group` = age_label[age_grp],
    `Paired deaths, n` = num(n_deaths),
    `Respondent-reported malaria/anaemia, %` = pct(p_respondent),
    `Clinician-coded malaria or anaemia, %` = pct(p_clinician),
    `Difference (respondent-reported minus clinician-coded), pp (95% CI)` = pct_ci(estimate, lower, upper)
  )
write_table(table2d, "table2d")

# Combined responses by clinician-coded cause, and their VA records (Results and Discussion) --------------

combined <- paired |> filter(respondent_malaria)

combined_by_clinician_cause <-
  combined |>
  mutate(clinician = case_when(clinician_cause == "Malaria" ~ "Malaria", clinician_cause == "Anaemias" ~ "Anaemia", .default = "Other cause")) |>
  count(clinician) |>
  mutate(share = n / sum(n))
write_csv(combined_by_clinician_cause, "output/tables/combined_response_clinician_cause.csv")

# Fever (Id10147) and a malaria diagnosis by a health worker (Id10435, with malaria named in Id10436)
combined_fever_diagnosis <-
  combined |>
  mutate(clinician = if_else(clinician_malaria_anaemia, "Clinician malaria or anaemia", "Clinician other cause")) |>
  summarise(n_deaths = n(), n_fever = sum(fever %in% "yes"), n_hw_malaria = sum(hw_malaria), .by = c(age_grp5, clinician)) |>
  arrange(age_grp5, clinician)
write_csv(combined_fever_diagnosis, "output/tables/combined_response_fever_diagnosis.csv")

# Supplementary Table S9a ---------------------------------------------------------

table_s09a <-
  differences |>
  transmute(
    Analysis = if_else(
      comparator == "Clinician-coded malaria or anaemia",
      "Primary: combined malaria/anaemia response vs clinician-coded malaria or anaemia",
      "Presumed malaria: combined response vs clinician-coded malaria alone"
    ),
    `Age group` = age_label[age_grp],
    `Paired deaths, n` = num(n_deaths),
    `Combined malaria/anaemia response, %` = pct(p_respondent),
    `Clinician-coded comparator, %` = pct(p_clinician),
    `Difference (respondent-reported minus clinician-coded), pp (95% CI)` = pct_ci(estimate, lower, upper)
  )
write_table(table_s09a, "table_s09a")

# Supplementary Table S9b: quantitative bias analysis -----------------------------

# With clinician sensitivity Se and specificity Sp, the true proportion implied by the clinician-coded
# proportion p is (p - (1 - Sp)) / (Se - (1 - Sp)); values outside 0-1 are not truncated. The grid holds
# Se 0.26 and Sp 0.85, the values estimated in western Kenya.
implied <- \(p, se, sp) (p - (1 - sp)) / (se - (1 - sp))
grid <- expand_grid(sensitivity = c(0.2, 0.26, 0.3, 0.5, 0.7), specificity = c(0.85, 0.90, 0.95, 0.99))

bias_analysis <-
  age_groups |>
  map(\(age_grp) {
    x <- stratum(paired, age_grp)
    statistic <- \(d) c(p_clinician = mean(d$clinician_malaria_anaemia), p_respondent = mean(d$respondent_malaria))
    est <- statistic(x)
    reps <- cluster_bootstrap(x, statistic)
    grid |>
      pmap(\(sensitivity, specificity) {
        pi_reps <- implied(reps[1, ], sensitivity, specificity)
        tibble(
          age_grp, sensitivity, specificity,
          p_clinician = est[["p_clinician"]], p_respondent = est[["p_respondent"]],
          implied = implied(est[["p_clinician"]], sensitivity, specificity),
          implied_lower = quantile(pi_reps, 0.025, names = FALSE), implied_upper = quantile(pi_reps, 0.975, names = FALSE),
          difference = p_respondent - implied,
          difference_lower = quantile(reps[2, ] - pi_reps, 0.025, names = FALSE), difference_upper = quantile(reps[2, ] - pi_reps, 0.975, names = FALSE)
        )
      }) |>
      list_rbind()
  }) |>
  list_rbind()

# Clinician sensitivity at which the paired difference reaches zero, in closed form. None exists where the
# clinician-coded proportion is at or below the false-positive rate 1 - Sp.
thresholds <-
  bias_analysis |>
  distinct(age_grp, specificity, p_clinician, p_respondent) |>
  mutate(
    sensitivity_threshold = (p_clinician - (1 - specificity)) / p_respondent + (1 - specificity),
    no_threshold = p_clinician <= 1 - specificity
  )
write_csv(bias_analysis, "output/tables/bias_analysis.csv")
write_csv(thresholds, "output/tables/bias_analysis_thresholds.csv")

table_s09b <-
  bind_rows(
    bias_analysis |>
      transmute(
        age_grp, specificity, row = sensitivity, sensitivity = fmt(sensitivity, 2),
        implied_share = est_ci(100 * implied, 100 * implied_lower, 100 * implied_upper),
        outside = if_else(implied < 0 | implied > 1, "Yes", "No"),
        difference = est_ci(100 * difference, 100 * difference_lower, 100 * difference_upper)
      ),
    thresholds |>
      transmute(
        age_grp, specificity, row = 2,
        sensitivity = if_else(no_threshold, "None (clinician-coded share at or below 1 minus specificity)", paste0(fmt(sensitivity_threshold, 2), " (difference reaches zero)")),
        implied_share = if_else(no_threshold, "Not applicable", pct(p_respondent)),
        outside = if_else(no_threshold, "Not applicable", "No"),
        difference = if_else(no_threshold, "Not applicable", "0")
      )
  ) |>
  arrange(match(age_grp, age_groups), specificity, row) |>
  transmute(
    `Age group` = age_label[age_grp],
    `Clinician specificity` = fmt(specificity, 2),
    `Clinician sensitivity for malaria/anaemia` = sensitivity,
    `Implied true malaria/anaemia share, % (95% CI)` = implied_share,
    `Implied share outside 0-100%` = outside,
    `Difference (respondent-reported minus implied), pp (95% CI)` = difference
  )
write_table(table_s09b, "table_s09b")
