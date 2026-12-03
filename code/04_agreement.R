# Agreement between respondent-reported and clinician-coded causes: Table 2 (panel A and the category
# distributions of panel C), Figure 2, and Supplementary Tables S2 (map of causes to categories), S4
# (extended-list cross-tabulation), S5 (sensitivity and PPV), S6 (CSMF accuracy), S8 (alternative maps)
# and S12 (by sex).

pacman::p_load(tidyverse)

source("code/functions.R")

dir.create("output/figures", showWarnings = FALSE, recursive = TRUE)
dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)

paired <- read_paired()
algorithm_cohort <- read_algorithm_cohort()
by_age <- \(x) bind_rows(mutate(x, age_grp = "All"), mutate(x, age_grp = as.character(age_grp5)))
n_label <- \(age, n) paste0(age_label[age], " (n=", n, ")")
n_paired <- c(All = nrow(paired), table(paired$age_grp5))

# Agreement, kappa, CSMF accuracy and coverage gap ----------------------------

# Primary map and three alternative maps: (a) tuberculosis mapped to Other; (b) Complications during
# delivery restricted to intrapartum and obstetric causes; (d) clinician "undetermined" and respondent
# Does not know excluded.
variants <- c(
  "Primary" = "clinician_survey",
  "(a) Tuberculosis coded Other" = "clinician_tb_other",
  "(b) Complications during delivery narrowed to intrapartum/obstetric causes" = "clinician_cdd_narrow",
  "(d) Clinician-undetermined and respondent 'Does not know' excluded" = "clinician_survey"
)
variant_data <- function(variant) {
  x <- paired |> mutate(clinician = .data[[variants[[variant]]]], clinician_specific = clinician %in% specific_categories)
  if (str_starts(variant, "\\(d\\)")) x <- x |> filter(clinician_survey != "Does not know", respondent_survey != "Does not know")
  x
}

agreement <-
  bind_rows(
    expand_grid(variant = names(variants), age_grp = age_groups) |>
      pmap(\(variant, age_grp) {
        x <- variant_data(variant) |> stratum(age_grp)
        bind_rows(
          bootstrap_ci(x, agreement_statistic("clinician", "respondent_survey", survey_categories, csmf = variant == "Primary")) |>
            mutate(subset = "Paired cohort"),
          # No kappa where the subset is defined by the reference standard's own answer
          bootstrap_ci(filter(x, clinician_specific), \(d) c(individual_agreement = mean(as.character(d$clinician) == as.character(d$respondent_survey)))) |>
            mutate(subset = "Clinician cause has a specific survey category"),
          bootstrap_ci(x, \(d) c(share_of_paired_deaths = mean(d$clinician == "Other"))) |>
            mutate(subset = "Clinician cause coded Other", n_in_subset = sum(x$clinician == "Other"))
        ) |>
          mutate(category_list = "Survey list (11 categories)", variant = variant, age_grp = age_grp)
      }),
    age_groups |>
      map(\(age_grp) {
        x <- stratum(paired, age_grp)
        bind_rows(
          bootstrap_ci(x, agreement_statistic("clinician_extended", "respondent_extended", extended_categories)) |> mutate(subset = "Paired cohort"),
          bootstrap_ci(x, \(d) c(share_of_paired_deaths = mean(d$clinician_extended == "Other"))) |>
            mutate(subset = "Clinician cause coded residual Other", n_in_subset = sum(x$clinician_extended == "Other"))
        ) |>
          mutate(category_list = "Extended list (13 categories)", variant = "Primary", age_grp = age_grp)
      })
  ) |>
  relocate(category_list, variant, subset, age_grp)
write_csv(agreement, "output/tables/agreement.csv", na = "")

# Table 2, panel A -------------------------------------------------------------

table2a_rows <- tribble(
  ~category_list, ~subset, ~metric, ~Metric, ~scale, ~digits,
  "Survey list (11 categories)", "Paired cohort", "individual_agreement", "Individual agreement, % (95% CI)", 100, 1,
  "Survey list (11 categories)", "Paired cohort", "kappa", "Cohen's kappa (95% CI)", 1, 2,
  "Survey list (11 categories)", "Paired cohort", "share_other_other", "Both coded Other (counted as agreement), % (95% CI)", 100, 1,
  "Survey list (11 categories)", "Clinician cause coded Other", "share_of_paired_deaths", "Clinician-coded cause in Other (coverage gap), % (95% CI)", 100, 1,
  "Survey list (11 categories)", "Clinician cause has a specific survey category", "individual_agreement", "Individual agreement where the clinician-coded cause has a specific survey category, % (95% CI)", 100, 1,
  "Extended list (13 categories)", "Paired cohort", "individual_agreement", "Extended list: individual agreement, % (95% CI)", 100, 1,
  "Extended list (13 categories)", "Paired cohort", "kappa", "Extended list: Cohen's kappa (95% CI)", 1, 2,
  "Extended list (13 categories)", "Clinician cause coded residual Other", "share_of_paired_deaths", "Extended list: clinician-coded cause in residual Other, % (95% CI)", 100, 1
)

table2a <-
  table2a_rows |>
  mutate(row = row_number()) |>
  inner_join(agreement |> filter(variant == "Primary"), by = c("category_list", "subset", "metric")) |>
  mutate(
    cell = est_ci(scale * estimate, scale * lower, scale * upper, digits),
    cell = if_else(subset == "Clinician cause has a specific survey category", paste0(cell, "; n=", num(n_deaths)), cell),
    age_grp = n_label(age_grp, n_paired[age_grp])
  ) |>
  select(row, Metric, age_grp, cell) |>
  pivot_wider(names_from = age_grp, values_from = cell) |>
  arrange(row) |>
  select(-row)
write_table(table2a, "table2a")

# Supplementary Table S6: CSMF accuracy, chance-corrected ---------------------

s06_rows <- c(csmf_accuracy = "CSMF accuracy (95% CI)", benchmark = "Random-allocation benchmark (95% CI)", csmf_accuracy_chance_corrected = "Chance-corrected CSMF accuracy (95% CI)")
table_s06 <-
  agreement |>
  filter(category_list == "Survey list (11 categories)", variant == "Primary", subset == "Paired cohort", metric %in% names(s06_rows)) |>
  arrange(match(metric, names(s06_rows)), match(age_grp, age_groups)) |>
  transmute(Metric = s06_rows[metric], `Age group` = n_label(age_grp, n_deaths), `Respondent-reported vs clinician coding` = est_ci(estimate, lower, upper, 2))
write_table(table_s06, "table_s06")

# Supplementary Table S8: alternative maps -------------------------------------

s08_rows <- tribble(
  ~subset, ~metric, ~Metric, ~scale, ~digits,
  "Paired cohort", "individual_agreement", "Individual agreement, % (95% CI)", 100, 1,
  "Paired cohort", "kappa", "Cohen's kappa (95% CI)", 1, 2,
  "Clinician cause coded Other", "share_of_paired_deaths", "Clinician-coded cause in Other (coverage gap), % (95% CI)", 100, 1,
  "Clinician cause has a specific survey category", "individual_agreement", "Agreement where the clinician-coded cause has a specific category, % (95% CI)", 100, 1
)
table_s08 <-
  agreement |>
  filter(category_list == "Survey list (11 categories)") |>
  inner_join(s08_rows |> mutate(row = row_number()), by = c("subset", "metric")) |>
  mutate(
    cell = est_ci(scale * estimate, scale * lower, scale * upper, digits),
    cell = if_else(metric %in% c("individual_agreement", "kappa"), paste0(cell, "; n=", num(n_deaths)), cell)
  ) |>
  select(variant, row, Metric, age_grp, cell) |>
  pivot_wider(names_from = age_grp, values_from = cell) |>
  arrange(match(variant, names(variants)), row) |>
  transmute(Analysis = if_else(variant == "Primary", "Primary map (for reference)", variant), Metric, `All ages` = All, `Under 5 years` = under5, `5 years and older` = `5plus`)
write_table(table_s08, "table_s08")

# Supplementary Table S12: agreement by sex ----------------------------------

by_sex <-
  expand_grid(sex = sort(unique(paired$sex)), age_grp = age_groups) |>
  pmap(\(sex, age_grp) {
    x <- paired |> filter(sex == .env$sex) |> stratum(age_grp)
    bootstrap_ci(x, agreement_statistic("clinician_survey", "respondent_survey", survey_categories)) |>
      mutate(sex = sex, age_grp = age_grp, n_agree = sum(as.character(x$clinician_survey) == as.character(x$respondent_survey)), .before = 1)
  }) |>
  list_rbind()
write_csv(by_sex, "output/tables/agreement_by_sex.csv")

table_s12 <-
  by_sex |>
  mutate(cell = if_else(metric == "kappa", est_ci(estimate, lower, upper, 2), pct_ci(estimate, lower, upper))) |>
  select(sex, age_grp, n_deaths, n_agree, metric, cell) |>
  pivot_wider(names_from = metric, values_from = cell) |>
  arrange(match(age_grp, age_groups), sex) |>
  transmute(
    `Age group` = age_label[age_grp], Sex = str_to_sentence(sex), `Paired deaths, n` = num(n_deaths), `Same category, n` = num(n_agree),
    `Individual agreement, % (95% CI)` = individual_agreement, `Cohen's kappa (95% CI)` = kappa, `Both coded Other, % (95% CI)` = share_other_other
  )
write_table(table_s12, "table_s12")

# Category distributions and cross-tabulations --------------------------------

lists <- list(
  "Survey list (11 categories)" = c(respondent = "respondent_survey", clinician = "clinician_survey"),
  "Extended list (13 categories)" = c(respondent = "respondent_extended", clinician = "clinician_extended")
)

transitions <-
  lists |>
  imap(\(cols, category_list) {
    levels <- levels(paired[[cols[["clinician"]]]])
    by_age(paired) |>
      transmute(age_grp, respondent = factor(.data[[cols[["respondent"]]]], levels = levels), clinician = .data[[cols[["clinician"]]]]) |>
      count(age_grp, respondent, clinician, name = "n_deaths") |>
      complete(age_grp, respondent, clinician, fill = list(n_deaths = 0L)) |>
      mutate(category_list = category_list, n_total = sum(n_deaths), share = n_deaths / n_total, .by = age_grp, .before = 1)
  }) |>
  list_rbind()
write_csv(transitions, "output/tables/transitions.csv")

distribution <-
  bind_rows(
    transitions |> summarise(n_deaths = sum(n_deaths), .by = c(category_list, age_grp, n_total, respondent)) |> rename(category = respondent) |> mutate(method = "Respondent-reported"),
    transitions |> summarise(n_deaths = sum(n_deaths), .by = c(category_list, age_grp, n_total, clinician)) |> rename(category = clinician) |> mutate(method = "Clinician coding")
  ) |>
  mutate(share = n_deaths / n_total)
write_csv(distribution, "output/tables/category_distribution.csv")

# Table 2, panel C (first part): category distributions by source
table2c <-
  distribution |>
  filter(category_list == "Survey list (11 categories)") |>
  mutate(column = factor(paste0(n_label(age_grp, n_total), ": ", method, ", n (%)")), cell = n_pct(n_deaths, share)) |>
  arrange(match(age_grp, age_groups), desc(method)) |>
  mutate(column = fct_inorder(as.character(column))) |>
  select(`Survey category` = category, column, cell) |>
  pivot_wider(names_from = column, values_from = cell) |>
  arrange(match(`Survey category`, survey_categories))
write_table(table2c, "table2c")

# Supplementary Table S4: respondent-reported category against clinician-coded category, extended list
table_s04 <-
  transitions |>
  filter(category_list == "Extended list (13 categories)", respondent %in% survey_categories) |>
  mutate(clinician = paste0("Clinician coding: ", clinician)) |>
  select(age_grp, n_total, respondent, clinician, n_deaths) |>
  pivot_wider(names_from = clinician, values_from = n_deaths) |>
  mutate(Total = rowSums(across(starts_with("Clinician coding")))) |>
  arrange(match(age_grp, age_groups), match(respondent, survey_categories)) |>
  mutate(`Age group` = n_label(age_grp, n_total), across(c(starts_with("Clinician coding"), Total), num)) |>
  select(`Age group`, `Respondent-reported category` = respondent, starts_with("Clinician coding"), Total)
write_table(table_s04, "table_s04")

# Figure 2 ---------------------------------------------------------------------

figure2_data <-
  transitions |>
  filter(category_list == "Survey list (11 categories)", age_grp != "All") |>
  mutate(
    age_display = fct_reorder(n_label(age_grp, n_total), match(age_grp, age_groups)),
    respondent = factor(respondent, levels = rev(survey_categories)),
    diagonal = as.character(respondent) == as.character(clinician)
  )

figure2 <-
  figure2_data |>
  ggplot(aes(x = clinician, y = respondent, fill = share)) +
  geom_tile(colour = "white", linewidth = 0.4) +
  geom_tile(data = \(d) filter(d, diagonal), fill = NA, colour = "grey20", linewidth = 0.5) +
  geom_text(aes(label = if_else(n_deaths > 0, as.character(n_deaths), ""), colour = share > 0.12), size = 2.8) +
  scale_fill_gradient(low = "#f2f2f2", high = "#2a78d6", labels = scales::label_percent(), breaks = scales::breaks_pretty(4), name = "Share of age group") +
  scale_colour_manual(values = c(`FALSE` = "grey15", `TRUE` = "white"), guide = "none") +
  scale_x_discrete(position = "top", labels = \(x) str_wrap(x, 14)) +
  facet_wrap(vars(age_display), ncol = 1) +
  labs(x = "Clinician-coded cause (survey category)", y = "Respondent-reported cause") +
  theme_minimal(base_size = 10) +
  theme(
    panel.grid = element_blank(), legend.position = "bottom",
    axis.text.x.top = element_text(angle = 45, hjust = 0, vjust = 0),
    strip.text = element_text(face = "bold", hjust = 0),
    plot.margin = margin(5, 45, 5, 5)
  ) +
  coord_cartesian(clip = "off")

ggsave("output/figures/figure2_survey_category_transitions.png", figure2, width = 8, height = 12, dpi = 300, bg = "white")

# Supplementary Table S5: sensitivity and PPV by category -----------------------

# Sensitivity divides the deaths both sources assign to a category by the clinician-coded deaths in it, and
# PPV by the respondent-reported deaths in it. An interval is shown only where the denominator is at least
# 10, the estimate lies strictly between 0 and 1, and so does the interval.
concordance <- function(x) {
  r <- as.integer(x$respondent_survey)
  cl <- as.integer(x$clinician_survey)
  statistic <- \(d) {
    m <- matrix(tabulate(r[d$row] + 11L * (cl[d$row] - 1L), 121), 11)
    out <- c(diag(m) / colSums(m), diag(m) / rowSums(m))
    replace(out, !is.finite(out), NA)
  }
  x <- mutate(x, row = row_number())
  m <- matrix(tabulate(r + 11L * (cl - 1L), 121), 11)
  replicates <- cluster_bootstrap(x, statistic)
  tibble(
    category = rep(survey_categories, 2),
    metric = rep(c("sensitivity", "ppv"), each = 11),
    n_concordant = rep(diag(m), 2),
    n_denominator = c(colSums(m), rowSums(m)),
    estimate = statistic(x),
    lower = apply(replicates, 1, quantile, 0.025, names = FALSE, na.rm = TRUE),
    upper = apply(replicates, 1, quantile, 0.975, names = FALSE, na.rm = TRUE),
    n_valid = rowSums(!is.na(replicates))
  ) |>
    mutate(reportable = n_denominator >= 10 & n_valid >= 0.99 * ncol(replicates) & estimate > 0 & estimate < 1 & lower > 0 & upper < 1)
}

sensitivity_ppv <-
  age_groups |>
  map(\(age_grp) concordance(stratum(paired, age_grp)) |> mutate(age_grp = age_grp, .before = 1)) |>
  list_rbind()
write_csv(sensitivity_ppv, "output/tables/sensitivity_ppv.csv", na = "")

table_s05 <-
  sensitivity_ppv |>
  mutate(
    cell = case_when(
      n_denominator == 0 & metric == "sensitivity" ~ "Not applicable (no clinician-coded deaths)",
      n_denominator == 0 ~ "Not defined (no respondent-reported deaths)",
      reportable ~ paste0(pct(estimate), " (", n_concordant, "/", n_denominator, "; ", ci(100 * lower, 100 * upper), ")"),
      .default = paste0(pct(estimate), " (", n_concordant, "/", n_denominator, ")")
    ),
    metric = recode(metric, sensitivity = "Sensitivity, % (concordant/clinician-coded; 95% CI)", ppv = "PPV, % (concordant/respondent-reported; 95% CI)")
  ) |>
  select(age_grp, `Survey category` = category, metric, cell) |>
  pivot_wider(names_from = metric, values_from = cell) |>
  mutate(age_grp = age_label[age_grp]) |>
  rename(`Age group` = age_grp)
write_table(table_s05, "table_s05")

# Clinician-coded causes without a survey category, grouped (Results) ----------------

other_groups <- c(
  "Digestive or liver disease" = "digestive system|cirrhosis|duodenal ulcer|Appendicitis",
  "Cancer" = "neoplasm",
  "HIV" = "HIV",
  "Heart disease or stroke" = "heart disease|Cerebrovascular",
  "Diabetes" = "Diabetes",
  "Other serious infection" = "Typhoid|Septicaemia|Meningitis|unspecified infectious|Tetanus|sexual mode",
  "Other non-communicable" = "nervous system|skin and subcutaneous|mental and behavioural|renal tubulo|genitourinary"
)
clinician_other <-
  paired |>
  filter(clinician_survey == "Other") |>
  mutate(cause_group = map_chr(clinician_cause, \(cause) names(other_groups)[str_detect(cause, other_groups)])) |>
  by_age() |>
  count(age_grp, cause_group, name = "n_deaths") |>
  complete(age_grp, cause_group = names(other_groups), fill = list(n_deaths = 0))
write_csv(clinician_other, "output/tables/clinician_other_causes.csv")

# Supplementary Table S2: map of causes to categories ---------------------------

cause_counts <-
  bind_rows(
    paired |> count(source = "clinician", cause = clinician_cause, name = "n_clinician"),
    algorithm_cohort |> count(source = "algorithm", cause = interva, name = "n_interva"),
    algorithm_cohort |> count(source = "algorithm", cause = insilicova, name = "n_insilicova")
  ) |>
  summarise(across(starts_with("n_"), \(x) sum(x, na.rm = TRUE)), .by = c(source, cause))

table_s02 <-
  cause_map |>
  left_join(cause_counts, by = c("source", "cause")) |>
  mutate(across(starts_with("n_"), \(x) coalesce(x, 0L))) |>
  arrange(source != "clinician", match(survey, survey_categories), match(extended, extended_categories), cause) |>
  transmute(
    Source = if_else(source == "clinician", "Clinician coding (ICD-10-SMoL)", "InterVA-5 / InSilicoVA"),
    Cause = if_else(cause == undetermined, "Undetermined (clinician could not assign a cause)", cause),
    `Survey category (primary)` = survey,
    `Extended category` = extended,
    `Sensitivity (a): tuberculosis as Other` = tb_other,
    `Sensitivity (b): narrow complications during delivery` = cdd_narrow,
    !!paste0("Deaths, n (clinician: paired cohort, n=", nrow(paired), "; algorithms: InterVA-5 / InSilicoVA, n=", nrow(algorithm_cohort), ")") :=
      if_else(source == "clinician", num(n_clinician), paste0(num(n_interva), " / ", num(n_insilicova))),
    Rule = rule
  )
write_table(table_s02, "table_s02")
