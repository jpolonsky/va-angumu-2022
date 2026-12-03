# Helpers shared by the analysis scripts.

# Cause categories -----------------------------------------------------------

survey_categories <- c(
  "Malaria/anaemia", "Cough/respiratory", "Diarrhoea/vomiting", "Measles", "Malnutrition", "Oedema",
  "Accident", "Violence", "Complications during delivery", "Other", "Does not know"
)
extended_categories <- c(
  "Malaria/anaemia", "Cough/respiratory", "Diarrhoea/vomiting", "Measles", "Malnutrition", "Oedema",
  "Accident", "Violence", "Complications during delivery", "HIV/TB", "Non-communicable", "Other", "Does not know"
)
# No algorithm cause maps to Oedema, so the algorithms use the extended list without it (12 categories).
algorithm_categories <- setdiff(extended_categories, "Oedema")
specific_categories <- setdiff(survey_categories, c("Other", "Does not know"))

cdd <- "Complications during delivery"
undetermined <- "I can't provide a tentative cause of death based on the information collected"

# Map of every clinician-coded (ICD-10-SMoL) and InterVA-5/InSilicoVA cause to the survey categories, the
# extended list and the two alternative maps (Supplementary Table S2). NA in tb_other or cdd_narrow means
# the same as the survey category; rule is the note shown in Supplementary Table S2.
cause_map <-
  tribble(
    ~source, ~cause, ~survey, ~extended, ~tb_other, ~cdd_narrow, ~rule,
    "clinician", "Malaria", "Malaria/anaemia", "Malaria/anaemia", NA, NA, "",
    "clinician", "Anaemias", "Malaria/anaemia", "Malaria/anaemia", NA, NA, "",
    "clinician", "Tuberculosis", "Cough/respiratory", "HIV/TB", "Other", NA, "Tuberculosis: Cough/respiratory on the survey list, HIV/TB on the extended list, Other under sensitivity (a)",
    "clinician", "Pneumonia", "Cough/respiratory", "Cough/respiratory", NA, NA, "",
    "clinician", "Chronic lower respiratory diseases", "Cough/respiratory", "Cough/respiratory", NA, NA, "Respiratory NCD: Cough/respiratory on both lists",
    "clinician", "Other and unspecified diseases of the respiratory system", "Cough/respiratory", "Cough/respiratory", NA, NA, "",
    "clinician", "Malignant neoplasm of trachea, bronchus and lung", "Cough/respiratory", "Cough/respiratory", NA, NA, "Respiratory NCD: Cough/respiratory on both lists",
    "clinician", "Diphteria", "Cough/respiratory", "Cough/respiratory", NA, NA, "Coder-only (spelled as in the export)",
    "clinician", "Other and unspecified diarrhoeal diseases", "Diarrhoea/vomiting", "Diarrhoea/vomiting", NA, NA, "",
    "clinician", "Cholera", "Diarrhoea/vomiting", "Diarrhoea/vomiting", NA, NA, "Coder-only (coder 1 of a single-coded record); diarrhoeal disease",
    "clinician", "Protein-energy malnutrition", "Malnutrition", "Malnutrition", NA, NA, "",
    "clinician", "Accidental drowning and submersion", "Accident", "Accident", NA, NA, "",
    "clinician", "Falls", "Accident", "Accident", NA, NA, "",
    "clinician", "Road traffic accidents", "Accident", "Accident", NA, NA, "",
    "clinician", "Other and unspecified external causes", "Accident", "Accident", NA, NA, "Unintentional injury; intent undetermined",
    "clinician", "Other and unspecified poisoning", "Accident", "Accident", NA, NA, "Unintentional injury",
    "clinician", "Alcohol poisoning", "Accident", "Accident", NA, NA, "Unintentional injury",
    "clinician", "Exposure to forces of nature", "Accident", "Accident", NA, NA, "Unintentional injury",
    "clinician", "Exposure to smoke, fire and flames", "Accident", "Accident", NA, NA, "Unintentional injury",
    "clinician", "Assault", "Violence", "Violence", NA, NA, "",
    "clinician", "Conflict and war", "Violence", "Violence", NA, NA, "",
    "clinician", "Intentional self-harm", "Violence", "Violence", NA, NA, "self-harm coded Violence",
    "clinician", "Maternal haemorrhage", cdd, cdd, NA, NA, "",
    "clinician", "Maternal sepsis", cdd, cdd, NA, NA, "",
    "clinician", "Obstructed labour", cdd, cdd, NA, NA, "",
    "clinician", "Other direct obstetric deaths", cdd, cdd, NA, NA, "",
    "clinician", "Pregnancy with abortive outcome", cdd, cdd, NA, "Other", "maternal cause; Other under sensitivity (b)",
    "clinician", "Indirect obstetric deaths", cdd, cdd, NA, "Other", "maternal cause; Other under sensitivity (b)",
    "clinician", "Fetus and newborn affected by maternal factors and by complications of pregnancy, labour and delivery", cdd, cdd, NA, NA, "neonatal cause",
    "clinician", "Birth trauma", cdd, cdd, NA, NA, "neonatal cause",
    "clinician", "Intrauterine hypoxia and birth asphyxia", cdd, cdd, NA, NA, "neonatal cause; coder-only",
    "clinician", "Prematurity", cdd, cdd, NA, "Other", "neonatal cause; Other under sensitivity (b)",
    "clinician", "Disorders relating to length of gestation and fetal growth", cdd, cdd, NA, "Other", "neonatal cause; Other under sensitivity (b)",
    "clinician", "Other and unspecified disorders relating to length of gestation and fetal growth", cdd, cdd, NA, "Other", "neonatal cause; Other under sensitivity (b)",
    "clinician", "Low birth weight", cdd, cdd, NA, "Other", "neonatal cause (ICD-10 P07, as the gestation and fetal growth rows); Other under sensitivity (b)",
    "clinician", "Sepsis and other infectious conditions of the newborn", cdd, cdd, NA, "Other", "neonatal cause; Other under sensitivity (b)",
    "clinician", "Other and unspecified congenital malformations", cdd, cdd, NA, "Other", "neonatal cause; Other under sensitivity (b)",
    "clinician", "Congenital hydrocephalus and spina bifida", cdd, cdd, NA, "Other", "neonatal cause; Other under sensitivity (b)",
    "clinician", "Human immunodeficiency virus [HIV] disease", "Other", "HIV/TB", NA, NA, "",
    "clinician", "HIV disease with tuberculosis", "Other", "HIV/TB", NA, NA, "",
    "clinician", "Other diseases of the digestive system", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Other and unspecified malignant neoplasms", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Diabetes mellitus", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Ischaemic heart diseases", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Liver cirrhosis", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Malignant neoplasm of liver and intrahepatic bile ducts", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Other heart diseases", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Other diseases of the nervous system", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Diseases of the skin and subcutaneous tissue", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Gastric and duodenal ulcer", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Other mental and behavioural disorders", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Appendicitis", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Cerebrovascular diseases", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Glomerular and renal tubulo-interstitial diseases", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Hypertensive heart diseases", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Malignant neoplasm of breast", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Malignant neoplasm of colon, rectum and anus", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Malignant neoplasm of lip, oral cavity and pharynx", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Malignant neoplasm of other and unspecified parts of uterus", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Malignant neoplasm of pancreas", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Other and unspecified diseases of the genitourinary system", "Other", "Non-communicable", NA, NA, "",
    "clinician", "Alzheimer's disease, dementias", "Other", "Non-communicable", NA, NA, "Coder-only",
    "clinician", "Malignant neoplasm of meninges, brain and other parts of central nervous system", "Other", "Non-communicable", NA, NA, "Coder-only",
    "clinician", "Typhoid and paratyphoid", "Other", "Other", NA, NA, "Fever causes stay out of Malaria/anaemia",
    "clinician", "Septicaemia", "Other", "Other", NA, NA, "",
    "clinician", "Meningitis", "Other", "Other", NA, NA, "",
    "clinician", "Other and unspecified infectious diseases", "Other", "Other", NA, NA, "",
    "clinician", "Infections with a predominantly sexual mode of transmission", "Other", "Other", NA, NA, "",
    "clinician", "Tetanus", "Other", "Other", NA, NA, "",
    "clinician", "Rabies", "Other", "Other", NA, NA, "Coder-only",
    "clinician", "I can't find an appropriate code in the SMoL list", "Other", "Other", NA, NA, "Coder-only",
    "clinician", undetermined, "Does not know", "Does not know", NA, NA, "No cause assigned by the clinician; kept in the denominator as Does not know",
    "clinician", "Symptoms, signs and abnormal clinical and laboratory findings, not elsewhere classified", "Does not know", "Does not know", NA, NA, "No cause assigned; coder-only",
    "algorithm", "Malaria", "Malaria/anaemia", "Malaria/anaemia", NA, NA, "",
    "algorithm", "Severe anaemia", "Malaria/anaemia", "Malaria/anaemia", NA, NA, "",
    "algorithm", "Anaemia of pregnancy", "Malaria/anaemia", "Malaria/anaemia", NA, NA, "Anaemia cause",
    "algorithm", "Pulmonary tuberculosis", "Cough/respiratory", "HIV/TB", "Other", NA, "As clinician-coded tuberculosis",
    "algorithm", "Acute resp infect incl pneumonia", "Cough/respiratory", "Cough/respiratory", NA, NA, "",
    "algorithm", "Pertussis", "Cough/respiratory", "Cough/respiratory", NA, NA, "",
    "algorithm", "Respiratory neoplasms", "Cough/respiratory", "Cough/respiratory", NA, NA, "Respiratory NCD: Cough/respiratory on both lists",
    "algorithm", "Chronic obstructive pulmonary dis", "Cough/respiratory", "Cough/respiratory", NA, NA, "Respiratory NCD: Cough/respiratory on both lists",
    "algorithm", "Asthma", "Cough/respiratory", "Cough/respiratory", NA, NA, "Respiratory NCD: Cough/respiratory on both lists",
    "algorithm", "Diarrhoeal diseases", "Diarrhoea/vomiting", "Diarrhoea/vomiting", NA, NA, "",
    "algorithm", "Measles", "Measles", "Measles", NA, NA, "",
    "algorithm", "Severe malnutrition", "Malnutrition", "Malnutrition", NA, NA, "",
    "algorithm", "Road traffic accident", "Accident", "Accident", NA, NA, "",
    "algorithm", "Other transport accident", "Accident", "Accident", NA, NA, "",
    "algorithm", "Accid fall", "Accident", "Accident", NA, NA, "",
    "algorithm", "Accid drowning and submersion", "Accident", "Accident", NA, NA, "",
    "algorithm", "Accid expos to smoke fire & flame", "Accident", "Accident", NA, NA, "",
    "algorithm", "Contact with venomous plant/animal", "Accident", "Accident", NA, NA, "",
    "algorithm", "Accid poisoning & noxious subs", "Accident", "Accident", NA, NA, "",
    "algorithm", "Exposure to force of nature", "Accident", "Accident", NA, NA, "",
    "algorithm", "Other and unspecified external CoD", "Accident", "Accident", NA, NA, "Unintentional injury",
    "algorithm", "Intentional self-harm", "Violence", "Violence", NA, NA, "self-harm coded Violence",
    "algorithm", "Assault", "Violence", "Violence", NA, NA, "",
    "algorithm", "Ectopic pregnancy", cdd, cdd, NA, "Other", "maternal cause; Other under sensitivity (b)",
    "algorithm", "Abortion-related death", cdd, cdd, NA, "Other", "maternal cause; Other under sensitivity (b)",
    "algorithm", "Pregnancy-induced hypertension", cdd, cdd, NA, NA, "",
    "algorithm", "Obstetric haemorrhage", cdd, cdd, NA, NA, "",
    "algorithm", "Obstructed labour", cdd, cdd, NA, NA, "",
    "algorithm", "Pregnancy-related sepsis", cdd, cdd, NA, NA, "",
    "algorithm", "Ruptured uterus", cdd, cdd, NA, NA, "",
    "algorithm", "Other and unspecified maternal CoD", cdd, cdd, NA, NA, "Unspecified maternal cause kept under sensitivity (b)",
    "algorithm", "Prematurity", cdd, cdd, NA, "Other", "neonatal cause; Other under sensitivity (b)",
    "algorithm", "Birth asphyxia", cdd, cdd, NA, NA, "neonatal cause",
    "algorithm", "Neonatal pneumonia", cdd, cdd, NA, "Other", "neonatal cause; Other under sensitivity (b)",
    "algorithm", "Neonatal sepsis", cdd, cdd, NA, "Other", "neonatal cause; Other under sensitivity (b)",
    "algorithm", "Congenital malformation", cdd, cdd, NA, "Other", "neonatal cause; Other under sensitivity (b)",
    "algorithm", "Other and unspecified neonatal CoD", cdd, cdd, NA, "Other", "neonatal cause; Other under sensitivity (b)",
    "algorithm", "Fresh stillbirth", cdd, cdd, NA, NA, "Stillbirth cause; rare as a top cause in the liveborn cohort",
    "algorithm", "Macerated stillbirth", cdd, cdd, NA, NA, "Stillbirth cause; rare as a top cause in the liveborn cohort",
    "algorithm", "HIV/AIDS related death", "Other", "HIV/TB", NA, NA, "",
    "algorithm", "Oral neoplasms", "Other", "Non-communicable", NA, NA, "",
    "algorithm", "Digestive neoplasms", "Other", "Non-communicable", NA, NA, "",
    "algorithm", "Breast neoplasms", "Other", "Non-communicable", NA, NA, "",
    "algorithm", "Reproductive neoplasms MF", "Other", "Non-communicable", NA, NA, "",
    "algorithm", "Other and unspecified neoplasms", "Other", "Non-communicable", NA, NA, "",
    "algorithm", "Diabetes mellitus", "Other", "Non-communicable", NA, NA, "",
    "algorithm", "Acute cardiac disease", "Other", "Non-communicable", NA, NA, "",
    "algorithm", "Stroke", "Other", "Non-communicable", NA, NA, "",
    "algorithm", "Sickle cell with crisis", "Other", "Non-communicable", NA, NA, "Sickle cell disease is an NCD, not Malaria/anaemia",
    "algorithm", "Other and unspecified cardiac dis", "Other", "Non-communicable", NA, NA, "",
    "algorithm", "Acute abdomen", "Other", "Non-communicable", NA, NA, "",
    "algorithm", "Liver cirrhosis", "Other", "Non-communicable", NA, NA, "",
    "algorithm", "Renal failure", "Other", "Non-communicable", NA, NA, "",
    "algorithm", "Epilepsy", "Other", "Non-communicable", NA, NA, "",
    "algorithm", "Other and unspecified NCD", "Other", "Non-communicable", NA, NA, "",
    "algorithm", "Sepsis (non-obstetric)", "Other", "Other", NA, NA, "",
    "algorithm", "Meningitis and encephalitis", "Other", "Other", NA, NA, "",
    "algorithm", "Tetanus", "Other", "Other", NA, NA, "",
    "algorithm", "Haemorrhagic fever (non-dengue)", "Other", "Other", NA, NA, "Fever causes stay out of Malaria/anaemia",
    "algorithm", "Dengue fever", "Other", "Other", NA, NA, "Fever causes stay out of Malaria/anaemia",
    "algorithm", "Other and unspecified infect dis", "Other", "Other", NA, NA, "",
    "algorithm", "Undetermined", "Does not know", "Does not know", NA, NA, "InterVA-5 indeterminate result coded Does not know"
  ) |>
  mutate(tb_other = coalesce(tb_other, survey), cdd_narrow = coalesce(cdd_narrow, survey))

# Category of each cause on a list ("survey", "extended", "tb_other" or "cdd_narrow"), as a factor; stops
# on a cause the map does not cover. Respondent answers are already survey categories.
map_cause <- function(cause, source = c("clinician", "algorithm"), list = c("survey", "extended", "tb_other", "cdd_narrow")) {
  source <- match.arg(source)
  list <- match.arg(list)
  map <- cause_map |> filter(source == .env$source)
  unmapped <- setdiff(unique(na.omit(cause)), map$cause)
  if (length(unmapped) > 0) stop("Unmapped ", source, " cause: ", paste(unmapped, collapse = "; "))
  levels <- if (list != "extended") survey_categories else if (source == "algorithm") algorithm_categories else extended_categories
  factor(map[[list]][match(cause, map$cause)], levels = levels)
}

# Data -----------------------------------------------------------------------

read_deaths <- function() {
  read_csv("data/deaths.csv", col_types = cols(.default = "c", death_id = "i", household = "i", age_years = "d", date_of_death = "D", baseline_interview_date = "D"))
}

# All VA records, with the VA-recorded stillbirths (a neonatal record with no sign of life, or born dead) and
# the analytic cohort: liveborn records linked to a reported death, second interviews excluded.
read_va <- function() {
  read_csv(
    "data/va_records.csv",
    col_types = cols(.default = "c", va_id = "i", death_id = "i", household = "i", second_interview = "l", final_cause_recorded = "l", hw_malaria = "l",
                     date_of_death = "D", interview_date = "D", form_start_date = "D", submission_date = "D")
  ) |>
    mutate(
      stillbirth = age_grp_va %in% "neonate" & ((Id10104 %in% "no" & Id10109 %in% "no" & Id10110 %in% "no") | Id10114 %in% "yes"),
      linked = !is.na(death_id),
      analytic = linked & !stillbirth & !second_interview
    )
}

# Analytic cohort with the respondent-reported cause of the linked death and each cause's survey category.
read_analytic <- function() {
  read_va() |>
    filter(analytic) |>
    left_join(read_deaths() |> select(death_id, self_report_cause), by = "death_id") |>
    mutate(
      age_grp5 = factor(age_grp5, levels = c("under5", "5plus")),
      respondent_survey = factor(self_report_cause, levels = survey_categories),
      respondent_extended = factor(self_report_cause, levels = extended_categories),
      clinician_survey = map_cause(clinician_cause, "clinician", "survey"),
      clinician_extended = map_cause(clinician_cause, "clinician", "extended"),
      clinician_tb_other = map_cause(clinician_cause, "clinician", "tb_other"),
      clinician_cdd_narrow = map_cause(clinician_cause, "clinician", "cdd_narrow"),
      clinician_specific = clinician_survey %in% specific_categories
    )
}

# Paired cohort: analytic deaths with a clinician-coded cause.
read_paired <- function() read_analytic() |> filter(!is.na(clinician_cause))

# Algorithm cohort: paired deaths with a top cause from both algorithms (output/fits/top_causes.csv).
read_algorithm_cohort <- function() {
  read_paired() |>
    inner_join(read_csv("output/fits/top_causes.csv", show_col_types = FALSE), by = "va_id") |>
    filter(!is.na(interva), !is.na(insilicova)) |>
    mutate(
      across(c(interva, insilicova), \(x) map_cause(x, "algorithm", "survey"), .names = "{.col}_survey"),
      across(c(interva, insilicova), \(x) map_cause(x, "algorithm", "extended"), .names = "{.col}_extended"),
      clinician_algorithm = factor(as.character(clinician_extended), levels = algorithm_categories)
    )
}

# Strata: all ages, under 5 years and 5 years and older.
age_groups <- c("All", "under5", "5plus")
stratum <- function(data, age) if (age == "All") data else filter(data, age_grp5 == age)

# Household-clustered bootstrap -----------------------------------------------

# Replicates of `statistic` (one row per statistic, one column per replicate) from resampling households
# with replacement. Clusters resample in the sorted order of their household codes.
cluster_bootstrap <- function(data, statistic, num_bootstrap = 10000, seed = 1) {
  cluster_rows <- split(seq_len(nrow(data)), data$household)
  n_stat <- length(statistic(data))
  set.seed(seed)
  replicates <- vapply(
    seq_len(num_bootstrap),
    \(i) statistic(data[unlist(cluster_rows[sample(seq_along(cluster_rows), length(cluster_rows), replace = TRUE)], use.names = FALSE), , drop = FALSE]),
    numeric(n_stat)
  )
  if (n_stat == 1) replicates <- matrix(replicates, nrow = 1)
  replicates
}

# Estimate with its 95% percentile interval, one row per statistic.
bootstrap_ci <- function(data, statistic, num_bootstrap = 10000, seed = 1) {
  estimate <- statistic(data)
  replicates <- cluster_bootstrap(data, statistic, num_bootstrap, seed)
  tibble(
    metric = names(estimate),
    estimate = unname(estimate),
    lower = apply(replicates, 1, \(r) quantile(r[is.finite(r)], 0.025, names = FALSE)),
    upper = apply(replicates, 1, \(r) quantile(r[is.finite(r)], 0.975, names = FALSE)),
    n_deaths = nrow(data)
  )
}

# Agreement ------------------------------------------------------------------

# Individual agreement, Cohen's kappa and CSMF accuracy of `alt` against the reference `ref`, both integer
# codes 1..k.
agreement_metrics <- function(ref, alt, k) {
  m <- matrix(tabulate(ref + k * (alt - 1L), k^2), k)
  p_ref <- rowSums(m) / sum(m)
  p_alt <- colSums(m) / sum(m)
  p_observed <- sum(diag(m)) / sum(m)
  p_expected <- sum(p_ref * p_alt)
  c(
    individual_agreement = p_observed,
    kappa = (p_observed - p_expected) / (1 - p_expected),
    csmf_accuracy = 1 - sum(abs(p_ref - p_alt)) / (2 * (1 - min(p_ref)))
  )
}

# Expected CSMF accuracy when each of the n deaths is allocated with equal probability to one of the k
# categories, given the reference CSMFs, computed exactly from the binomial distribution of each count.
csmfa_random_allocation <- function(p_ref, n) {
  share <- (0:n) / n
  weight <- dbinom(0:n, n, 1 / length(p_ref))
  1 - sum(vapply(p_ref, \(p) sum(weight * abs(share - p)), numeric(1))) / (2 * (1 - min(p_ref)))
}

# Statistic for bootstrap_ci(): agreement against the clinician on factor columns `ref` and `alt`, with
# the share placed in Other by both and, optionally, CSMF accuracy chance-corrected against random
# allocation (the benchmark recomputed in each replicate).
agreement_statistic <- function(ref, alt, levels, csmf = FALSE) {
  \(x) {
    r <- match(as.character(x[[ref]]), levels)
    a <- match(as.character(x[[alt]]), levels)
    m <- agreement_metrics(r, a, length(levels))
    out <- c(m[c("individual_agreement", "kappa")], share_other_other = mean(r == match("Other", levels) & a == match("Other", levels)))
    if (csmf) {
      b <- csmfa_random_allocation(tabulate(r, length(levels)) / nrow(x), nrow(x))
      out <- c(out, csmf_accuracy = m[["csmf_accuracy"]], benchmark = b, csmf_accuracy_chance_corrected = (m[["csmf_accuracy"]] - b) / (1 - b))
    }
    out
  }
}

# Display tables ------------------------------------------------------------

# R's round() (half to even on exact ties), a minus sign for negatives, an en dash in intervals and "to"
# where a limit is negative.
fmt <- function(x, digits = 1) {
  out <- mapply(\(v, d) formatC(round(v, d) + 0, format = "f", digits = d, big.mark = ","), x, digits, USE.NAMES = FALSE)
  sub("^-", "−", as.character(out))
}
num <- function(x) formatC(round(x) + 0, format = "d", big.mark = ",")
pct <- function(p, digits = 1) fmt(100 * p, digits)
ci <- function(lo, hi, digits = 1) {
  sep <- if_else(round(lo, digits) < 0 | round(hi, digits) < 0, " to ", "–")
  paste0(fmt(lo, digits), sep, fmt(hi, digits))
}
est_ci <- function(est, lo, hi, digits = 1) paste0(fmt(est, digits), " (", ci(lo, hi, digits), ")")
n_pct <- function(n, p) paste0(num(n), " (", pct(p), ")")
pct_ci <- function(est, lo, hi) est_ci(100 * est, 100 * lo, 100 * hi)

age_label <- c(All = "All ages", under5 = "Under 5 years", `5plus` = "5 years and older")

write_table <- function(data, name) {
  stopifnot(!anyNA(data))
  write_csv(data, file.path("output/tables", paste0(name, ".csv")), na = "")
}
