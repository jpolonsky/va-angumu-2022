# InterVA-5 and InSilicoVA: fits, top causes, and the InSilicoVA convergence diagnostics reported in the
# Supplementary Methods (Algorithm settings).

# InSilicoVA's Java sampler needs a larger heap for the long chains; set before rJava loads.
options(java.parameters = "-Xmx8g")
pacman::p_load(openVA, InSilicoVA, coda, tidyverse)

source("code/functions.R")

dir.create("output/fits", showWarnings = FALSE, recursive = TRUE)
dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)

# openVA input of the analytic cohort, one row per VA record, in the order the fits use
openva <- read_csv("data/va_openva.csv", col_types = cols(.default = "c")) |> as.data.frame()
va <- read_va() |> filter(analytic)
age_grp_va <- va$age_grp_va[match(as.integer(openva$ID), va$va_id)]
stopifnot(nrow(openva) == nrow(va), !anyNA(age_grp_va))

# InSilicoVA runs 50,000 iterations (openVA discards the first half and keeps every 20th draw) and extends
# a chain that fails its convergence check, at most twice. do.call() because codeVA() does not find
# InSilicoVA arguments passed as variables.
fit_insilicova <- function(data) {
  set.seed(1)
  do.call(codeVA, list(data = data, data.type = "WHO2016", model = "InSilicoVA", Nsim = 50000, auto.length = TRUE)) |>
    updateIndiv(CI = 0.95)
}

# InterVA-5 with the high malaria setting; HIV "h" (the package default) or "l" (sensitivity analysis).
# It assigns each record on its own, so one fit covers every age group.
fit_interva <- function(data, hiv) {
  codeVA(data, data.type = "WHO2016", model = "InterVA", version = "5", groupcode = TRUE, HIV = hiv, Malaria = "h", write = FALSE)
}

# Fits ------------------------------------------------------------------------

# InSilicoVA by VA age group (the algorithm comparison)
insilicova <-
  c("neonate", "child", "adult") |>
  set_names() |>
  map(\(g) fit_insilicova(openva[age_grp_va == g, ]))
interva <- list(h = fit_interva(openva, "h"), l = fit_interva(openva, "l"))

write_rds(insilicova, "output/fits/insilicova.rds")
write_rds(interva, "output/fits/interva.rds")

# Top cause of each record --------------------------------------------------

# openVA drops records it cannot code (two neonatal records here), so they have no top cause.
top_cause <- function(fit) {
  top <- getTopCOD(fit, n = 2, include.prob = TRUE)
  tibble(va_id = as.integer(top[[1]]), cause = str_trim(str_remove(top[[2]], "^(?:[0-9.&-]+\\s*)+")))
}

top_causes <-
  tibble(va_id = va$va_id) |>
  left_join(top_cause(interva$h) |> rename(interva = cause), by = "va_id") |>
  left_join(map(insilicova[c("neonate", "child", "adult")], top_cause) |> list_rbind() |> rename(insilicova = cause), by = "va_id") |>
  left_join(top_cause(interva$l) |> rename(interva_hiv_low = cause), by = "va_id")

write_csv(top_causes, "output/fits/top_causes.csv", na = "")

# Supplementary Methods: InSilicoVA convergence ------------------------------

# The package's own check: the Heidelberger-Welch test on every cause with a CSMF above 0.02, with the
# CSMF means of the first and second halves of the retained draws.
convergence <-
  insilicova |>
  imap(\(fit, group) {
    heidel <- as.matrix(csmf.diag(fit, conv.csmf = 0.02, test = "heidel", verbose = TRUE))
    draws <- fit$csmf[, rownames(heidel), drop = FALSE]
    first <- seq_len(floor(nrow(draws) / 2))
    tibble(
      group = group,
      n_records = nrow(fit$indiv.prob),
      n_iterations = fit$Nsim,
      cause = rownames(heidel),
      stationarity_passed = heidel[, "stest"] %in% 1,
      halfwidth_passed = heidel[, "htest"] %in% 1,
      csmf_mean = colMeans(draws),
      csmf_mean_first_half = colMeans(draws[first, , drop = FALSE]),
      csmf_mean_second_half = colMeans(draws[-first, , drop = FALSE]),
      halfwidth = unname(heidel[, "halfwidth"])
    )
  }) |>
  list_rbind()

write_csv(convergence, "output/tables/insilicova_convergence.csv", na = "")
convergence |> filter(!stationarity_passed | !halfwidth_passed) |> print(width = Inf)
convergence |> distinct(group, n_records, n_iterations) |> print()
