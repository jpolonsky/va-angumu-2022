# Participants and death validation: Figure 1 (flow), Table 1, Supplementary Tables S1, S1b and S1c
# (validation, unlinked VA records), S3 (linkage) and S13 (eligibility window, death-to-VA interval).

pacman::p_load(tidyverse)

source("code/functions.R")

dir.create("output/figures", showWarnings = FALSE, recursive = TRUE)
dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)

deaths <- read_deaths()
va <- read_va()
analytic <- read_analytic()
paired <- read_paired()
algorithm_cohort <- read_algorithm_cohort()

# Annex 3 of the study report, as published; it is shown beside the derived status in Table S1b.
annex3 <- tribble(
  ~health_area, ~annex3_untraceable, ~annex3_invalidated, ~annex3_validated,
  "Abia", 9, 2, 18,
  "Anzika", 9, 2, 7,
  "Apala", 4, 4, 15,
  "Ara", 0, 1, 12,
  "Awasi", 7, 0, 10,
  "Cawa", 4, 2, 17,
  "Gengere", 6, 4, 13,
  "Lanyi", 2, 28, 55,
  "Linga", 0, 0, 24,
  "Pakala", 16, 5, 4,
  "Panyandong", 1, 2, 21,
  "UA", 1, 1, 15,
  "Uyandu", 8, 5, 27,
  "Ugodu-Zii", 9, 15, 53
)

# Deaths listed at the follow-up visit that matched no reported death and fell in the recall period, from
# the follow-up records, which are not released.
n_new_deaths <- 31

# Validation status by health area (Supplementary Table S1) -----------------

validation <-
  deaths |>
  count(health_area, status_family) |>
  pivot_wider(names_from = status_family, values_from = n, values_fill = 0) |>
  transmute(health_area, n_reported = Validated + Invalidated + Untraceable, n_untraceable = Untraceable,
            n_traceable = n_reported - n_untraceable, n_invalidated = Invalidated, n_validated = Validated) |>
  arrange(health_area) |>
  (\(x) bind_rows(x, summarise(x, health_area = "Total", across(where(is.numeric), sum))))()
total <- validation |> filter(health_area == "Total")

table_s01 <-
  validation |>
  transmute(
    `Health area` = health_area,
    `Reported deaths, n` = num(n_reported),
    `Untraceable, n (% of reported)` = n_pct(n_untraceable, n_untraceable / n_reported),
    `Traced, n` = num(n_traceable),
    `Invalidated, n (% of traced)` = n_pct(n_invalidated, n_invalidated / n_traceable),
    `Validated, n (% of reported)` = n_pct(n_validated, n_validated / n_reported)
  )
write_table(table_s01, "table_s01")

# Evidence behind each status (Table S1 footnote and Results)
evidence <-
  deaths |>
  mutate(evidence = case_when(
    validation_status %in% c("Validated (reinvestigation)", "Invalidated (membership)", "Invalidated (window)") ~ "Death listed at the follow-up visit",
    validation_status == "Validated (VA evidence)" ~ "Linked VA record alone",
    validation_status == "Invalidated (not re-reported)" ~ "Household visit that did not list the death",
    validation_status == "Field log only" ~ "Field log alone",
    validation_status == "Untraceable" ~ "None"
  )) |>
  count(evidence)
write_csv(evidence, "output/tables/validation_evidence.csv")

# Supplementary Table S1b: derived status against Annex 3 ---------------------

table_s01b <-
  validation |>
  inner_join(annex3 |> (\(x) bind_rows(x, summarise(x, health_area = "Total", across(where(is.numeric), sum))))(), by = "health_area") |>
  transmute(
    `Health area` = health_area,
    `Reported deaths, n` = num(n_reported),
    `Untraceable, derived / Annex 3` = paste0(num(n_untraceable), " / ", num(annex3_untraceable)),
    `Invalidated, derived / Annex 3` = paste0(num(n_invalidated), " / ", num(annex3_invalidated)),
    `Validated, derived / Annex 3` = paste0(num(n_validated), " / ", num(annex3_validated)),
    `Validated, difference` = case_when(
      n_validated > annex3_validated ~ paste0("+", num(n_validated - annex3_validated)),
      n_validated < annex3_validated ~ paste0("−", num(annex3_validated - n_validated)),
      .default = "0"
    )
  )
write_table(table_s01b, "table_s01b")

# Supplementary Table S1c: VA records not linked to a reported death -----------

unlinked_classes <- c("Second interview", "VA of a death first recorded at the revisit", "Pending review", "No candidate")
table_s01c <-
  va |>
  filter(!linked) |>
  mutate(unlinked_class = factor(unlinked_class, levels = unlinked_classes)) |>
  summarise(n = n(), n_stillbirths = sum(stillbirth), .by = unlinked_class) |>
  arrange(unlinked_class) |>
  (\(x) bind_rows(mutate(x, unlinked_class = as.character(unlinked_class)), tibble(unlinked_class = "Total", n = sum(x$n), n_stillbirths = sum(x$n_stillbirths))))() |>
  transmute(
    `VA records not linked to a reported death` = unlinked_class,
    `VA records, n` = num(n),
    `Of which VA-recorded stillbirths, n` = num(n_stillbirths)
  )
write_table(table_s01c, "table_s01c")

# Participant flow (Figure 1 and Results) -------------------------------------

link_types <- c(direct = "Direct", fuzzy = "Fuzzy", household_confirmed = "Household", reviewed_match = "Reviewed match")
death_flow <- deaths |> mutate(linked = death_id %in% va$death_id)
flow <-
  bind_rows(
    tibble(
      node = c("reported", "reported_households", "untraceable", "traced", "invalidated", "validated"),
      n = c(nrow(deaths), n_distinct(deaths$household), total$n_untraceable, total$n_traceable, total$n_invalidated, total$n_validated)
    ),
    death_flow |>
      count(status_family, linked) |>
      transmute(node = paste0(if_else(linked, "linked_", "unlinked_"), tolower(status_family)), n),
    tibble(
      node = c("completed_va", "linked", paste0("linked_", names(link_types)), "va_not_linked", "va_recorded_stillbirths_linked", "linked_analytic",
               "without_clinician", "paired", "missing_algorithm_cause", "algorithm_common_cause", "new_deaths_at_revisit"),
      n = c(nrow(va), sum(va$linked), map_int(link_types, \(t) sum(va$link_type %in% t)), sum(!va$linked), sum(va$linked & va$stillbirth),
            nrow(analytic), nrow(analytic) - nrow(paired), nrow(paired), nrow(paired) - nrow(algorithm_cohort), nrow(algorithm_cohort), n_new_deaths)
    )
  )
write_csv(flow, "output/tables/participant_flow.csv")

stopifnot(
  "only validated deaths have a linked VA record" = all(death_flow$status_family[death_flow$linked] == "Validated"),
  "the algorithm cohort lies in the paired cohort" = all(algorithm_cohort$va_id %in% paired$va_id)
)

# Figure 1 --------------------------------------------------------------------

# Drawn as SVG, the format of the submitted figure: rounded boxes with right-angle connectors.
fc <- \(node) flow$n[flow$node == node]
pct_of <- \(n, d, label) paste0(n, " (", scales::percent(n / d, accuracy = 0.1), " of ", d, " ", label, ")")

palette <- list(
  neutral = list(fill = "#f1efe8", stroke = "#888780", title = "#2c2c2a", sub = "#5f5e5a"),
  excluded = list(fill = "#faece7", stroke = "#d85a30", title = "#4a1b0c", sub = "#712b13"),
  purple = list(fill = "#eeedfe", stroke = "#7f77dd", title = "#3c3489", sub = "#534ab7"),
  teal = list(fill = "#e1f5ee", stroke = "#1d9e75", title = "#085041", sub = "#0f6e56")
)

# First line bold, the others lighter, centred vertically in the box.
svg_box <- function(x, y, w, h, lines, style) {
  pal <- palette[[style]]
  top_pad <- (h - (length(lines) - 1) * 17) / 2 + 4
  text <- map_chr(seq_along(lines), \(i) {
    sprintf(
      '<text x="%.1f" y="%.1f" text-anchor="middle" font-size="%dpx" font-weight="%d" fill="%s" font-family="Arial, Helvetica, sans-serif">%s</text>',
      x + w / 2, y + top_pad + (i - 1) * 17, if (i == 1) 13 else 11, if (i == 1) 700 else 400, if (i == 1) pal$title else pal$sub, lines[i]
    )
  })
  paste0(
    sprintf('<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="%d" fill="%s" stroke="%s" stroke-width="1.2" />', x, y, w, h, 4, pal$fill, pal$stroke),
    paste(text, collapse = "\n")
  )
}
svg_line <- function(x1, y1, x2, y2, arrow) {
  sprintf('<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f" stroke="%s" stroke-width="1.3"%s />', x1, y1, x2, y2, "#666666", if (arrow) ' marker-end="url(#arrow)"' else "")
}
svg_vline <- \(x, y1, y2, arrow = TRUE) svg_line(x, y1, x, y2, arrow)
svg_hline <- \(x1, x2, y, arrow = FALSE) svg_line(x1, y, x2, y, arrow)

families <- c("Untraceable", "Validated", "Invalidated")
k <- length(families)
col_w <- 270
col_gap <- 24
gap <- 44
box_h <- 64
child_h <- 52
total_w <- k * col_w + (k - 1) * col_gap
col_x <- 10 + (seq_len(k) - 1) * (col_w + col_gap)
col_cx <- col_x + col_w / 2
y_reported <- 20
y_status <- y_reported + box_h + gap
lost_gap <- 96
y_child <- y_status + box_h + lost_gap
main_w <- 300
side_w <- 230
side_h <- 64
main_cx <- col_cx[2]
main_x <- main_cx - main_w / 2
side_x <- main_x + main_w + 60

main_rows <- list(
  list(lines = c("Analytic cohort", paste0(fc("linked_analytic"), " linked liveborn deaths")), h = 64),
  list(lines = c("Paired cohort", paste0(fc("paired"), " with respondent-reported and"), "clinician-coded causes"), h = 76),
  list(lines = c("Algorithm cohort", paste0(fc("algorithm_common_cause"), " with clinician-coded and"), "both algorithm causes"), h = 76)
)
row_h <- map_dbl(main_rows, "h")
row_y <- y_child + child_h + gap + cumsum(c(0, head(row_h, -1) + gap))
mid_after <- \(row) if (row == 0) y_child + child_h + gap / 2 else row_y[row] + row_h[row] + gap / 2
y_lost <- y_status + box_h + lost_gap / 2
side_exits <- list(
  list(after = 0, lines = c("Stillbirths excluded", paste0(fc("va_recorded_stillbirths_linked"), " VA-recorded stillbirths"))),
  list(after = 1, lines = c("No clinician-coded cause", pct_of(fc("without_clinician"), fc("linked_analytic"), "analytic"))),
  list(after = 2, lines = c("No algorithm cause", paste0(fc("missing_algorithm_cause"), " without an InterVA-5 or"), "InSilicoVA top cause"))
)
reported_x <- 10 + (total_w - main_w) / 2
bus_y <- y_status - gap / 2

svg_parts <- c(
  svg_box(reported_x, y_reported, main_w, box_h, c("Deaths reported in the baseline survey", paste0(fc("reported"), " deaths in ", fc("reported_households"), " households")), "neutral"),
  svg_vline(reported_x + main_w / 2, y_reported + box_h, bus_y, arrow = FALSE),
  svg_hline(min(col_cx), max(col_cx), bus_y),
  imap_chr(families, \(f, i) paste0(svg_vline(col_cx[i], bus_y, y_status), svg_box(col_x[i], y_status, col_w, box_h, c(f, pct_of(fc(tolower(f)), fc("reported"), "reported")), "neutral"))),
  svg_vline(main_cx, y_status + box_h, y_child),
  svg_hline(main_cx, side_x, y_lost, arrow = TRUE),
  svg_box(side_x, y_lost - child_h / 2, side_w, child_h, c("Lost to follow-up", paste0(fc("unlinked_validated"), " with no linked VA")), "excluded"),
  svg_box(main_x, y_child, main_w, child_h, c("Linked VA", paste0(fc("linked"), " validated deaths")), "teal"),
  svg_vline(main_cx, y_child + child_h, row_y[1]),
  imap_chr(main_rows, \(r, i) paste0(svg_box(main_x, row_y[i], main_w, r$h, r$lines, "purple"), if (i < length(main_rows)) svg_vline(main_cx, row_y[i] + r$h, row_y[i + 1]) else "")),
  map_chr(side_exits, \(e) {
    y <- mid_after(e$after)
    paste0(svg_hline(main_cx, side_x, y, arrow = TRUE), svg_box(side_x, y - side_h / 2, side_w, side_h, e$lines, "excluded"))
  })
)

svg_width <- ceiling(max(10 + total_w, side_x + side_w) + 10)
svg_height <- ceiling(row_y[3] + row_h[3] + 20)
writeLines(
  paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="no"?>\n',
    sprintf('<svg width="%d" height="%d" viewBox="0 0 %d %d" xmlns="http://www.w3.org/2000/svg">\n', svg_width, svg_height, svg_width, svg_height),
    '<defs>\n',
    '<marker id="arrow" viewBox="0 0 10 10" refX="8" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse"><path d="M 2,1 8,5 2,9" fill="none" stroke="#666666" stroke-width="1.5" /></marker>\n',
    '</defs>\n',
    sprintf('<rect x="0" y="0" width="%d" height="%d" fill="#ffffff" />\n', svg_width, svg_height),
    paste(svg_parts, collapse = "\n"),
    "\n</svg>\n"
  ),
  "output/figures/figure1_participant_flow.svg"
)

# Table 1 ---------------------------------------------------------------------

# Death-to-VA interval: from the VA date of death to the interview date recorded on the form, or otherwise
# the date the form was opened.
interval <-
  va |>
  filter(analytic) |>
  mutate(
    interview = coalesce(interview_date, form_start_date, submission_date),
    source = case_when(!is.na(interview_date) ~ "form", !is.na(form_start_date) ~ "start", !is.na(submission_date) ~ "submission"),
    months = as.numeric(interview - date_of_death) / 30.44,
    paired = va_id %in% paired$va_id
  )

summarise_interval <- \(x, cohort) {
  x |>
    summarise(
      cohort = cohort, n_records = n(), median = median(months), q1 = quantile(months, 0.25, names = FALSE), q3 = quantile(months, 0.75, names = FALSE),
      min = min(months), max = max(months), n_form = sum(source == "form"), n_start = sum(source == "start"), n_submission = sum(source == "submission")
    )
}
intervals <- bind_rows(summarise_interval(interval, "Analytic cohort"), summarise_interval(filter(interval, paired), "Paired cohort"))
stopifnot(!anyNA(interval$months))
write_csv(intervals, "output/tables/va_interval.csv")

n_pct_of <- \(x) n_pct(sum(x, na.rm = TRUE), mean(x, na.rm = TRUE))
va_band <- c(neonate = "Neonate (under 28 days)", child = "Child (4 weeks to 11 years)", adult = "Adult (12 years and older)")

table1 <-
  bind_rows(
    tibble(
      Characteristic = c("Male sex, n (%)", "Aged 5 years and older, n (%)", "VA age group, n (%)", paste0("  ", va_band)),
      va = c(n_pct_of(analytic$sex == "male"), n_pct_of(analytic$age_grp5 == "5plus"), "", map_chr(names(va_band), \(b) n_pct_of(analytic$age_grp_va == b))),
      baseline = c(n_pct_of(deaths$sex == "male"), n_pct_of(deaths$age_years >= 5), "", "", "", "")
    ),
    tibble(Characteristic = "Health area, n (%)", va = "", baseline = ""),
    validation |>
      filter(health_area != "Total") |>
      transmute(Characteristic = paste0("  ", health_area), va = map_chr(health_area, \(a) n_pct_of(analytic$health_area %in% a)), baseline = n_pct(n_reported, n_reported / total$n_reported)),
    tibble(
      Characteristic = "Death-to-VA interval, median months (IQR)",
      va = paste0(fmt(intervals$median[1]), " (", fmt(intervals$q1[1]), "–", fmt(intervals$q3[1]), ")"),
      baseline = "Not applicable"
    )
  ) |>
  rename(!!paste0("Analytic cohort (n=", nrow(analytic), ")") := va, !!paste0("Deaths reported in the baseline mortality survey (n=", nrow(deaths), ")") := baseline)
write_table(table1, "table1")

# Supplementary Table S3: linked deaths by linkage method and deaths lost to follow-up

link_labels <- c(Direct = "Linked, crosswalk", Fuzzy = "Linked, fuzzy match", Household = "Linked, household-confirmed", `Reviewed match` = "Linked, reviewed match")
linkage <-
  bind_rows(
    analytic |> transmute(group = link_labels[link_type], age_grp5 = as.character(age_grp5), sex, health_area),
    deaths |>
      filter(status_family == "Validated", !death_id %in% va$death_id) |>
      transmute(group = "Lost to follow-up", age_grp5 = if_else(age_years < 5, "under5", "5plus"), sex, health_area)
  ) |>
  mutate(group = factor(group, levels = c(link_labels, "Lost to follow-up")))
group_n <- count(linkage, group)

table_s03 <-
  linkage |>
  pivot_longer(c(age_grp5, sex, health_area), names_to = "characteristic", values_to = "value") |>
  count(characteristic, value, group) |>
  complete(nesting(characteristic, value), group, fill = list(n = 0)) |>
  left_join(group_n |> rename(n_group = n), by = "group") |>
  mutate(
    cell = n_pct(n, n / n_group),
    column = paste0(group, " (n=", n_group, "), n (%)"),
    Characteristic = recode(characteristic, age_grp5 = "Age group", sex = "Sex", health_area = "Health area"),
    Category = case_when(characteristic == "age_grp5" ~ age_label[value], characteristic == "sex" ~ str_to_sentence(value), .default = value)
  ) |>
  arrange(group) |>
  select(Characteristic, Category, column, cell) |>
  pivot_wider(names_from = column, values_from = cell) |>
  arrange(match(Characteristic, c("Age group", "Sex", "Health area")), match(Category, c("Under 5 years", "5 years and older", "Female", "Male")), Category)
write_table(table_s03, "table_s03")

# Supplementary Table S13: eligibility window and death-to-VA interval ---------

window_cohorts <- list(
  "Reported deaths (baseline date of death)" = deaths,
  "Validated deaths (baseline date of death)" = filter(deaths, status_family == "Validated"),
  "Analytic cohort (VA date of death)" = interval |> select(date_of_death, death_id),
  "Paired cohort (VA date of death)" = interval |> filter(paired) |> select(date_of_death, death_id)
) |>
  map(\(x) x |> select(date_of_death, death_id) |> left_join(deaths |> select(death_id, baseline_interview_date), by = "death_id"))
window_ends <- list("Household baseline interview date" = NULL, "31 March 2022" = as.Date("2022-03-31"), "15 March 2022 (protocol)" = as.Date("2022-03-15"))

table_s13a <-
  expand_grid(cohort = names(window_cohorts), window_end = names(window_ends)) |>
  pmap(\(cohort, window_end) {
    x <- window_cohorts[[cohort]]
    end <- window_ends[[window_end]] %||% x$baseline_interview_date
    tibble(
      Cohort = cohort,
      `Window end` = if_else(window_end == "Household baseline interview date", "Household's baseline interview date (primary)", window_end),
      `Deaths, n` = num(nrow(x)),
      `Date of death missing, n` = num(sum(is.na(x$date_of_death))),
      `Before 1 January 2021, n` = num(sum(x$date_of_death < as.Date("2021-01-01"), na.rm = TRUE)),
      `After window end, n` = num(sum(x$date_of_death > end, na.rm = TRUE)),
      `Within window, n` = num(sum(x$date_of_death >= as.Date("2021-01-01") & x$date_of_death <= end, na.rm = TRUE))
    )
  }) |>
  list_rbind()
write_table(table_s13a, "table_s13a")

table_s13b <-
  intervals |>
  transmute(
    Cohort = cohort,
    `Records, n` = num(n_records),
    `Death-to-VA interval, median months (IQR)` = paste0(fmt(median), " (", fmt(q1), "–", fmt(q3), ")"),
    `Range, months` = paste0(fmt(min), "–", fmt(max)),
    `Interview date from Id10012, n` = num(n_form),
    `Interview date from form start, n` = num(n_start),
    `Interview date from submission time, n` = num(n_submission)
  )
write_table(table_s13b, "table_s13b")
