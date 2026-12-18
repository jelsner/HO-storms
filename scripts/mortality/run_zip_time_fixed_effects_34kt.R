#!/usr/bin/env Rscript

source("scripts/mortality/sensitivity_model_helpers.R")

setDTthreads(2L)
setFixest_nthreads(1L)
workers <- as.integer(Sys.getenv("ZIP_TIME_WORKERS", "10"))
stopifnot(length(workers) == 1L, is.finite(workers), workers >= 1L)

parent <- "outputs/mortality/paper_sensitivity_34kt"
archive <- file.path(parent, "strict_temporal_permutation_v1_2026-11-19")
destination <- file.path(parent, "zip_time_fixed_effects_v1_2026-12-17")
dir.create(destination, recursive = TRUE, showWarnings = FALSE)
checkpoint_dir <- Sys.getenv("ZIP_TIME_CHECKPOINT_DIR", tempfile("zip_time_checkpoints_"))
dir.create(checkpoint_dir, recursive = TRUE, showWarnings = FALSE)

assignments <- fread(file.path(archive, "strict_temporal_permutation_assignments_34kt.csv"),
  select = c("permutation", "observed_impact_date", "placebo_impact_date")
)
permutation_ids <- seq_len(199L)
stopifnot(
  identical(sort(unique(assignments$permutation)), permutation_ids),
  all(assignments[, .N, by = permutation]$N == 77L),
  !anyDuplicated(assignments[, .(permutation, observed_impact_date)]),
  all(year(assignments$observed_impact_date) == year(assignments$placebo_impact_date)),
  all(wday(assignments$observed_impact_date) == wday(assignments$placebo_impact_date)),
  all(month(assignments$placebo_impact_date - 14L) %in% 5:11),
  all(month(assignments$placebo_impact_date + 13L) %in% 5:11)
)
saved_placebos <- fread(file.path(archive, "strict_temporal_permutation_estimates_34kt.csv"),
  select = c("permutation", "period_order", "log_rate_ratio")
)
stopifnot(nrow(saved_placebos) == 4L * length(permutation_ids))

message("Preparing the common May–November panel")
observed <- build_sensitivity_calendar(34L)
calendar <- observed$data[month(date) %in% 5:11]
excluded_event_days <- observed$data[!month(date) %in% 5:11 & event_period != "None", .N]
deaths <- load_sensitivity_deaths(34L, observed$complete_window_dates)
counts <- build_cause_daily_counts(deaths, "All diseases")
panel <- build_group_model_data(counts, calendar, "All ages")
panel[, `:=`(
  observed_code = as.integer(event_period) - 1L,
  period_code = 0L,
  zip_year = interaction(zip, year(date), drop = TRUE),
  zip_five_year = interaction(zip, (year(date) - 1985L) %/% 5L, drop = TRUE)
)]
panel[, c("event_period", "impact_date", "covid") := NULL]
setkey(panel, zip, date)

# Recover the original footprints before resolving overlaps between events.
source_days <- fread(observed$daily_panel_path, select = c("zip", "date", "rel_day"),
  colClasses = list(character = "zip")
)
zip_events <- unique(source_days[!is.na(rel_day), .(
  zip = factor(zip, levels = levels(panel$zip)),
  observed_impact_date = as.IDate(date) - as.integer(rel_day)
)])
stopifnot(
  !anyNA(zip_events$zip),
  all(assignments$observed_impact_date %in% zip_events$observed_impact_date),
  all(zip_events$observed_impact_date %in% assignments$observed_impact_date),
  !anyNA(panel$observed_code)
)
all_rows <- nrow(panel)
all_deaths <- sum(panel$deaths)
period_totals <- panel[, .(observed_zip_days = .N, observed_deaths = sum(deaths)),
  by = .(period_order = observed_code)
]
rm(source_days, observed, calendar, counts, deaths)
invisible(gc())

# The 1985-anchored blocks end with 2020–2022, so both alternatives absorb
# ZIP-by-COVID-period effects along with the time-invariant ZIP effects.
formulas <- list(
  current = deaths ~ i(period_code, ref = 0L) | zip + yw + dow + zip_covid,
  zip_year = deaths ~ i(period_code, ref = 0L) | zip_year + yw + dow,
  zip_five_year = deaths ~ i(period_code, ref = 0L) | zip_five_year + yw + dow
)
terms <- paste0("period_code::", 1:4)

fit_model <- function(specification, observed_fit = FALSE) {
  model <- fepois(formulas[[specification]], data = panel, lean = TRUE,
    vcov = if (observed_fit) ~zip + yw else "iid", notes = FALSE
  )
  estimates <- unname(coef(model)[terms])
  if (!isTRUE(model$convStatus) || length(estimates) != 4L || any(!is.finite(estimates))) {
    stop("Failed to obtain four converged estimates for ", specification)
  }
  result <- data.table(specification, period_order = 1:4,
    log_rate_ratio = estimates, model_rows = nobs(model)
  )
  if (observed_fit) {
    standard_errors <- unname(se(model)[terms])
    result[, `:=`(
      standard_error = standard_errors,
      ci_lower = exp(log_rate_ratio - 1.96 * standard_errors),
      ci_upper = exp(log_rate_ratio + 1.96 * standard_errors)
    )]
  }
  result
}

message("Fitting the three observed models on ", format(all_rows, big.mark = ","), " ZIP-days")
panel[, period_code := observed_code]
observed_estimates <- rbindlist(lapply(names(formulas), fit_model, observed_fit = TRUE))
panel[, period_code := 0L]
print(observed_estimates[, .(specification, period_order, rr = exp(log_rate_ratio), model_rows)])

placebo_rows <- function(id) {
  events <- merge(zip_events, assignments[permutation == id], by = "observed_impact_date",
    all.x = TRUE, sort = FALSE
  )
  expanded <- events[, .(rel_day = -14L:13L),
    by = .(zip, observed_impact_date, placebo_impact_date)
  ]
  expanded[, date := placebo_impact_date + rel_day]
  labels <- unique(expanded[order(zip, date, abs(rel_day), rel_day, placebo_impact_date)],
    by = c("zip", "date")
  )
  labels[, period_code := (rel_day + 14L) %/% 7L + 1L]
  rows <- panel[labels, on = .(zip, date), which = TRUE]
  stopifnot(!anyNA(rows), !anyDuplicated(rows), all(panel$observed_code[rows] == 0L))
  list(rows = rows, codes = labels$period_code)
}

replay_ids <- c(1L, 100L, 199L)
message("Checking the archived current-specification placebos against replayed fits")
for (id in replay_ids) {
  labels <- placebo_rows(id)
  set(panel, i = labels$rows, j = "period_code", value = labels$codes)
  replay <- fit_model("current")
  expected <- saved_placebos[permutation == id][order(period_order)]$log_rate_ratio
  stopifnot(max(abs(replay$log_rate_ratio - expected)) < 1e-7)
  set(panel, i = labels$rows, j = "period_code", value = 0L)
}

checkpoint_paths <- file.path(checkpoint_dir, sprintf("placebo_%03d.rds", permutation_ids))
alternatives <- setdiff(names(formulas), "current")

fit_placebo <- function(id) {
  if (file.exists(checkpoint_paths[id])) return(TRUE)
  labels <- placebo_rows(id)
  set(panel, i = labels$rows, j = "period_code", value = labels$codes)
  on.exit(set(panel, i = labels$rows, j = "period_code", value = 0L))
  estimates <- rbindlist(lapply(alternatives, fit_model))
  estimates[, permutation := id]
  temporary <- paste0(checkpoint_paths[id], ".tmp")
  saveRDS(estimates, temporary)
  stopifnot(file.rename(temporary, checkpoint_paths[id]))
  if (id <= workers || id %% 10L == 0L) message("Completed paired placebo ", id, " / 199")
  TRUE
}

message("Fitting the annual and five-year models on the 199 saved calendars")
setDTthreads(1L)
completed <- parallel::mclapply(permutation_ids, fit_placebo,
  mc.cores = workers, mc.preschedule = TRUE, mc.set.seed = FALSE
)
if (!all(vapply(completed, isTRUE, logical(1L)))) stop("Some placebo fits failed.")

placebo_estimates <- rbindlist(c(
  list(saved_placebos[, `:=`(specification = "current", model_rows = NA_integer_)]),
  lapply(checkpoint_paths, readRDS)
), use.names = TRUE)
stopifnot(
  all(is.finite(placebo_estimates$log_rate_ratio)),
  all(placebo_estimates[, .N, by = .(specification, permutation)]$N == 4L),
  all(placebo_estimates[, uniqueN(permutation), by = specification]$V1 == 199L),
  !anyDuplicated(placebo_estimates[, .(specification, permutation, period_order)])
)

summarize_specification <- function(key) {
  target <- copy(observed_estimates[specification == key][order(period_order)])
  reference <- dcast(placebo_estimates[specification == key],
    permutation ~ period_order, value.var = "log_rate_ratio"
  )
  null <- as.matrix(reference[, -"permutation"])
  center <- apply(null, 2L, median)
  spread <- apply(null, 2L, sd)
  stopifnot(all(is.finite(spread) & spread > 0))
  observed_z <- (target$log_rate_ratio - center) / spread
  standardized <- sweep(sweep(null, 2L, center, "-"), 2L, spread, "/")
  null_max <- apply(standardized, 1L, max)
  tail_p <- function(observed_statistic, null_statistics) {
    (1 + sum(null_statistics >= observed_statistic)) / (1 + length(null_statistics))
  }
  target[, `:=`(
    period = sensitivity_period_levels[-1L],
    observed_rr = exp(log_rate_ratio),
    placebo_median_rr = apply(exp(null), 2L, median),
    placebo_rr_025 = apply(exp(null), 2L, quantile, probs = 0.025),
    placebo_rr_975 = apply(exp(null), 2L, quantile, probs = 0.975),
    p_permutation_one_sided = mapply(tail_p, log_rate_ratio, as.data.frame(null)),
    p_max_t = vapply(observed_z, tail_p, numeric(1L), null_statistics = null_max),
    p_global_max_t = tail_p(max(observed_z), null_max),
    permutations = nrow(null),
    panel_zip_days = all_rows,
    panel_deaths = all_deaths,
    observed_event_zip_days_outside_may_november = excluded_event_days
  )]
  stopifnot(all(target$p_max_t >= target$p_permutation_one_sided))
  target[period_totals, on = .(period_order), `:=`(
    observed_zip_days = i.observed_zip_days, observed_deaths = i.observed_deaths
  )]
  target
}

comparison <- rbindlist(lapply(names(formulas), summarize_specification))
setcolorder(comparison, c("specification", "period", "period_order", "observed_rr",
  "ci_lower", "ci_upper", "placebo_median_rr", "p_max_t", "p_global_max_t"))
fwrite(comparison, file.path(destination, "all_cause_34kt_fixed_effects_comparison.csv"))
fwrite(placebo_estimates, file.path(destination, "all_cause_34kt_placebo_estimates.csv"))
print(comparison[, .(specification, period, observed_rr, placebo_median_rr, p_max_t, p_global_max_t)])
message("Completed. Results in ", destination)
