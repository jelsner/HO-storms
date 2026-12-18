#!/usr/bin/env Rscript

source("scripts/mortality/sensitivity_model_helpers.R")

setDTthreads(2L)
setFixest_nthreads(1L)
workers <- as.integer(Sys.getenv("CAUSE_AGE_ZIP_TIME_WORKERS", "8"))
stopifnot(is.finite(workers), workers >= 1L)

parent <- "outputs/mortality/paper_sensitivity_34kt"
version <- "cause_age_zip_time_v1_2026-12-17"
destination <- file.path(parent, version)
dir.create(destination, recursive = TRUE, showWarnings = FALSE)
checkpoint_dir <- Sys.getenv("CAUSE_AGE_ZIP_TIME_CHECKPOINT_DIR", tempfile("cause_age_zip_time_"))
dir.create(checkpoint_dir, recursive = TRUE, showWarnings = FALSE)

wind_threshold <- 34L
causes <- sensitivity_retained_causes
ages <- sensitivity_age_levels
prioritized_causes <- c("Cardiovascular", "Respiratory", "Injuries", "Neuropsychiatric disorders")
periods <- sensitivity_period_levels[-1L]

message("Preparing the common May–November calendar and mortality counts")
calendar_result <- build_sensitivity_calendar(wind_threshold)
calendar <- calendar_result$data[month(date) %in% 5:11, .(zip, date, event_period, yw, dow)]
calendar[, `:=`(
  zip_year = interaction(zip, year(date), drop = TRUE),
  zip_five_year = interaction(zip, (year(date) - 1985L) %/% 5L, drop = TRUE)
)]
setorder(calendar, zip, date)
deaths <- load_sensitivity_deaths(wind_threshold, calendar_result$complete_window_dates)
deaths <- deaths[month(date) %in% 5:11]
cause_masks <- build_cause_masks(deaths$year, deaths$code)[causes]
rm(calendar_result)
invisible(gc())

# The 1985-anchored blocks end with 2020–2022. Both models absorb the
# original ZIP and ZIP-by-COVID effects into the new ZIP-time intercepts.
formulas <- list(
  zip_year = deaths ~ i(event_period, ref = "None") | zip_year + yw + dow,
  zip_five_year = deaths ~ i(event_period, ref = "None") | zip_five_year + yw + dow
)
analysis_roles <- c(zip_year = "Primary", zip_five_year = "Sensitivity")

fit_stratum <- function(model_data, cause, age_group, specification) {
  fit <- fepois(formulas[[specification]], data = model_data, vcov = ~zip + yw,
    notes = FALSE, lean = FALSE, nthreads = 1L
  )
  model_id <- paste(sensitivity_slugify(cause), match(age_group, ages), specification, sep = "__")
  if (!isTRUE(fit$convStatus)) stop("Model did not converge: ", model_id)

  estimates <- extract_sensitivity_estimates(fit, "event_period::")
  setnames(estimates, "term", "period")
  stopifnot(setequal(estimates$period, periods), nrow(estimates) == length(periods),
    all(is.finite(estimates$log_rate_ratio)), all(is.finite(estimates$standard_error)),
    all(is.finite(estimates$p_value)))

  # Recover the estimation rows from fixest after its zero-stratum exclusions.
  used <- fixest::obs(fit)
  stopifnot(length(used) == nobs(fit), !anyDuplicated(used),
    all(used >= 1L & used <= nrow(model_data)))
  kept <- rep(FALSE, nrow(model_data))
  kept[used] <- TRUE
  in_event <- model_data$event_period != "None"
  event_sample <- model_data[in_event, .(event_period, zip_year, deaths)]
  event_sample[, retained := kept[in_event]]

  window_counts <- event_sample[, .(
    event_zip_days_input = .N,
    event_zip_days_retained = sum(retained),
    event_deaths_input = sum(deaths),
    event_deaths_retained = sum(deaths[retained]),
    event_zip_years_input = uniqueN(zip_year),
    event_zip_years_retained = uniqueN(zip_year[retained])
  ), by = .(period = as.character(event_period))]
  window_counts[, `:=`(
    event_deaths_removed = event_deaths_input - event_deaths_retained,
    event_zip_years_removed = event_zip_years_input - event_zip_years_retained
  )]
  diagnostics <- data.table(
    model_id, cause, age_group, specification, analysis_role = unname(analysis_roles[specification]),
    wind_threshold_kt = wind_threshold, analysis_version = version,
    zip_days_input = nrow(model_data), zip_days_retained = nobs(fit),
    deaths_input = sum(model_data$deaths), deaths_retained = sum(model_data$deaths[used]),
    zip_years_input = uniqueN(model_data$zip_year),
    zip_years_retained = uniqueN(model_data$zip_year[used]),
    event_zip_days_input = nrow(event_sample), event_zip_days_retained = sum(event_sample$retained),
    event_deaths_input = sum(event_sample$deaths),
    event_deaths_retained = sum(event_sample$deaths[event_sample$retained]),
    event_zip_years_input = uniqueN(event_sample$zip_year),
    event_zip_years_retained = uniqueN(event_sample$zip_year[event_sample$retained]),
    converged = isTRUE(fit$convStatus)
  )
  diagnostics[, `:=`(
    zip_days_removed = zip_days_input - zip_days_retained,
    zip_years_removed = zip_years_input - zip_years_retained,
    event_deaths_removed = event_deaths_input - event_deaths_retained,
    event_zip_years_removed = event_zip_years_input - event_zip_years_retained
  )]
  stopifnot(sum(window_counts$event_deaths_retained) == diagnostics$event_deaths_retained,
    sum(window_counts$event_zip_days_retained) == diagnostics$event_zip_days_retained)
  estimates <- merge(estimates, window_counts, by = "period", sort = FALSE)
  estimates[, `:=`(
    model_id = model_id, cause = cause, age_group = age_group, specification = specification,
    analysis_role = unname(analysis_roles[specification]), wind_threshold_kt = wind_threshold,
    analysis_version = version, period_order = match(period, periods)
  )]
  list(estimates = estimates, diagnostics = diagnostics)
}

fit_cause <- function(cause_index) {
  cause <- causes[cause_index]
  path <- file.path(checkpoint_dir, sprintf("cause_%02d.rds", cause_index))
  if (file.exists(path)) return(readRDS(path))
  counts <- build_cause_daily_counts(deaths, cause, cause_masks[[cause]])
  results <- lapply(ages, function(age) {
    model_data <- build_group_model_data(counts, calendar, age)
    result <- lapply(names(formulas), function(specification) {
      fit_stratum(model_data, cause, age, specification)
    })
    message("Completed ", cause, " / ", age, " under both specifications")
    invisible(gc())
    result
  })
  results <- unlist(results, recursive = FALSE)
  temporary <- paste0(path, ".tmp")
  saveRDS(results, temporary)
  stopifnot(file.rename(temporary, path))
  results
}

message("Fitting ", length(causes) * length(ages) * length(formulas), " models")
setDTthreads(1L)
outputs <- parallel::mclapply(seq_along(causes), fit_cause,
  mc.cores = min(workers, length(causes)), mc.preschedule = FALSE, mc.set.seed = FALSE
)
if (!all(vapply(outputs, function(x) is.list(x) && length(x) == 8L, logical(1L)))) {
  stop("At least one cause did not finish all eight models.")
}
outputs <- unlist(outputs, recursive = FALSE)
estimates <- rbindlist(lapply(outputs, `[[`, "estimates"))
diagnostics <- rbindlist(lapply(outputs, `[[`, "diagnostics"))

stopifnot(nrow(diagnostics) == 64L, nrow(estimates) == 256L,
  !anyDuplicated(diagnostics$model_id), !anyDuplicated(estimates[, .(model_id, period)]),
  all(estimates$event_deaths_removed >= 0L), all(diagnostics$zip_years_removed >= 0L),
  all(diagnostics$event_zip_years_removed >= 0L),
  all(estimates[, uniqueN(event_deaths_input), by = .(cause, age_group, period)]$V1 == 1L),
  all(estimates[, sum(event_deaths_input[age_group != "All ages"]) ==
    event_deaths_input[age_group == "All ages"], by = .(specification, cause, period)]$V1))

estimates[, analysis_tier := fcase(
  cause == "All diseases", "Primary",
  cause %chin% prioritized_causes, "Prioritized secondary",
  default = "Exploratory"
)]
estimates[, q_within_analysis_tier := p.adjust(p_value, method = "BH"),
  by = .(specification, analysis_tier)]
estimates[, q_all_cause_specific := NA_real_]
estimates[cause != "All diseases", q_all_cause_specific := p.adjust(p_value, method = "BH"),
  by = specification]
stopifnot(identical(sort(estimates[, .N, by = .(specification, analysis_tier)]$N),
  c(16L, 16L, 48L, 48L, 64L, 64L)))

reference <- fread(file.path(parent, "zip_time_fixed_effects_v1_2026-12-17",
  "all_cause_34kt_fixed_effects_comparison.csv"))
all_age_check <- merge(estimates[cause == "All diseases" & age_group == "All ages",
  .(specification, period, log_rate_ratio, observations)],
  reference[specification %chin% names(formulas),
    .(specification, period, reference_log_rr = log_rate_ratio, reference_rows = model_rows)],
  by = c("specification", "period"))
stopifnot(nrow(all_age_check) == 8L,
  max(abs(all_age_check$log_rate_ratio - all_age_check$reference_log_rr)) < 1e-7,
  all(all_age_check$observations == all_age_check$reference_rows))

sort_results <- function(table, extra = character()) {
  table[, `:=`(cause_order = match(cause, causes), age_order = match(age_group, ages),
    specification_order = match(specification, names(formulas)))]
  setorderv(table, c("cause_order", "age_order", "specification_order", extra))
  table[, c("cause_order", "age_order", "specification_order") := NULL]
  setcolorder(table, c("model_id", "cause", "age_group", "specification", "analysis_role"))
}
sort_results(estimates, "period_order")
sort_results(diagnostics)
fwrite(estimates, file.path(destination, "event_period_estimates_and_retention.csv"))
fwrite(diagnostics, file.path(destination, "model_retention.csv"))
message("Completed and verified 64 models and 256 event-period estimates in ", destination)
