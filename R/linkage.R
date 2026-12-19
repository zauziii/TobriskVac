clean_infections <- function(raw, cfg) {
  x <- standard_names(raw, "TTR")
  need(x, c("gumm85id", "tilastointipvm"), "TTR")
  covid <- rep(TRUE, nrow(x))
  if ("mikrobi" %in% names(x)) {
    covid <- tolower(plain_text(x$mikrobi)) %in% tolower(cfg$covid_code)
    if (nrow(x) && !any(covid)) stop("No matching COVID code. Check Mikrobi and covid_code.")
  }
  end <- min(c(cfg$infection_end, cfg$dose_end))
  cases <- data.frame(id = link_id(x$gumm85id[covid]), day = registry_day(x$tilastointipvm[covid]))
  undated <- is.na(cases$day)
  unknown_ids <- unique(cases$id[undated & !is.na(cases$id)])
  use <- !is.na(cases$id) & !undated & cases$day > cfg$infection_start & cases$day <= end
  dated <- unique(cases[use, , drop = FALSE])
  audit <- c(source_rows = nrow(x), nonmatching_code = sum(!covid),
             missing_id = sum(is.na(cases$id)), unresolved_dates = sum(undated),
             duplicate_person_days = sum(use) - nrow(dated), in_window = nrow(dated))
  list(cases = dated, unknown_ids = unknown_ids, audit = audit)
}

# Join dates only to the event table. The baseline receives one summary per person.
infection_summary <- function(cases, cohort) {
  events <- dplyr::inner_join(cases, cohort[c("id", "dose1", "dose2")],
                              by = "id", relationship = "many-to-one")
  dplyr::summarise(dplyr::group_by(events, id),
    any_case = 1L,
    pre = as.integer(any(is.na(dose1) | day < dose1)),
    gap = as.integer(any(!is.na(dose1) & day > dose1 & (is.na(dose2) | day < dose2))),
    same_day = as.integer(any(day == dose1 | day == dose2, na.rm = TRUE)),
    .groups = "drop"
  )
}

link_registers <- function(baseline, vaccinations, infections) {
  doses <- dose_summary(vaccinations$doses)
  x <- dplyr::left_join(baseline, doses, by = "id", relationship = "one-to-one")
  x$n_doses[is.na(x$n_doses)] <- 0L
  x$undated_vaccine <- x$id %in% vaccinations$unknown_ids
  for (k in 1:3) {
    flag <- as.integer(x$n_doses >= k)
    # A missing date cannot overturn a known positive, but a negative may be uncertain.
    flag[flag == 0L & x$undated_vaccine] <- NA_integer_
    x[[c(outcomes, "event_3doses")[k]]] <- flag
  }
  infection <- infection_summary(infections$cases, x)
  x <- dplyr::left_join(x, infection, by = "id", relationship = "one-to-one")
  x$undated_case <- x$id %in% infections$unknown_ids
  for (v in c("any_case", "pre", "gap", "same_day")) {
    x[[v]][is.na(x[[v]])] <- 0L
    x[[v]][x$undated_case & x[[v]] == 0L] <- NA_integer_
  }
  x$pre[x$undated_vaccine] <- NA_integer_
  x$gap[x$undated_vaccine] <- NA_integer_
  # These descriptive indicators require the relevant dose(s) to have occurred.
  x$before_first <- ifelse(x$n_doses >= 1L, x$pre, NA_integer_)
  x$between_doses <- ifelse(x$n_doses >= 2L, x$gap, NA_integer_)
  stopifnot(nrow(x) == nrow(baseline), identical(x$id, baseline$id),
            !anyDuplicated(x$id), all(x$event_2doses <= x$event_1dose, na.rm = TRUE),
            all(x$event_3doses <= x$event_2doses, na.rm = TRUE))
  x
}

prepare_cohort <- function(inputs, cfg) {
  base <- prepare_baseline(inputs$wave18, inputs$wave20)
  vaccines <- clean_vaccinations(inputs$vaccines, cfg)
  infections <- clean_infections(inputs$infections, cfg)
  x <- link_registers(base, vaccines, infections)
  complete_base <- stats::complete.cases(x[c("age_cont", "sex", adjusters)])
  x$eligible <- complete_base & stats::complete.cases(x[outcomes])
  x$timing_ok <- !x$undated_case & !x$undated_vaccine
  totals <- lapply(split(x, x$wave), function(d) {
    data.frame(
      wave = as.character(d$wave[1]), raw = if (d$wave[1] == "2018") nrow(inputs$wave18) else nrow(inputs$wave20),
      after_consent = nrow(d), matched_doses = sum(d$n_doses > 0),
      matched_cases = sum(d$any_case == 1, na.rm = TRUE),
      dose_date_unresolved = sum(d$undated_vaccine), case_date_unresolved = sum(d$undated_case),
      same_day_case = sum(d$same_day == 1, na.rm = TRUE),
      complete_covariates = sum(stats::complete.cases(d[c("age_cont", "sex", adjusters)])),
      analysis_n = sum(d$eligible), imputation_needed = sum(d$eligible & !stats::complete.cases(d[tobacco_vars])),
      at_least_1 = sum(d$event_1dose[d$eligible]), at_least_2 = sum(d$event_2doses[d$eligible]),
      at_least_3 = sum(d$event_3doses[d$eligible], na.rm = TRUE),
      unknown_3 = sum(is.na(d$event_3doses[d$eligible]))
    )
  })
  measures <- c("age_cont", "sex", adjusters, tobacco_vars, outcomes, "event_3doses", "any_case")
  missing <- lapply(split(x, x$wave), function(d) {
    n <- colSums(is.na(d[measures]))
    data.frame(wave = as.character(d$wave[1]), variable = names(n), missing = n,
               total = nrow(d), percent = 100 * n / nrow(d))
  })
  interval <- function(days, label) {
    z <- as.numeric(stats::na.omit(days))
    data.frame(interval = label, n = length(z), mean_days = if (length(z)) mean(z) else NA_real_,
               median_days = if (length(z)) stats::median(z) else NA_real_)
  }
  valid <- x[x$eligible & !x$undated_vaccine, ]
  intervals <- rbind(interval(valid$dose2 - valid$dose1, "1 to 2"),
                     interval(valid$dose3 - valid$dose2, "2 to 3"))
  vaccines$audit <- c(vaccines$audit, linked_doses = sum(x$n_doses))
  infections$audit <- c(infections$audit, linked_case_days = sum(infections$cases$id %in% x$id))
  counts <- c(vaccines$audit, infections$audit)
  audit <- data.frame(source = rep(c("vaccines", "TTR"), c(length(vaccines$audit), length(infections$audit))),
                      metric = names(counts), rows = unname(counts))
  products <- as.data.frame(table(product = vaccines$doses$product), responseName = "dated_doses")
  dose_counts <- dplyr::count(x, wave, n_doses, undated_vaccine, eligible, name = "participants")
  # No identifiers, batches or dates are passed to imputation, model fitting or reports.
  x[c("id", "dose1", "dose2", "dose3")] <- NULL
  list(data = x, flow = do.call(rbind, totals), missingness = do.call(rbind, missing),
       registry = audit, intervals = intervals, products = products, dose_counts = dose_counts)
}
