# Run from the project root with Rscript tests/run_tests.R
source("R/load.R")
source("tests/synthetic.R")
check_packages(real_data = FALSE)
cfg <- settings()
cfg$m <- 2L
cfg$maxit <- 2L

must_fail <- function(expr, pattern) {
  problem <- tryCatch({ force(expr); NULL }, error = identity)
  stopifnot(inherits(problem, "error"), grepl(pattern, conditionMessage(problem)))
}
near <- function(a, b) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-8))

message("Checking dates, keys and vaccine decisions")
stopifnot(identical(link_id(c(" 001", "00123 ", "")), c("001", "00123", NA_character_)))
if (requireNamespace("haven", quietly = TRUE)) {
  tagged <- haven::labelled(c(1, 23, NA), c(one = 1))
  stopifnot(identical(link_id(tagged), c("1", "23", NA_character_)))
}
must_fail(link_id(1e16), "as text")
must_fail(registry_day(43000), "origin")
stopifnot(all(registry_day(c("20210201", "2021-02-01", "1.2.2021")) == as.Date("2021-02-01")),
          is.na(registry_day("20210229")), is.na(registry_day("       .")))
raw <- data.frame(
  gumm85id = c("001", "001", "001", "001", "002", "002", "004", "005", "006", "006", "006"),
  vaccine_date = c("20210301", "     .", "20210101", "20210405", "20210125", "20210130",
                   "bad", "20210401", "20210110", "20210210", "20210410"),
  kaynti_alkoi_pvm = c(NA, "20210101", rep(NA, 9)),
  vaccine_name = c("Moderna", "0", "Comirnaty", "0", "Covid-19 vaccine moderna", "0",
                   "Moderna", "", "Pfizer", "Pfizer", "Pfizer"),
  laake_kauppanimi = c(rep("", 7), "Moderna", "", "", ""),
  rokote_eranro = c(NA, "gh 9851", "XYZ", "GH9851", "Z", "DT374A", "A", NA, NA, NA, NA),
  laakeaine = c("J07", "J07BX03", "J07BX03", "J07BX03", "-1", "J07BX03",
                "J07", "J07", "J07BX03", "J07BX03", "J07BX03")
)
# Check scoped overrides, invalid lots and exact matching without partial matches.
rules <- read_rules(cfg$batches)
check <- raw[rep(1, 8), ]
check$laakeaine <- c("J07BX03", "J07BX03", "0", "-2", "0", "-2", "J07BX03", "J07BX03")
check$vaccine_name <- rep("0", 8L)
check$rokote_eranro <- c("ABV3025", "FE 3065", "ABV3025", "fe3065", "3000489",
                        "000057A", "V3H64", "V3H64-extra")
classification <- classify_vaccines(check, rules)
stopifnot(classification$product[3] == "vaxzevria", classification$product[4] == "comirnaty",
          !any(classification$accepted[5:7]), classification$accepted[8])
v <- clean_vaccinations(raw, cfg)
stopifnot(v$audit["visit_dates_used"] == 1, v$audit["repeated_known_batch"] == 1,
          v$audit["same_day_removed"] == 1, v$audit["excluded_by_batch"] == 1,
          v$audit["unresolved_dates"] == 1, identical(v$unknown_ids, "004"),
          v$doses$product[1] == "comirnaty", nrow(v$doses) == 7)
cfg2 <- cfg
cfg2$deduplicate_batches <- FALSE
stopifnot(nrow(clean_vaccinations(raw, cfg2)$doses) == 8)
cfg2$dose_end <- as.Date("2021-03-01")
stopifnot(nrow(clean_vaccinations(raw, cfg2)$doses) == 5)
cases <- data.frame(
  GUMM85ID = c(rep("001", 5), "002", "003", "003", "005", "006", "006", "006"),
  tilastointipvm = c("2020-12-30", "2021-02-01", "2021-02-01", "2021-01-01", "2021-03-01",
                     "2021-02-05", "2020-02-01", "2021-08-23", "2021-08-24",
                     "2021-01-10", "2021-02-10", "2021-01-12"),
  Mikrobi = c(rep(cfg$covid_code, 11), "another code")
)
ttr <- clean_infections(cases, cfg)
ids <- data.frame(id = sprintf("%03d", 1:6))
linked <- link_registers(ids, v, ttr)
stopifnot(identical(linked$id, ids$id), ttr$audit["duplicate_person_days"] == 1,
          identical(linked$n_doses, c(2L, 1L, 0L, 0L, 1L, 3L)),
          identical(linked$event_2doses, c(1L, 0L, 0L, NA_integer_, 0L, 1L)),
          linked$pre[1] == 1L, linked$gap[1] == 1L,
          linked$gap[2] == 1L, is.na(linked$between_doses[2]),
          linked$pre[3] == 1L, is.na(linked$before_first[3]),
          linked$any_case[5] == 0L, linked$same_day[6] == 1L,
          linked$pre[6] == 0L, linked$gap[6] == 0L)
empty <- link_registers(ids, clean_vaccinations(raw[0, ], cfg), clean_infections(cases[0, ], cfg))
stopifnot(all(empty$n_doses == 0), all(empty$any_case == 0))

message("Checking consent, survey design and participant counts")
inp <- synthetic_inputs(n = 1000L)
cohort <- prepare_cohort(inp, cfg)
stopifnot(nrow(cohort$data) == sum(inp$wave18$consent_reg == 1) + nrow(inp$wave20),
          !any(c("id", "gumm85id", "dose1") %in% names(cohort$data)),
          nlevels(cohort$data$stratum) == 8L)
bad <- inp
bad$wave20$GUMM85ID[1] <- bad$wave20$GUMM85ID[2]
must_fail(prepare_cohort(bad, cfg), "Repeated baseline")
bad <- inp
bad$wave20$w_analysis_suomi[1] <- 0
must_fail(prepare_cohort(bad, cfg), "weights")
bad <- inp
bad$wave20$smoke_cur_never[4] <- 99
must_fail(prepare_cohort(bad, cfg), "Unexpected code")
des <- make_design(cohort, cfg)
stopifnot(nrow(des$variables) == sum(cohort$flow$analysis_n), age_check(des)$df1 == cfg$age_df - 1L)
plan <- model_plan(des$variables, TRUE)
stopifnot(length(plan) == 20L, length(model_plan(des$variables)) == 12L)
for (s in plan) {
  rhs <- all.vars(s$formula[[3]])
  stopifnot(!any(c(outcomes, "event_3doses") %in% rhs))
  if (s$model == "M6") stopifnot(all(c("pre", "gap") %in% rhs))
}
message("Checking multiple imputation and pooled survey estimates")
imp <- impute_tobacco(des$variables, cfg)
stopifnot(all(imp$method[tobacco_vars] == "polyreg"),
          all(imp$predictorMatrix[tobacco_vars, outcomes] == 1),
          all(diag(imp$predictorMatrix) == 0), all(imp$method[outcomes] == ""))
completed <- lapply(1:cfg$m, function(i) complete_design(des, imp, i))
for (obj in completed) {
  for (vname in tobacco_vars) {
    old <- des$variables[[vname]]
    observed <- !is.na(old)
    stopifnot(identical(old[observed], obj$variables[[vname]][observed]))
  }
}
res <- run_models(des, imp, cfg)
stopifnot(nrow(res$estimates) == 30L, all(res$estimates$n == nrow(des$variables)),
          all(res$estimates$lower_95 < res$estimates$PR), all(res$estimates$PR < res$estimates$upper_95),
          all(res$table$sets_used == cfg$m))
# Recalculate one crude contrast directly from weighted proportions and its
# total variance from within- and between-imputation components.
rates <- function(o) {
  x <- o$variables
  vapply(split(x, x$smoking_status), function(y) weighted.mean(y$event_2doses, y$weight), numeric(1))
}
logs <- vapply(completed, function(o) log(rates(o)[2] / rates(o)[1]), numeric(1))
within <- vapply(completed, function(o) {
  model <- survey::svyglm(event_2doses ~ smoking_status, design = o, family = quasipoisson())
  vcov(model)[2, 2]
}, numeric(1))
row <- subset(res$estimates, model == "M1" & group == "daily smoker" & outcome == "event_2doses")
stopifnot(nrow(row) == 1L, near(row$PR, exp(mean(logs))),
          near(row$SE_log^2, mean(within) + (1 + 1 / cfg$m) * var(logs)),
          near(row$lower_95, exp(mean(logs) - qt(0.975, row$df) * row$SE_log)))
cell <- subset(res$table, exposure == "smoking_status" & group == "daily smoker" &
                 wave == "2018" & variable == "event_2doses")
expected <- vapply(completed, function(o) {
  y <- subset(o$variables, wave == "2018" & smoking_status == "daily smoker")
  weighted.mean(y$event_2doses, y$weight) * 100
}, numeric(1))
stopifnot(near(cell$weighted_estimate, mean(expected)))
message("Checking complete data and optional models")
full <- make_design(prepare_cohort(synthetic_inputs(n = 1000L, incomplete = FALSE), cfg), cfg)
stopifnot(is.null(impute_tobacco(full$variables, cfg)))
cfg$exploratory <- TRUE
no_mi <- run_models(full, NULL, cfg)
stopifnot(nrow(no_mi$estimates) == 50L, all(no_mi$estimates$datasets == 1L),
          sum(no_mi$estimates$exploratory) == 20L)
message("All TobriskVac tests passed.")
