tobacco_vars <- c("smoking_status", "snus_status", "ecig_nic_status",
                  "ecig_nonic_status", "nrt_status")
adjusters <- c("educ_tertiles", "maritalstatus_bin", "mother_tongue",
               "involvement_attend_j", "fs_shp_koodi")
outcomes <- c("event_1dose", "event_2doses")
exposures <- c("smoking_status", "snus_status")

prepare_wave <- function(raw, year) {
  stopifnot(year %in% c(2018L, 2020L))
  x <- standard_names(raw, paste("FinSote", year))
  suffix <- if (year == 2018L) "1" else "_suomi"
  design <- paste0(c("rg_n", "rg_stratum", "w_analysis"), suffix)
  alt <- paste0("smoke_altprod_", c("snus", "nic_ecig", "non_nic_ecig", "nic_substitute"))
  need(x, c("gumm85id", "ika2", "sukupuoli", "educ_years", "maritalstatus", "kieliryhma",
            "involvement_attend_j", "fs_shp_koodi", "smoke_cur_never", alt, design,
            if (year == 2018L) "consent_reg"), paste("FinSote", year))

  # Keep the original ranking population. ntile can split ties in file order.
  years <- as_number(x$educ_years, "educ_years")
  tertile <- dplyr::ntile(years, 3L)
  keep <- if (year == 2018L) as_number(x$consent_reg, "consent_reg") %in% 1 else rep(TRUE, nrow(x))
  x <- x[keep, , drop = FALSE]
  if (!nrow(x)) stop("No eligible participants in ", year)
  y <- data.frame(
    id = link_id(x$gumm85id),
    wave = as.character(year),
    fpc = as_number(x[[design[1]]], design[1]),
    stratum = plain_text(x[[design[2]]]),
    weight = as_number(x[[design[3]]], design[3]),
    age_cont = as_number(x$ika2, "IKA2"),
    sex = as_category(x$sukupuoli, c("male", "female"), "sex"),
    fs_shp_koodi = plain_text(x$fs_shp_koodi),
    educ_years = years[keep],
    educ_tertiles = factor(tertile[keep], 1:3, c("low", "medium", "high")),
    maritalstatus_bin = as_category(x$maritalstatus,
      rep(c("married or cohabiting", "separated, single or widowed"), c(2, 3)), "maritalstatus"),
    mother_tongue = as_category(x$kieliryhma, c("Finnish", "Swedish", "other", "other"), "kieliryhma"),
    involvement_attend_j = as_category(x$involvement_attend_j,
      c("no participation", "active", "occasional"), "involvement_attend_j"),
    smoking_status = stats::relevel(as_category(x$smoke_cur_never,
      c("daily smoker", "occasional", "former smoker", "never smoker"), "smoking"), "never smoker")
  )
  for (i in seq_along(alt)) {
    status <- as_category(x[[alt[i]]], c("current user", "current user", "former user", "never user"), alt[i])
    y[[tobacco_vars[i + 1L]]] <- stats::relevel(status, "never user")
  }
  y
}

prepare_baseline <- function(wave18, wave20) {
  x <- rbind(prepare_wave(wave18, 2018L), prepare_wave(wave20, 2020L))
  if (anyNA(x$id)) stop("Missing baseline linkage IDs. Resolve these before counting doses.")
  if (anyDuplicated(x$id)) {
    stop("Repeated baseline IDs within or across waves. Resolve repeat participation before analysis.")
  }
  x$wave <- factor(x$wave)
  x$fs_shp_koodi <- factor(x$fs_shp_koodi)
  # A reused stratum label represents separate sampling in each wave.
  x$stratum <- interaction(x$wave, x$stratum, drop = TRUE)
  if (anyNA(x$stratum) || any(!is.finite(x$weight) | x$weight <= 0) ||
      any(!is.finite(x$fpc) | x$fpc <= 0)) {
    stop("Check missing strata, nonpositive weights and finite population corrections.")
  }
  sizes <- split(x$fpc, x$stratum)
  bad <- vapply(sizes, function(z) length(unique(z)) != 1L ||
                  (z[1] > 1 && z[1] < length(z)), logical(1))
  if (any(bad) || (any(x$fpc < 1) && any(x$fpc > 1))) {
    stop("Check FPC units, consistency and stratum sizes within waves.")
  }
  if (any(vapply(sizes, function(z) length(z) == 1L && z[1] != 1, logical(1)))) {
    stop("A non-certainty stratum has just one respondent. Review the survey design.")
  }
  x
}
