batch_key <- function(x) toupper(gsub("[[:space:]]+", "", plain_text(x)))

read_rules <- function(path) {
  tab <- utils::read.csv(path, colClasses = "character", na.strings = "")
  need(tab, c("ingredient", "batch", "decision"), "Batch file")
  tab$batch <- batch_key(tab$batch)
  if (anyNA(tab) || anyDuplicated(tab[c("ingredient", "batch")]) ||
      !all(tab$ingredient %in% c("J07BX03", "0", "-2")) ||
      !all(tab$decision %in% c("comirnaty", "spikevax", "vaxzevria", "exclude"))) {
    stop("Check batch decisions, empty fields and duplicated keys.")
  }
  tab
}

# These are local registry heuristics. Keep ambiguous aliases conditional on
# batch evidence, and keep batch overrides specific to their ingredient code.
classify_vaccines <- function(x, rules) {
  code <- toupper(plain_text(x$laakeaine))
  name <- tolower(plain_text(x$vaccine_name))
  trade <- tolower(plain_text(x$laake_kauppanimi))
  name[is.na(name)] <- trade[is.na(name)]
  batch <- batch_key(x$rokote_eranro)
  at <- match(paste(code, batch), paste(rules$ingredient, rules$batch))
  rule <- rules$decision[at]
  excluded <- rule %in% "exclude"
  primary <- code %in% "J07BX03" & !excluded
  product <- dplyr::case_when(
    grepl("astra|vaxzevria|vaxevria", name) ~ "vaxzevria",
    grepl("moder|spikevax", name) ~ "spikevax",
    grepl("comi|naty|bnt162|pfizer|biontech", name) ~ "comirnaty",
    primary & grepl("rokotteet", name) ~ "comirnaty",
    primary & grepl("janssen", name) ~ "janssen",
    primary & grepl("nuvaxovid", name) ~ "nuvaxovid",
    TRUE ~ NA_character_
  )
  accepted <- primary | (code %in% "J07" & name %in% "moderna") |
    (code %in% "-1" & name %in% "covid-19 vaccine moderna")
  # 0 may borrow evidence from J07BX03. -2 may also use accepted 0 batches.
  trusted <- unique(batch[primary & !is.na(batch)])
  for (group in c("0", "-2")) {
    candidate <- code %in% group & !excluded
    known <- candidate & batch %in% trusted
    weak <- dplyr::case_when(
      grepl("com|bnt162|bio|naty|coernity|corm", name) ~ "comirnaty",
      grepl("astr|vaxevria|covid-19 vaccine a[sz]|aztra", name) ~ "vaxzevria",
      grepl("mod|derna|monerda", name) ~ "spikevax",
      TRUE ~ NA_character_
    )
    fill <- known & is.na(product)
    product[fill] <- weak[fill]
    override <- known & !is.na(rule)
    product[override] <- rule[override]
    accepted <- accepted | (candidate & !is.na(product))
    trusted <- union(trusted, batch[candidate & accepted & !is.na(batch)])
  }
  override <- primary & !is.na(rule)
  product[override] <- rule[override]
  product[primary & is.na(product)] <- "unresolved coded product"
  data.frame(id = link_id(x$gumm85id), batch, product, accepted, excluded)
}

clean_vaccinations <- function(raw, cfg) {
  x <- standard_names(raw, "Vaccination register")
  need(x, c("gumm85id", "vaccine_date", "kaynti_alkoi_pvm", "vaccine_name",
            "laake_kauppanimi", "laakeaine", "rokote_eranro"), "Vaccination register")
  v <- classify_vaccines(x, read_rules(cfg$batches))
  counts <- c(source_rows = nrow(v), excluded_by_batch = sum(v$excluded),
              other_or_unrecognised = sum(!v$accepted & !v$excluded),
              accepted_rows = sum(v$accepted), missing_id = sum(v$accepted & is.na(v$id)))
  use <- v$accepted & !is.na(v$id)
  v <- v[use, , drop = FALSE]
  raw_day <- x$vaccine_date[use]
  v$day <- registry_day(raw_day)
  fallback <- is.na(plain_text(raw_day))
  if (any(fallback)) v$day[fallback] <- registry_day(x$kaynti_alkoi_pvm[use][fallback])
  undated <- is.na(v$day)
  after_end <- rep(FALSE, nrow(v))
  if (!is.null(cfg$dose_end)) after_end <- !undated & v$day > cfg$dose_end
  counts <- c(counts, visit_dates_used = sum(fallback & !undated),
              unresolved_dates = sum(undated), after_endpoint = sum(after_end),
              unresolved_coded_product = sum(v$product == "unresolved coded product"))
  unknown_ids <- unique(v$id[undated])
  v <- v[!undated & !after_end, , drop = FALSE]

  # Use an actual date for dose ordering. Blank batches on different days are distinct.
  v <- dplyr::arrange(v, id, day, batch, product)
  repeated <- !is.na(v$batch) & duplicated(v[c("id", "batch")])
  counts <- c(counts, repeated_known_batch = sum(repeated))
  if (cfg$deduplicate_batches) v <- v[!repeated, , drop = FALSE]
  same_day <- duplicated(v[c("id", "day")])
  v <- v[!same_day, , drop = FALSE]
  counts <- c(counts, same_day_removed = sum(same_day), dated_doses = nrow(v))
  list(doses = v[c("id", "day", "product")], unknown_ids = unknown_ids, audit = counts)
}

dose_summary <- function(doses) {
  by_id <- dplyr::group_by(doses, id)
  dplyr::summarise(by_id,
    n_doses = dplyr::n(),
    dose1 = dplyr::nth(day, 1L), dose2 = dplyr::nth(day, 2L), dose3 = dplyr::nth(day, 3L),
    .groups = "drop"
  )
}
