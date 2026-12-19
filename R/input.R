check_packages <- function(real_data = TRUE, audit_only = FALSE) {
  packages <- c("dplyr", "survey")
  if (real_data) packages <- c(packages, "readxl", "haven")
  if (!audit_only) packages <- c(packages, "mice", "mitools", "ggplot2")
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("Missing R packages: ", paste(missing, collapse = ", "), ". See README.md.")
  }
  if (utils::packageVersion("dplyr") < "1.1.1") stop("Use dplyr 1.1.1 or later.")
  invisible(packages)
}

check_settings <- function(cfg) {
  day <- function(x) inherits(x, "Date") && length(x) == 1L && is.finite(x)
  if (!day(cfg$infection_start) || !day(cfg$infection_end) ||
      cfg$infection_start >= cfg$infection_end) stop("Check the infection dates.")
  if (!is.null(cfg$dose_end) && (!day(cfg$dose_end) || cfg$dose_end <= cfg$infection_start)) {
    stop("dose_end must be NULL or a Date after infection_start.")
  }
  for (v in c("m", "maxit", "age_df", "seed")) {
    x <- cfg[[v]]
    minimum <- if (v %in% c("m", "age_df")) 2L else 1L
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x != floor(x) || x < minimum) {
      stop("Invalid setting: ", v)
    }
  }
  stopifnot(is.logical(cfg$exploratory), length(cfg$exploratory) == 1L,
            !is.na(cfg$exploratory), is.logical(cfg$deduplicate_batches),
            length(cfg$deduplicate_batches) == 1L, !is.na(cfg$deduplicate_batches))
}

standard_names <- function(x, label) {
  names(x) <- tolower(trimws(names(x)))
  if (anyDuplicated(names(x))) stop(label, " has duplicate column names.")
  x
}

need <- function(x, vars, label) {
  absent <- setdiff(vars, names(x))
  if (length(absent)) stop(label, " is missing: ", paste(absent, collapse = ", "))
}

read_inputs <- function(cfg) {
  paths <- setNames(file.path(path.expand(cfg$data_dir), cfg$files), names(cfg$files))
  missing <- names(paths)[!file.exists(paths)]
  if (length(missing)) {
    stop("Missing inputs: ", paste(missing, collapse = ", "),
         ". Check TOBRISK_DATA and config/settings.R, or run with --demo.")
  }
  # Import linkage IDs as text. Native Excel date columns are left to readxl.
  hdr <- names(readxl::read_excel(paths["infections"], n_max = 0))
  types <- ifelse(tolower(trimws(hdr)) == "gumm85id", "text", "guess")
  list(
    wave18 = haven::read_sas(paths["wave18"]),
    wave20 = haven::read_sas(paths["wave20"]),
    vaccines = haven::read_sas(paths["vaccines"]),
    infections = readxl::read_excel(paths["infections"], col_types = types, guess_max = 10000)
  )
}

plain_text <- function(x) {
  if (is.numeric(x)) {
    z <- trimws(format(as.numeric(x), scientific = FALSE, trim = TRUE, digits = 15))
    z[is.na(x)] <- NA_character_
  } else {
    z <- trimws(as.character(x))
  }
  z[z %in% c("", ".", "NA")] <- NA_character_
  z
}

link_id <- function(x) {
  if (is.numeric(x) && any(abs(x) >= 1e15 | x != floor(x), na.rm = TRUE)) {
    stop("Import long or non-integer linkage IDs as text to avoid rounding.")
  }
  plain_text(x)
}

as_number <- function(x, label) {
  if (is.numeric(x)) return(as.numeric(x))
  text <- plain_text(x)
  val <- suppressWarnings(as.numeric(text))
  if (any(!is.na(text) & !is.finite(val))) stop("Non-numeric input in ", label)
  val
}

as_category <- function(x, labels, label) {
  val <- as_number(x, label)
  if (any(!is.na(val) & !val %in% seq_along(labels))) {
    stop("Unexpected code in ", label, ". Review coding and missing-value conventions.")
  }
  factor(val, levels = seq_along(labels), labels = labels)
}

registry_day <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x, tz = "UTC"))
  z <- plain_text(x)
  if (is.numeric(x) && any(!is.na(x) & x > 0 & x < 100000)) {
    stop("Unlabelled numeric dates need an explicit SAS or Excel origin.")
  }
  out <- rep(as.Date(NA), length(z))
  formats <- c("^[0-9]{8}$" = "%Y%m%d",
               "^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$" = "%Y-%m-%d",
               "^[0-9]{4}/[0-9]{1,2}/[0-9]{1,2}$" = "%Y/%m/%d",
               "^[0-9]{1,2}\\.[0-9]{1,2}\\.[0-9]{4}$" = "%d.%m.%Y")
  for (pattern in names(formats)) {
    i <- grepl(pattern, z)
    out[i] <- as.Date(z[i], format = formats[[pattern]])
  }
  out
}
