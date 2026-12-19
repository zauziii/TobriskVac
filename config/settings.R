# Paths are relative to the project root unless an absolute location is supplied.
settings <- function() {
  list(
    data_dir = Sys.getenv("TOBRISK_DATA", "data"),
    output_dir = Sys.getenv("TOBRISK_OUTPUT", "output"),
    files = c(
      wave18 = "FinSote2018/data_f181.sas7bdat",
      wave20 = "FinSote2020/data_f201.sas7bdat",
      vaccines = "data_f201_vaccination_2022.sas7bdat",
      infections = "TTR/ttr_covid_f201_f191_f181_23_08_2021.xlsx"
    ),
    batches = "config/batches.csv",
    # NULL keeps all dated doses in the extract. Set an inclusive Date for a fixed endpoint.
    dose_end = NULL,
    infection_start = as.Date("2020-02-01"),  # exclusive
    infection_end = as.Date("2021-08-23"),    # inclusive
    covid_code = "2439-98 Coronavirus",        # used when Mikrobi is present
    deduplicate_batches = TRUE,
    # M4-M6 use vaccination-dependent infection windows. See README before enabling.
    exploratory = FALSE,
    age_df = 4L,
    m = 20L,
    maxit = 10L,
    seed = 99L
  )
}
