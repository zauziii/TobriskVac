# Generates artificial inputs matching the four file schemas. No study records are used.
synthetic_inputs <- function(n = 1600L, seed = 872L, incomplete = TRUE) {
  set.seed(seed)
  stopifnot(n >= 400L, n %% 2L == 0L)
  draw <- function(k) sample.int(k, n, replace = TRUE)
  id <- sprintf("S%06d", seq_len(n))
  smoke <- sample(1:4, n, replace = TRUE, prob = c(0.18, 0.1, 0.30, 0.42))
  snus <- sample(1:4, n, replace = TRUE, prob = c(0.06, 0.08, 0.22, 0.64))
  age <- draw(65) + 19L
  wave <- data.frame(
    GUMM85ID = id, consent_reg = as.integer(runif(n) > 0.025), IKA2 = age,
    Sukupuoli = draw(2), educ_years = draw(14) + 6L, maritalstatus = draw(5),
    kieliryhma = draw(4), involvement_attend_j = draw(3), fs_shp_koodi = draw(4),
    smoke_cur_never = smoke, smoke_altprod_snus = snus, smoke_altprod_nic_ecig = draw(4),
    smoke_altprod_non_nic_ecig = draw(4), smoke_altprod_nic_substitute = draw(4),
    rg_N1 = n * 10, rg_stratum1 = draw(4), w_analysis1 = runif(n, 0.4, 2)
  )
  if (incomplete) {
    for (v in grep("^smoke_", names(wave), value = TRUE)) {
      wave[[v]][sample.int(n, round(n * 0.045))] <- NA_integer_
    }
    wave$maritalstatus[c(45, 98)] <- NA_integer_
  }
  first_half <- seq_len(n / 2L)
  a <- wave[first_half, ]
  b <- wave[-first_half, ]
  b$consent_reg <- NULL
  names(b)[match(c("Sukupuoli", "rg_N1", "rg_stratum1", "w_analysis1"), names(b))] <-
    c("sukupuoli", "rg_N_suomi", "rg_stratum_suomi", "w_analysis_suomi")

  got1 <- runif(n) < plogis(1.0 + (age - 50) / 42 - 0.55 * (smoke == 1))
  got2 <- got1 & runif(n) < plogis(0.75 + (age - 50) / 38 - 0.32 * (snus <= 2))
  got3 <- got2 & runif(n) < 0.12
  d1 <- as.Date("2021-01-02") + draw(105)
  d2 <- d1 + 28 + draw(45)
  d3 <- d2 + 120 + draw(30)
  rows <- function(use, day, batch) {
    data.frame(gumm85id = id[use], vaccine_date = format(day[use], "%Y%m%d"),
      kaynti_alkoi_pvm = format(day[use], "%Y-%m-%d"), laakeaine = "J07BX03",
      vaccine_name = "Comirnaty", laake_kauppanimi = "", rokote_eranro = batch)
  }
  v <- rbind(rows(got1, d1, "FAKE-A"), rows(got2, d2, "FAKE-B"), rows(got3, d3, "FAKE-C"))
  v$vaccine_date[1] <- "       ."
  v$rokote_eranro[2] <- NA_character_
  v <- rbind(v, v[3:7, ])
  cases <- data.frame(GUMM85ID = sample(id, floor(n / 2L), replace = TRUE),
                      tilastointipvm = as.Date("2020-07-01") + sample.int(400, floor(n / 2L), TRUE),
                      Mikrobi = "2439-98 Coronavirus")
  list(wave18 = a, wave20 = b, vaccines = v[sample.int(nrow(v)), ],
       infections = rbind(cases, cases[1:3, ]))
}
