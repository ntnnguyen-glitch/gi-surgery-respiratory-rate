# Landmark cohort at ICU hour 6 and derived variables.

read_source <- function(private, source) {
  con <- DBI::dbConnect(duckdb::duckdb(), file.path(private, paste0(source, ".duckdb")), read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  n_index <- DBI::dbGetQuery(con, "select count(*) n from cohort0")$n
  d <- DBI::dbGetQuery(con, "select f.*, coalesce(c.copd, 0) copd, coalesce(c.ckd, 0) ckd, coalesce(c.chf, 0) chf,
                                    l.cr, l.hb, l.wbc, l.bic
                             from features f left join chronic c using (id) left join labs l using (id) order by id")
  stopifnot(!anyDuplicated(d$id))
  list(d = d, n_index = as.numeric(n_index))
}

# definition: "gi" (primary surgical definition) or "gi_ext" (adds ICD-10-PCS excision codes, MIMIC-IV sensitivity analysis)
build_cohort <- function(raw, source, definition = "gi") {
  d <- raw$d[raw$d[[definition]] %in% TRUE, ]
  tf <- function(x) !is.na(x) & x
  flow <- c(index = raw$n_index, gi = nrow(d))
  steps <- list(
    landmark = function(d) tf(d$dur > 360) & !tf(d$earlydeath),
    sex = function(d) d$sex %in% c("F", "M"),
    hours = function(d) tf(d$nr >= 3) & tf(d$ns >= 3),
    sat94 = function(d) tf(d$sat >= 94),
    map = function(d) !is.na(d$map),
    complete = function(d) !is.na(d$death))
  pre <- NULL
  for (k in names(steps)) {
    if (k == "map") pre <- d[!is.na(d$death), ]
    d <- d[steps[[k]](d), ]
    flow[k] <- nrow(d)
  }
  derive <- function(d) {
    d$male <- as.integer(d$sex == "M")
    d$age10 <- d$age / 10
    d$map10 <- d$map / 10
    d$x <- d$rr / 5
    d$high <- as.integer(d$rr >= 20)
    d$rr_group <- cut(d$rr, c(-Inf, 16, 20, Inf), right = FALSE, labels = c("<16", "16-<20", ">=20"))
    d$set_doc <- as.integer(!is.na(d$setrr))
    d$setrr0 <- ifelse(is.na(d$setrr), 0, d$setrr)
    d$death <- as.integer(d$death)
    icu <- as.numeric(d$died_icu)
    icu[is.na(icu) & d$death == 0] <- 0
    d$icu <- icu
    d$fail72 <- ifelse(d$dur <= 4320, d$icu, 1)
    # Restricted desaturation outcome (patients still in the ICU after 24 h with >= 3 hourly values in hours 6-23).
    d$desat <- ifelse(tf(d$dur > 1440) & tf(d$late_hours >= 3), as.numeric(d$late_min < 92), NA)
    # Composite: any hourly median SpO2 < 92% in ICU hours 6-23, or in-hospital death by hour 24.
    d$desat_comp <- as.numeric(tf(d$late_min < 92) | (d$death == 1 & tf(d$death_min <= 1440)))
    d$o2lvl <- factor(ifelse(is.na(d$o2lvl), 0, d$o2lvl), levels = 0:2, labels = c("low", "mid", "invasive"))
    d$o2_mid <- as.integer(d$o2lvl == "mid"); d$o2_inv <- as.integer(d$o2lvl == "invasive")
    d$sf <- ifelse(is.na(d$fio2), NA, d$sat / (d$fio2 / 100))
    d$sf100 <- d$sf / 100
    d$vaso <- as.integer(d$vaso %in% TRUE)
    d$orsent <- as.integer(d$orsent %in% TRUE)
    d$older <- as.integer(d$age >= 65)
    d$log2cr <- log2(d$cr)
    d$hr_missing <- as.integer(is.na(d$hr))
    d
  }
  sites <- length(unique(d$site))
  list(data = derive(d), pre = derive(pre), flow = as.list(c(flow, sites = sites)))
}
