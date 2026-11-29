# All analyses for one database. Called once per database; databases are never pooled.

holm <- function(p) stats::p.adjust(p, method = "holm")

conditional_within_hospital <- function(d) {
  z <- d[stats::complete.cases(d[, c("death", "x", BASE, "site")]), ]
  informative <- stats::ave(z$death, z$site, FUN = function(y) length(unique(y)) == 2)
  z <- z[informative == 1, ]
  out <- data.frame(source = "eicu", section = "Confounding", analysis = "within_hospital", endpoint = "death",
                    measure = "OR", n = nrow(z), events = sum(z$death), sites = length(unique(z$site)),
                    effect = NA_real_, low = NA_real_, high = NA_real_, p = NA_real_, status = "not estimable")
  if (out$sites < 10 || min(out$events, out$n - out$events) < MIN_EVENTS) return(out)
  m <- survival::clogit(death ~ x + age10 + male + map10 + survival::strata(site), data = z, method = "exact")
  b <- stats::coef(m)[["x"]]; se <- sqrt(stats::vcov(m)["x", "x"]); q <- stats::qnorm(0.975)
  out[c("effect", "low", "high", "p")] <- c(exp(b), exp(b - q * se), exp(b + q * se), 2 * stats::pnorm(-abs(b / se)))
  out$status <- "estimated"
  out
}

impute_map <- function(pre, source, m = 20) {
  vars <- c("death", "x", "age10", "male", "map10", "hr", "sat", "set_doc")
  dat <- pre[, c(vars, "site")]
  pm <- mice::make.predictorMatrix(dat); pm[, "site"] <- 0
  meth <- mice::make.method(dat); meth[c("map10", "hr")] <- ifelse(colSums(is.na(dat[, c("map10", "hr")])) > 0, "pmm", "")
  imp <- mice::mice(dat, m = m, method = meth, predictorMatrix = pm, seed = 20261129, printFlag = FALSE)
  fits <- lapply(seq_len(m), function(i) fit_one(mice::complete(imp, i), source))
  b <- vapply(fits, function(f) f$b[["x"]], 0); u <- vapply(fits, function(f) f$V["x", "x"], 0)
  qbar <- mean(b); B <- stats::var(b); tv <- mean(u) + (1 + 1 / m) * B; se <- sqrt(tv)
  # Barnard-Rubin degrees of freedom; complete-data df = n - parameters (MIMIC-IV) or G - 1 (eICU-CRD).
  fm <- fits[[1]]
  dfcom <- if (source == "eicu") fm$G - 1 else nrow(dat) - length(fm$b)
  lambda <- (1 + 1 / m) * B / tv
  df_old <- (m - 1) / lambda^2; df_obs <- (dfcom + 1) / (dfcom + 3) * dfcom * (1 - lambda)
  df_br <- 1 / (1 / df_old + 1 / df_obs)
  q <- stats::qt(0.975, df_br)
  data.frame(source = source, section = "Sensitivity", analysis = "map_imputed", endpoint = "death", measure = "OR",
             n = nrow(dat), events = sum(dat$death), sites = length(unique(dat$site)),
             effect = exp(qbar), low = exp(qbar - q * se), high = exp(qbar + q * se), p = 2 * stats::pt(-abs(qbar / se), df_br),
             status = "estimated", n_missing_map = sum(is.na(dat$map10)))
}

effect_modification <- function(d, source) {
  mods <- list(set_doc = c("No ventilator rate charted", "Ventilator rate charted"),
               older = c("Age <65 years", "Age \u226565 years"),
               male = c("Female", "Male"),
               case_mix = if (source == "mimic") c("Nonelective admission", "Elective admission")
                          else c("Noncancer operation", "Cancer operation"))
  do.call(rbind, lapply(names(mods), function(k) {
    d$xm <- d$x * d[[k]]
    ev <- tapply(d$death, d[[k]], sum); nn <- table(d[[k]])
    if (min(ev) < 10) return(data.frame(source = source, modifier = k, level = mods[[k]], n = as.integer(nn),
      events = as.integer(ev), effect = NA_real_, low = NA_real_, high = NA_real_, p_int = NA_real_))
    fm <- fit_one(d, source, cov = unique(c("xm", k, BASE)))
    a <- lincom(fm, list(x = 1)); b <- lincom(fm, list(x = 1, xm = 1))
    data.frame(source = source, modifier = k, level = mods[[k]], n = as.integer(nn), events = as.integer(ev),
               effect = c(a[["effect"]], b[["effect"]]), low = c(a[["low"]], b[["low"]]),
               high = c(a[["high"]], b[["high"]]), p_int = lincom(fm, list(xm = 1))[["p"]])
  }))
}

describe_baseline <- function(d, source) {
  g <- factor(ifelse(d$high == 1, ">=20", "<20"), levels = c("<20", ">=20"))
  cont <- c(age = "Age, years", rr = "Respiratory rate, breaths/min", sat = "SpO2, %", minsat = "Lowest hourly SpO2, %",
            map = "Mean arterial pressure, mm Hg", hr = "Heart rate, beats/min", nr = "Hours with respiratory rate",
            ns = "Hours with SpO2", bic = "Serum bicarbonate, mmol/L")
  bin <- c(male = "Male sex", set_doc = "Ventilator rate charted", o2_mid = "Mask, high-flow or noninvasive ventilation", o2_inv = "Invasive ventilation", vaso = "Vasopressor infusion", copd = "COPD", ckd = "Chronic kidney disease",
           chf = "Heart failure", case_mix = if (source == "mimic") "Elective admission" else "Cancer operation",
           death = "In-hospital death", icu = "Death in the index ICU stay", fail72 = "Dead or still in ICU at 72 h", desat_comp = "SpO2 <92% or death, hours 6-23")
  mq <- function(x) sprintf("%.1f (%.1f\u2013%.1f)", stats::median(x, na.rm = TRUE), stats::quantile(x, 0.25, na.rm = TRUE), stats::quantile(x, 0.75, na.rm = TRUE))
  smd_c <- function(x) { a <- x[g == "<20"]; b <- x[g == ">=20"]; (mean(b, na.rm = TRUE) - mean(a, na.rm = TRUE)) / sqrt((stats::var(a, na.rm = TRUE) + stats::var(b, na.rm = TRUE)) / 2) }
  rows <- list()
  for (k in names(cont)) {
    x <- as.numeric(d[[k]])
    p <- if (k == "rr") NA else stats::wilcox.test(x ~ g)$p.value
    rows[[k]] <- data.frame(variable = k, label = cont[[k]], overall = mq(x), low = mq(x[g == "<20"]), high = mq(x[g == ">=20"]),
                            p = p, smd = smd_c(x), missing = sum(is.na(x)), type = "continuous")
  }
  for (k in names(bin)) {
    x <- as.numeric(d[[k]]); ok <- !is.na(x)
    np <- function(v) sprintf("%d (%.1f)", sum(v, na.rm = TRUE), 100 * mean(v, na.rm = TRUE))
    tb <- table(g[ok], x[ok])
    p <- if (ncol(tb) < 2) NA else if (any(suppressWarnings(stats::chisq.test(tb)$expected) < 5)) stats::fisher.test(tb)$p.value else stats::chisq.test(tb, correct = FALSE)$p.value
    rows[[k]] <- data.frame(variable = k, label = bin[[k]], overall = np(x), low = np(x[g == "<20"]), high = np(x[g == ">=20"]),
                            p = p, smd = smd_c(x), missing = sum(!ok), type = "binary")
  }
  tab <- do.call(rbind, rows)
  attr(tab, "n") <- c(overall = nrow(d), low = sum(g == "<20"), high = sum(g == ">=20"))
  tab
}

icu72_components <- function(d) {
  e <- d[!is.na(d$fail72), ]
  death_first <- e$icu == 1 & pmin(e$dur, ifelse(is.na(e$death_min), Inf, e$death_min)) <= 4320
  death_first[is.na(death_first)] <- FALSE
  still <- sum(e$dur > 4320 & !death_first); died <- sum(death_first)
  stopifnot(still + died == sum(e$fail72))
  c(n = nrow(e), still_in_icu = still, icu_death_by72 = died, total = still + died)
}

# Effect modification by oxygen support (3 levels when each level has >= 10 deaths, otherwise invasive vs other).
em_oxygen <- function(d, source) {
  ev <- tapply(d$death, d$o2lvl, sum); nn <- table(d$o2lvl)
  if (min(ev) >= 10) {
    d$xm1 <- d$x * d$o2_mid; d$xm2 <- d$x * d$o2_inv
    fm <- fit_one(d, source, cov = c("xm1", "xm2", "o2_mid", "o2_inv", BASE))
    est <- list(lincom(fm, list(x = 1)), lincom(fm, list(x = 1, xm1 = 1)), lincom(fm, list(x = 1, xm2 = 1)))
    g <- c("xm1", "xm2"); W <- as.numeric(t(fm$b[g]) %*% solve(fm$V[g, g]) %*% fm$b[g])
    p_int <- if (source == "eicu") stats::pf(W / 2, 2, fm$G - 1, lower.tail = FALSE) else stats::pchisq(W, 2, lower.tail = FALSE)
    lv <- c("No or low-flow oxygen", "Mask, high-flow or noninvasive ventilation", "Invasive ventilation")
    return(data.frame(source = source, modifier = "o2lvl", level = lv, n = as.integer(nn), events = as.integer(ev),
                      effect = vapply(est, `[[`, 0, "effect"), low = vapply(est, `[[`, 0, "low"),
                      high = vapply(est, `[[`, 0, "high"), p_int = p_int))
  }
  d$inv <- d$o2_inv; d$xm <- d$x * d$inv
  ev <- tapply(d$death, d$inv, sum); nn <- table(d$inv)
  fm <- fit_one(d, source, cov = c("xm", "inv", BASE))
  a <- lincom(fm, list(x = 1)); b <- lincom(fm, list(x = 1, xm = 1))
  data.frame(source = source, modifier = "o2lvl", level = c("No invasive ventilation", "Invasive ventilation"),
             n = as.integer(nn), events = as.integer(ev), effect = c(a[["effect"]], b[["effect"]]),
             low = c(a[["low"]], b[["low"]]), high = c(a[["high"]], b[["high"]]), p_int = lincom(fm, list(xm = 1))[["p"]])
}

# Incremental prognostic value of respiratory rate over the other vital signs and oxygen support (apparent performance).
incremental <- function(d, source) {
  cov0 <- c("age10", "male", "map10", "hr", "sat", "o2_mid", "o2_inv")
  s <- d[stats::complete.cases(d[, c("death", "x", cov0)]), ]
  cov0 <- cov0[vapply(cov0, function(k) length(unique(s[[k]])) > 1, logical(1))]
  m0 <- stats::glm(stats::reformulate(cov0, "death"), data = s, family = stats::binomial())
  m1 <- stats::glm(stats::reformulate(c(cov0, "x"), "death"), data = s, family = stats::binomial())
  r0 <- pROC::roc(s$death, stats::fitted(m0), quiet = TRUE, direction = "<", levels = c(0, 1))
  r1 <- pROC::roc(s$death, stats::fitted(m1), quiet = TRUE, direction = "<", levels = c(0, 1))
  ci0 <- as.numeric(pROC::ci.auc(r0)); ci1 <- as.numeric(pROC::ci.auc(r1))
  data.frame(source = source, n = nrow(s), events = sum(s$death),
             auc0 = ci0[2], auc0_lo = ci0[1], auc0_hi = ci0[3], auc1 = ci1[2], auc1_lo = ci1[1], auc1_hi = ci1[3],
             p_delong = pROC::roc.test(r0, r1, method = "delong", paired = TRUE)$p.value,
             p_lrt = stats::anova(m0, m1, test = "Chisq")[2, "Pr(>Chi)"],
             brier0 = mean((stats::fitted(m0) - s$death)^2), brier1 = mean((stats::fitted(m1) - s$death)^2))
}

hc3_row <- function(d, source) {
  fm <- fit_one(d, source)
  fm$V <- sandwich::vcovHC(fm$m, type = "HC3")
  r <- row_of(fm, "Sensitivity", "hc3", "OR", lincom(fm, list(x = 1)))
  r
}

analyse_source <- function(d, pre, source, ext = NULL) {
  out <- list(); add <- function(r) out[[length(out) + 1]] <<- r[, c("source", "section", "analysis", "endpoint", "measure", "n", "events", "sites", "effect", "low", "high", "p", "status")]
  E <- function(...) add(estimate(d, source, ...))
  # 1. Primary outcome and measures
  fm <- fit_one(d, source)
  add(row_of(fm, "Primary", "primary", "OR", lincom(fm, list(x = 1))))
  E("Primary", "risk_ratio", measure = "RR")
  rd <- std_diff(fm, "x", 4, 3)
  add(row_of(fm, "Primary", "risk_difference", "RD", rd))
  rng <- stats::quantile(d$rr, c(0.01, 0.99))
  curve <- std_curve(fm, "x", seq(floor(rng[[1]]), ceiling(rng[[2]]), by = 0.5) / 5)
  d$g16 <- as.integer(d$rr_group == "16-<20"); d$g20 <- as.integer(d$rr_group == ">=20")
  fg <- fit_one(d, source, cov = c("g20", BASE), term = "g16")
  add(row_of(fg, "Primary", "group_16_20", "OR", lincom(fg, list(g16 = 1))))
  add(row_of(fg, "Primary", "group_20plus", "OR", lincom(fg, list(g20 = 1))))
  E("Primary", "binary20", term = "high")
  d$hinge <- pmax(d$x - 4, 0)
  fh <- fit_one(d, source, cov = c("x", BASE), term = "hinge")
  add(row_of(fh, "Primary", "slope_change", "OR", lincom(fh, list(hinge = 1))))
  groups <- do.call(rbind, lapply(levels(d$rr_group), function(l) {
    s <- d[d$rr_group == l, ]; ci <- stats::binom.test(sum(s$death), nrow(s))$conf.int
    data.frame(group = l, n = nrow(s), deaths = sum(s$death), risk = mean(s$death), lo = ci[1], hi = ci[2]) }))
  # 2. Secondary outcomes
  for (ep in c("icu", "fail72", "desat_comp")) {
    f2 <- fit_one(d, source, endpoint = ep)
    add(row_of(f2, "Secondary", ep, "OR", lincom(f2, list(x = 1))))
    add(row_of(f2, "Secondary", paste0(ep, "_rd"), "RD", std_diff(f2, "x", 4, 3)))
  }
  # 3. Confounding control
  E("Confounding", "crude", cov = character(0))
  E("Confounding", "age_sex", cov = c("age10", "male"))
  E("Confounding", "physiology", cov = c(BASE, "hr", "sat", "set_doc"))
  E("Confounding", "oxygen", cov = c(BASE, "o2_mid", "o2_inv"))
  E("Confounding", "chronic", cov = c(BASE, "copd", "ckd", "chf"))
  E("Confounding", "case_mix", cov = c(BASE, "case_mix"))
  bs <- d[!is.na(d$bic), ]
  add(estimate(bs, source, "Confounding", "base_bic_sample"))
  add(estimate(bs, source, "Confounding", "bic_vaso", cov = c(BASE, "bic", "vaso")))
  E("Confounding", "all_measured", cov = c(BASE, "hr", "sat", "set_doc", "copd", "ckd", "chf", "case_mix"))
  add(estimate(bs, source, "Confounding", "extended", cov = c(BASE, "hr", "sat", "o2_mid", "o2_inv", "copd", "ckd", "chf", "case_mix", "bic", "vaso")))
  lab <- d[stats::complete.cases(d[, c("cr", "hb", "wbc")]), ]
  add(estimate(lab, source, "Confounding", "base_lab_sample"))
  lab_cov <- c(BASE, "log2cr", "hb", "wbc"); ev <- sum(lab$death)
  if (min(ev, nrow(lab) - ev) >= 10 * (length(lab_cov) + 1)) {
    add(estimate(lab, source, "Confounding", "preicu_labs", cov = lab_cov))
  } else {
    add(data.frame(source = source, section = "Confounding", analysis = "preicu_labs", endpoint = "death", measure = "OR",
                   n = nrow(lab), events = ev, sites = length(unique(lab$site)), effect = NA, low = NA, high = NA, p = NA,
                   status = "not estimable"))
  }
  if (source == "eicu") add(conditional_within_hospital(d))
  # 4. Sensitivity analyses
  E2 <- function(sub, an, cov = BASE) add(estimate(sub, source, "Sensitivity", an, cov = cov))
  E2(d[d$nr == 6 & d$ns == 6, ], "all_six_hours")
  E2(d[d$minsat >= 94, ], "every_hour_sat94")
  E2(d[d$rr >= 10 & d$rr <= 30, ], "rr_10_30")
  E2(d[d$set_doc == 0, ], "no_ventilator_rate")
  E2(d[d$o2lvl != "invasive", ], "no_invasive_ventilation")
  E2(d, "setrr_adjusted", cov = c(BASE, "set_doc", "setrr0"))
  sfs <- d[!is.na(d$sf100), ]
  E2(sfs, "sf_sample")
  E2(sfs, "sf_adjusted", cov = c(BASE, "sf100"))
  if (source == "mimic") {
    E2(d[d$direct, ], "direct_transfer")
    E2(d[d$orsent == 0, ], "no_preop_icu")
    if (!is.null(ext)) add(estimate(ext, source, "Sensitivity", "expanded_cohort"))
    add(hc3_row(d, source))
  }
  if (any(is.na(pre$map10))) add(impute_map(pre, source))
  f3 <- fit_one(d, source, endpoint = "desat")
  add(row_of(f3, "Sensitivity", "desat_restricted", "OR", lincom(f3, list(x = 1))))
  loo <- NULL
  if (source == "eicu") {
    loo <- do.call(rbind, lapply(sort(unique(d$site)), function(h) estimate(d[d$site != h, ], source, "Sensitivity", "loo")))
  }
  est <- do.call(rbind, out)
  sec <- est$section == "Secondary" & est$measure == "OR" & est$status == "estimated"
  est$p_holm <- NA_real_; est$p_holm[sec] <- holm(est$p[sec])
  rr <- est[est$analysis == "risk_ratio", ]
  sg <- rbind(effect_modification(d, source), em_oxygen(d, source))
  list(estimates = est, curve = curve, groups = groups, n = nrow(d), events = sum(d$death),
       evalue = c(point = e_value(rr$effect), ci = e_value(rr$low)),
       subgroups = sg, baseline = describe_baseline(d, source), incremental = incremental(d, source),
       components = icu72_components(d), components_high = icu72_components(d[d$high == 1, ]),
       components_low = icu72_components(d[d$high == 0, ]),
       lab_coverage = c(n = nrow(d), cr = sum(!is.na(d$cr)), hb = sum(!is.na(d$hb)), wbc = sum(!is.na(d$wbc)),
                        complete = nrow(lab), events = ev, bic = nrow(bs), bic_events = sum(bs$death),
                        fio2 = nrow(sfs), fio2_events = sum(sfs$death)),
       o2 = table(d$o2lvl), o2_deaths = tapply(d$death, d$o2lvl, sum),
       ext = if (is.null(ext)) NULL else c(n = nrow(ext), events = sum(ext$death)),
       loo = if (is.null(loo)) NULL else c(hospitals = nrow(loo), min = min(loo$effect), max = max(loo$effect),
                                            min_low = min(loo$low), max_p = max(loo$p)),
       risk = c(r15 = rd[["risk_lo"]], r20 = rd[["risk_hi"]]),
       desc = list(rr_median = stats::quantile(d$rr, c(0.25, 0.5, 0.75)), sat_median = stats::quantile(d$sat, c(0.25, 0.5, 0.75)),
                   set_doc = sum(d$set_doc), high = sum(d$high), elective = sum(d$case_mix),
                   map_missing = sum(is.na(pre$map10)), map_missing_deaths = sum(pre$death[is.na(pre$map10)]),
                   desat_n = sum(!is.na(d$desat)), desat_events = sum(d$desat, na.rm = TRUE),
                   comp_events = sum(d$desat_comp), comp_deaths24 = sum(d$death == 1 & !is.na(d$death_min) & d$death_min <= 1440),
                   vaso = sum(d$vaso), orsent = sum(d$orsent),
                   pacu = if (source == "mimic") sum(d$pacu) else NA,
                   split_n = c(low = sum(d$high == 0), high = sum(d$high == 1)),
                   split_d = c(low = sum(d$death[d$high == 0]), high = sum(d$death[d$high == 1])),
                   direct = if (source == "mimic") sum(d$direct) else NA))
}

run_analysis <- function(built) {
  prim <- lapply(names(built), function(s) estimate(built[[s]]$data, s, "Primary", "primary"))
  gate <- all(vapply(prim, function(r) r$status == "estimated" && r$low > 1 && r$p < 0.05, logical(1)))
  res <- list(gate = gate, flows = lapply(built, `[[`, "flow"))
  if (!gate) { res$estimates <- do.call(rbind, prim); return(res) }
  res$by <- lapply(stats::setNames(names(built), names(built)), function(s)
    analyse_source(built[[s]]$data, built[[s]]$pre, s, built[[s]]$ext))
  res$ext_flow <- lapply(built, function(b) b$ext_flow)
  res$estimates <- do.call(rbind, lapply(res$by, `[[`, "estimates"))
  res
}
