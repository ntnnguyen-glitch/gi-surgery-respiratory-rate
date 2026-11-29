# Editable tables (flextable, Times New Roman, three-line style).

TFONT <- "Times New Roman"
lab_db_t <- c(mimic = "MIMIC-IV", eicu = "eICU-CRD")
f2 <- function(x, d = 2) formatC(x, format = "f", digits = d)
fp <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))
fci <- function(e, l, h, d = 2) ifelse(is.na(e), "Too few events", sprintf("%s (%s\u2013%s)", f2(e, d), f2(l, d), f2(h, d)))

style_ft <- function(ft, size = 9, widths = NULL) {
  ft <- flextable::font(ft, fontname = TFONT, part = "all")
  ft <- flextable::fontsize(ft, size = size, part = "all")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::border_remove(ft)
  b <- officer::fp_border(color = "black", width = 0.75)
  ft <- flextable::hline_top(ft, border = b, part = "header")
  ft <- flextable::hline_bottom(ft, border = b, part = "header")
  ft <- flextable::hline_bottom(ft, border = b, part = "body")
  ft <- flextable::padding(ft, padding.top = 1, padding.bottom = 1, part = "all")
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  if (!is.null(widths)) ft <- flextable::width(ft, width = widths)
  ft
}

get_row <- function(res, s, an) res$estimates[res$estimates$source == s & res$estimates$analysis == an, ]

table_outcomes <- function(res) {
  rows <- list()
  add <- function(label, fun, indent = TRUE) {
    v <- lapply(c("mimic", "eicu"), fun)
    rows[[length(rows) + 1]] <<- data.frame(Measure = paste0(if (indent) "   " else "", label),
      m_est = v[[1]][1], m_p = v[[1]][2], e_est = v[[2]][1], e_p = v[[2]][2])
  }
  hdr <- function(label) rows[[length(rows) + 1]] <<- data.frame(Measure = label, m_est = "", m_p = "", e_est = "", e_p = "")
  ci_of <- function(an, d = 2) function(s) { r <- get_row(res, s, an); c(fci(r$effect, r$low, r$high, d), fp(r$p)) }
  hdr("In-hospital death (primary outcome)")
  add("Deaths/patients, n (%)", function(s) { b <- res$by[[s]]; c(sprintf("%d/%s (%.1f)", b$events, format(b$n, big.mark = ","), 100 * b$events / b$n), "") })
  add("Adjusted OR per 5 breaths/min", ci_of("primary"))
  add("Adjusted risk ratio per 5 breaths/min", ci_of("risk_ratio"))
  add("Standardized mortality at 15 and 20/min, %", function(s) { r <- res$by[[s]]$risk; c(sprintf("%.1f and %.1f", 100 * r[["r15"]], 100 * r[["r20"]]), "") })
  add("Standardized risk difference, 20 vs 15/min, percentage points", ci_of("risk_difference", 1))
  add("E-value for the risk ratio (CI limit)", function(s) { e <- res$by[[s]]$evalue; c(sprintf("%.2f (%.2f)", e[["point"]], e[["ci"]]), "") })
  grp_n <- function(g) function(s) { x <- res$by[[s]]$groups; x <- x[x$group == g, ]; c(sprintf("%d/%s (%.1f)", x$deaths, format(x$n, big.mark = ",", trim = TRUE), 100 * x$risk), "") }
  add("Respiratory rate <16/min, deaths/patients (%)", grp_n("<16"))
  add("Respiratory rate 16 to <20/min, deaths/patients (%)", grp_n("16-<20"))
  add("Respiratory rate \u226520/min, deaths/patients (%)", grp_n(">=20"))
  add("Respiratory rate 16 to <20 vs <16/min, OR", ci_of("group_16_20"))
  add("Respiratory rate \u226520 vs <16/min, OR", ci_of("group_20plus"))
  add("Change in slope above 20/min, ratio of ORs", ci_of("slope_change"))
  sec <- c(icu = "Death in the index ICU stay", fail72 = "Dead or still in the ICU at 72 h", desat_comp = "Hourly SpO2 <92% or death, ICU hours 6\u201323")
  for (k in names(sec)) {
    hdr(sec[[k]])
    add("Events/patients, n (%)", function(s) { r <- get_row(res, s, k); c(sprintf("%d/%s (%.1f)", r$events, format(r$n, big.mark = ","), 100 * r$events / r$n), "") })
    add("Adjusted OR per 5 breaths/min (Holm P)", function(s) { r <- get_row(res, s, k); c(fci(r$effect, r$low, r$high), fp(r$p_holm)) })
    add("Standardized risk difference, 20 vs 15/min, percentage points", ci_of(paste0(k, "_rd"), 1))
  }
  df <- do.call(rbind, rows)
  ft <- flextable::flextable(df)
  ft <- flextable::set_header_labels(ft, Measure = "Outcome and measure", m_est = "Estimate (95% CI)", m_p = "P",
                                     e_est = "Estimate (95% CI)", e_p = "P")
  ft <- flextable::add_header_row(ft, values = c("", paste0("MIMIC-IV (n = ", format(res$by$mimic$n, big.mark = ","), ")"),
                                                 paste0("eICU-CRD (n = ", format(res$by$eicu$n, big.mark = ","), ")")), colwidths = c(1, 2, 2))
  ft <- flextable::compose(ft, i = which(df$Measure == sec[["desat_comp"]]), j = 1,
                           value = flextable::as_paragraph("Hourly SpO", flextable::as_sub("2"), " <92% or death, ICU hours 6\u201323"))
  ft <- flextable::bold(ft, i = which(df$m_est == "" & df$e_est == ""), j = 1)
  ft <- flextable::align(ft, j = 2:5, align = "center", part = "all")
  style_ft(ft, 9, c(2.75, 1.25, 0.5, 1.25, 0.5))
}

an_labels <- c(primary = "Primary model: age, sex, MAP", crude = "Unadjusted", age_sex = "Age and sex",
  physiology = "Primary + heart rate, SpO2 and ventilator rate charted", oxygen = "Primary + oxygen support (3 levels)",
  chronic = "Primary + COPD, CKD and heart failure", case_mix = "Primary + case mix",
  base_bic_sample = "Primary model, patients with serum bicarbonate", bic_vaso = "Primary + serum bicarbonate and vasopressor infusion",
  all_measured = "Primary + heart rate, SpO2, ventilator rate, chronic conditions and case mix",
  extended = "All of the above + oxygen support, bicarbonate and vasopressor",
  base_lab_sample = "Primary model, patients with all three pre-ICU labs", preicu_labs = "Primary + log2 creatinine, hemoglobin and WBC",
  within_hospital = "Within-hospital conditional logistic model",
  all_six_hours = "All six hours charted for respiratory rate and SpO2", every_hour_sat94 = "Hourly SpO2 \u226594% in every charted hour",
  rr_10_30 = "Mean respiratory rate 10\u201330/min", no_ventilator_rate = "No ventilator rate charted in hours 0\u20135",
  no_invasive_ventilation = "No invasive ventilation in hours 0\u20135 (broad definition)",
  setrr_adjusted = "Primary + charted ventilator rate (value)", sf_sample = "Primary model, patients with FiO2 charted",
  sf_adjusted = "Primary + SpO2/FiO2 ratio", direct_transfer = "Documented direct transfer from PACU or operating room",
  no_preop_icu = "Excluding patients sent to the operating room in hours 0\u20135",
  expanded_cohort = "Expanded surgical definition (adds ICD-10-PCS excision codes)",
  hc3 = "HC3 robust standard errors", map_imputed = "Missing MAP multiply imputed (20 data sets)",
  desat_restricted = "SpO2 <92% in hours 6\u201323, patients in the ICU >24 h (outcome)")

table_models <- function(res) {
  keys <- names(an_labels)
  df <- do.call(rbind, lapply(keys, function(k) {
    v <- lapply(c("mimic", "eicu"), function(s) {
      r <- get_row(res, s, k)
      if (nrow(r) == 0) return(c("n/a", "", ""))
      c(sprintf("%d/%s", r$events, format(r$n, big.mark = ",")), fci(r$effect, r$low, r$high), fp(r$p))
    })
    data.frame(Analysis = an_labels[[k]], m_n = v[[1]][1], m_est = v[[1]][2], m_p = v[[1]][3],
               e_n = v[[2]][1], e_est = v[[2]][2], e_p = v[[2]][3])
  }))
  ft <- flextable::flextable(df)
  ft <- flextable::set_header_labels(ft, Analysis = "Analysis", m_n = "Deaths/N", m_est = "OR (95% CI)", m_p = "P",
                                     e_n = "Deaths/N", e_est = "OR (95% CI)", e_p = "P")
  ft <- flextable::add_header_row(ft, values = c("", "MIMIC-IV", "eICU-CRD"), colwidths = c(1, 3, 3))
  ft <- flextable::align(ft, j = 2:7, align = "center", part = "all")
  style_ft(ft, 7.5, c(2.75, 0.6, 0.98, 0.38, 0.6, 0.98, 0.38))
}

table_baseline <- function(res, s) {
  t <- res$by[[s]]$baseline; n <- attr(t, "n")
  df <- data.frame(Characteristic = t$label, Overall = t$overall, Low = t$low, High = t$high, P = fp(t$p),
                   SMD = ifelse(t$variable == "rr", "", f2(t$smd)), Missing = as.character(t$missing))
  df$P[t$variable == "rr"] <- ""
  ft <- flextable::flextable(df)
  ft <- flextable::set_header_labels(ft, Overall = paste0("Overall (n = ", format(n[["overall"]], big.mark = ","), ")"),
                                     Low = paste0("RR <20/min (n = ", format(n[["low"]], big.mark = ","), ")"),
                                     High = paste0("RR \u226520/min (n = ", format(n[["high"]], big.mark = ","), ")"))
  ft <- flextable::align(ft, j = 2:7, align = "center", part = "all")
  style_ft(ft, 9, c(1.9, 1.25, 1.25, 1.25, 0.5, 0.45, 0.7))
}

table_subgroups <- function(res) {
  sg <- do.call(rbind, lapply(c("mimic", "eicu"), function(s) res$by[[s]]$subgroups))
  df <- data.frame(Database = lab_db_t[sg$source], Stratum = sg$level, Deaths = sprintf("%d/%s", sg$events, format(sg$n, big.mark = ",", trim = TRUE)),
                   OR = fci(sg$effect, sg$low, sg$high), P = fp(sg$p_int))
  ft <- flextable::flextable(df)
  ft <- flextable::set_header_labels(ft, Deaths = "Deaths/N", OR = "OR per 5 breaths/min (95% CI)", P = "P for interaction")
  ft <- flextable::merge_v(ft, j = c("Database", "P"))
  ft <- flextable::align(ft, j = 3:5, align = "center", part = "all")
  style_ft(ft, 9, c(1.0, 2.2, 0.9, 1.7, 0.9))
}

table_components <- function(res) {
  rows <- list()
  for (s in c("mimic", "eicu")) for (g in c("components", "components_low", "components_high")) {
    x <- res$by[[s]][[g]]
    rows[[length(rows) + 1]] <- data.frame(Database = lab_db_t[[s]],
      Group = c(components = "All patients", components_low = "Mean RR <20/min", components_high = "Mean RR \u226520/min")[[g]],
      N = format(x[["n"]], big.mark = ","), Still = sprintf("%d (%.1f)", x[["still_in_icu"]], 100 * x[["still_in_icu"]] / x[["n"]]),
      Died = sprintf("%d (%.1f)", x[["icu_death_by72"]], 100 * x[["icu_death_by72"]] / x[["n"]]),
      Total = sprintf("%d (%.1f)", x[["total"]], 100 * x[["total"]] / x[["n"]]))
  }
  df <- do.call(rbind, rows)
  ft <- flextable::flextable(df)
  ft <- flextable::set_header_labels(ft, Still = "Alive and still in the ICU at 72 h, n (%)", Died = "Died in the ICU by 72 h, n (%)",
                                     Total = "Composite, n (%)")
  ft <- flextable::merge_v(ft, j = "Database")
  ft <- flextable::align(ft, j = 3:6, align = "center", part = "all")
  style_ft(ft, 9, c(1.0, 1.5, 0.6, 1.5, 1.4, 1.1))
}

make_tables <- function(res, file) {
  doc <- officer::read_docx()
  put <- function(doc, title, ft) { doc <- officer::body_add_par(doc, title); flextable::body_add_flextable(doc, ft) }
  doc <- put(doc, "Outcome measures", table_outcomes(res))
  doc <- put(doc, "Confounding and sensitivity models", table_models(res))
  doc <- put(doc, "Baseline, MIMIC-IV", table_baseline(res, "mimic"))
  doc <- put(doc, "Baseline, eICU-CRD", table_baseline(res, "eicu"))
  doc <- put(doc, "Effect modification", table_subgroups(res))
  doc <- put(doc, "72-hour composite", table_components(res))
  print(doc, target = file)
}

table_incremental <- function(res) {
  df <- do.call(rbind, lapply(c("mimic", "eicu"), function(s) {
    x <- res$by[[s]]$incremental
    data.frame(Database = lab_db_t[[s]], N = sprintf("%d/%s", x$events, format(x$n, big.mark = ",", trim = TRUE)),
               A0 = fci(x$auc0, x$auc0_lo, x$auc0_hi, 3), A1 = fci(x$auc1, x$auc1_lo, x$auc1_hi, 3),
               PD = fp(x$p_delong), PL = fp(x$p_lrt), B = sprintf("%.4f vs %.4f", x$brier0, x$brier1))
  }))
  ft <- flextable::flextable(df)
  ft <- flextable::set_header_labels(ft, N = "Deaths/N", A0 = "AUROC without RR (95% CI)", A1 = "AUROC with RR (95% CI)",
                                     PD = "P, DeLong", PL = "P, likelihood ratio", B = "Brier score, without vs with RR")
  ft <- flextable::align(ft, j = 2:7, align = "center", part = "all")
  style_ft(ft, 9, c(0.85, 0.75, 1.15, 1.15, 0.7, 0.8, 1.1))
}

# Baseline characteristics of both databases in one table (main Table 1).
table_baseline_both <- function(res) {
  m <- res$by$mimic$baseline; e <- res$by$eicu$baseline
  nm <- attr(m, "n"); ne <- attr(e, "n")
  lab <- m$label; lab[m$variable == "case_mix"] <- "Elective admission (MIMIC-IV) or cancer operation (eICU-CRD)"
  df <- data.frame(Characteristic = lab, m_low = m$low, m_high = m$high, m_p = ifelse(m$variable == "rr", "", fp(m$p)),
                   e_low = e$low[match(m$variable, e$variable)], e_high = e$high[match(m$variable, e$variable)],
                   e_p = ifelse(m$variable == "rr", "", fp(e$p[match(m$variable, e$variable)])))
  f <- function(x) format(x, big.mark = ",", trim = TRUE)
  ft <- flextable::flextable(df)
  ft <- flextable::set_header_labels(ft, m_low = paste0("RR <20/min (n = ", f(nm[["low"]]), ")"), m_high = paste0("RR \u226520/min (n = ", f(nm[["high"]]), ")"),
                                     m_p = "P", e_low = paste0("RR <20/min (n = ", f(ne[["low"]]), ")"), e_high = paste0("RR \u226520/min (n = ", f(ne[["high"]]), ")"), e_p = "P")
  ft <- flextable::add_header_row(ft, values = c("", "MIMIC-IV", "eICU-CRD"), colwidths = c(1, 3, 3))
  ft <- flextable::align(ft, j = 2:7, align = "center", part = "all")
  style_ft(ft, 8, c(1.75, 0.95, 0.95, 0.42, 0.95, 0.95, 0.42))
}
