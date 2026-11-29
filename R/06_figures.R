# Figure 1 cohort flow (line art, 1000 dpi), Figure 2 standardized mortality across respiratory rate,
# Figure 3 odds ratios across analyses, Supplementary Figure S1 effect modification.
# LZW TIFF for submission and PNG previews; Arial, white background, Okabe-Ito colours.

fig_font <- "Arial"
col_db <- c("MIMIC-IV" = "#0072B2", "eICU-CRD" = "#D55E00")
shape_db <- c("MIMIC-IV" = 16, "eICU-CRD" = 17)
lab_db <- c(mimic = "MIMIC-IV", eicu = "eICU-CRD")

theme_paper <- function(base = 8) {
  ggplot2::theme_classic(base_size = base, base_family = fig_font) +
    ggplot2::theme(axis.text = ggplot2::element_text(colour = "black"),
                   axis.line = ggplot2::element_line(linewidth = 0.35),
                   axis.ticks = ggplot2::element_line(linewidth = 0.35),
                   legend.title = ggplot2::element_blank(), legend.background = ggplot2::element_blank(),
                   legend.key.height = grid::unit(3, "mm"))
}

save_fig <- function(stem, width_mm, height_mm, draw, res = 600) {
  ragg::agg_tiff(paste0(stem, ".tif"), width = width_mm, height = height_mm, units = "mm", res = res,
                 compression = "lzw", background = "white")
  draw(); grDevices::dev.off()
  ragg::agg_png(paste0(stem, ".png"), width = width_mm, height = height_mm, units = "mm", res = 300, background = "white")
  draw(); grDevices::dev.off()
  invisible(stem)
}

nfmt <- function(x) format(x, big.mark = ",", trim = TRUE)

# Arrow heads stop 1.2 mm before the box they point to.
flow_column <- function(f, b, title, entry) {
  gp_txt <- grid::gpar(fontfamily = fig_font, fontsize = 7, lineheight = 1.15)
  gp_box <- grid::gpar(col = "black", fill = "white", lwd = 0.8)
  gap <- grid::unit(1.2, "mm")
  arr <- grid::arrow(length = grid::unit(1.6, "mm"), type = "closed", angle = 22)
  gp_arr <- grid::gpar(col = "black", fill = "black", lwd = 0.8)
  box <- function(x, y, w, h, label, left = FALSE) {
    grid::grid.rect(x, y, w, h, default.units = "npc", gp = gp_box)
    if (left) grid::grid.text(label, x - w / 2 + 0.025, y, just = c("left", "centre"), default.units = "npc", gp = gp_txt)
    else grid::grid.text(label, x, y, default.units = "npc", gp = gp_txt)
  }
  down <- function(x, y_from, y_to) grid::grid.segments(grid::unit(x, "npc"), grid::unit(y_from, "npc"),
    grid::unit(x, "npc"), grid::unit(y_to, "npc") + gap, arrow = arr, gp = gp_arr)
  right <- function(x_from, x_to, y) grid::grid.segments(grid::unit(x_from, "npc"), grid::unit(y, "npc"),
    grid::unit(x_to, "npc") - gap, grid::unit(y, "npc"), arrow = arr, gp = gp_arr)
  xm <- 0.27; w <- 0.50; xe <- 0.775; we <- 0.43
  grid::grid.text(title, 0.5, 0.975, default.units = "npc", gp = grid::gpar(fontfamily = fig_font, fontsize = 8.5, fontface = "bold"))
  y0 <- 0.89; h0 <- 0.075
  box(xm, y0, w, h0, paste0("Adults, first ICU stay per patient\nn = ", nfmt(f$index)))
  y1 <- 0.74; h1 <- 0.13
  box(xm, y1, w, h1, paste0(entry, "\nn = ", nfmt(f$gi)))
  down(xm, y0 - h0 / 2, y1 + h1 / 2)
  y_ex <- 0.555; h_ex <- 0.235
  box(xe, y_ex, we, h_ex, left = TRUE, paste0(
    "Excluded, n = ", nfmt(f$gi - f$complete), "\n",
    "\u2022 Died or left ICU by hour 6: ", nfmt(f$gi - f$landmark), "\n",
    "\u2022 Sex not recorded: ", nfmt(f$landmark - f$sex), "\n",
    "\u2022 <3 hourly values of RR\n   or SpO\u2082: ", nfmt(f$sex - f$hours), "\n",
    "\u2022 Mean SpO\u2082 <94%: ", nfmt(f$hours - f$sat94), "\n",
    "\u2022 MAP missing: ", nfmt(f$sat94 - f$map), "\n",
    "\u2022 Discharge status missing: ", nfmt(f$map - f$complete)))
  y2 <- 0.355; h2 <- 0.10
  box(xm, y2, w, h2, paste0("Analyzed at the 6-hour landmark\nn = ", nfmt(f$complete),
                            if (f$sites > 1) paste0(" (", f$sites, " hospitals)") else "",
                            "\nIn-hospital deaths: ", nfmt(sum(b$desc$split_d))))
  down(xm, y1 - h1 / 2, y2 + h2 / 2)
  right(xm, xe - we / 2, y_ex)
  y4 <- 0.10; h4 <- 0.115; wb <- 0.42; xs <- c(0.25, 0.75)
  ymid <- (y2 - h2 / 2 + y4 + h4 / 2) / 2
  grid::grid.segments(grid::unit(xm, "npc"), grid::unit(y2 - h2 / 2, "npc"), grid::unit(xm, "npc"), grid::unit(ymid, "npc"), gp = gp_arr)
  grid::grid.segments(grid::unit(xs[1], "npc"), grid::unit(ymid, "npc"), grid::unit(xs[2], "npc"), grid::unit(ymid, "npc"), gp = gp_arr)
  labs <- c("Mean RR <20/min", "Mean RR \u226520/min")
  for (k in 1:2) {
    down(xs[k], ymid, y4 + h4 / 2)
    box(xs[k], y4, wb, h4, paste0(labs[k], "\nn = ", nfmt(b$desc$split_n[[k]]), "\nDeaths: ", nfmt(b$desc$split_d[[k]])))
  }
}

draw_flow <- function(res) {
  entries <- c(mimic = "Coded gastrointestinal resection\nor repair on the ICU admission date",
               eicu = "Operative gastrointestinal admission\ndiagnosis, admitted from the\noperating or recovery room")
  grid::grid.newpage(); grid::grid.rect(gp = grid::gpar(col = NA, fill = "white"))
  for (k in 1:2) {
    s <- c("mimic", "eicu")[k]
    grid::pushViewport(grid::viewport(x = (k - 0.5) / 2, width = 0.485, height = 0.98))
    flow_column(res$flows[[s]], res$by[[s]], c("MIMIC-IV v3.1 (one center)", "eICU-CRD v2.0 (multicenter)")[k], entries[[s]])
    grid::popViewport()
  }
}

fig_curve <- function(res) {
  cur <- do.call(rbind, lapply(names(lab_db), function(s) { x <- res$by[[s]]$curve; x$cohort <- lab_db[[s]]; x }))
  cur$cohort <- factor(cur$cohort, levels = lab_db)
  top <- ceiling(max(100 * cur$hi) / 5) * 5
  ggplot2::ggplot(cur, ggplot2::aes(5 * x, 100 * risk, colour = cohort, fill = cohort)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = 100 * lo, ymax = 100 * hi), alpha = 0.15, colour = NA) +
    ggplot2::geom_line(ggplot2::aes(linetype = cohort), linewidth = 0.6) +
    ggplot2::scale_colour_manual(values = col_db) + ggplot2::scale_fill_manual(values = col_db) +
    ggplot2::scale_linetype_manual(values = c("solid", "22")) +
    ggplot2::scale_x_continuous(breaks = seq(6, 40, 2), expand = c(0.01, 0)) +
    ggplot2::scale_y_continuous(breaks = seq(0, top, 5), expand = c(0, 0)) +
    ggplot2::coord_cartesian(ylim = c(0, top)) +
    ggplot2::labs(x = "Mean respiratory rate, ICU hours 0\u20135 (breaths/min)", y = "Standardized in-hospital mortality, %") +
    theme_paper() + ggplot2::theme(legend.position = "inside", legend.position.inside = c(0.2, 0.88))
}

forest_spec <- list(
  list("Primary analysis", list(c("primary", "In-hospital death (age, sex, MAP)"))),
  list("Secondary outcomes", list(c("icu", "Death in the index ICU stay"), c("fail72", "Dead or still in the ICU at 72 h"),
                                  c("desat_comp", "SpO\u2082 <92% or death, ICU hours 6\u201323"))),
  list("Confounding control", list(c("crude", "Unadjusted"), c("age_sex", "Age and sex"),
                                   c("physiology", "+ heart rate, SpO\u2082, ventilator rate charted"),
                                   c("oxygen", "+ oxygen support (3 levels)"), c("chronic", "+ COPD, CKD, heart failure"),
                                   c("case_mix", "+ case mix"), c("bic_vaso", "+ bicarbonate, vasopressor"),
                                   c("all_measured", "+ physiology, chronic conditions, case mix"),
                                   c("extended", "Above + oxygen, bicarbonate, vasopressor"),
                                   c("preicu_labs", "+ creatinine, hemoglobin, WBC"),
                                   c("within_hospital", "Within-hospital (conditional) model"))),
  list("Sensitivity analyses", list(c("all_six_hours", "All six hours charted"), c("every_hour_sat94", "SpO\u2082 \u226594% in every hour"),
                                    c("rr_10_30", "Mean RR 10\u201330/min"), c("no_ventilator_rate", "No ventilator rate charted"),
                                    c("no_invasive_ventilation", "No invasive ventilation"),
                                    c("setrr_adjusted", "+ charted ventilator rate value"),
                                    c("sf_adjusted", "+ SpO\u2082/FiO\u2082 (FiO\u2082 charted)"),
                                    c("direct_transfer", "Documented direct perioperative transfer"),
                                    c("no_preop_icu", "No operating room transfer, hours 0\u20135"),
                                    c("expanded_cohort", "Expanded surgical code definition"),
                                    c("map_imputed", "MAP multiply imputed"))))

fmt_ci <- function(e, l, h) sprintf("%.2f (%.2f\u2013%.2f)", e, l, h)

forest_panels <- function(rows, heads, d, xlab, ylim_pad = 0.6, hdr_y = NULL, extra = NULL) {
  ylim <- c(0.4, max(heads$y) + ylim_pad)
  labs_df <- rbind(data.frame(y = rows$y, label = rows$label, face = "plain", x = 0.04),
                   data.frame(y = heads$y, label = heads$label, face = "bold", x = 0))
  pl <- ggplot2::ggplot(labs_df, ggplot2::aes(x, y, label = label, fontface = face)) +
    ggplot2::geom_text(hjust = 0, size = 2.45, family = fig_font) +
    ggplot2::scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0)) + ggplot2::theme_void()
  dm <- d[!is.na(d$est), ]
  lo <- min(dm$lo); hi <- max(dm$hi)
  br <- c(0.25, 0.5, 0.75, 1, 1.5, 2, 3, 4, 6, 8)
  pm <- ggplot2::ggplot(dm, ggplot2::aes(est, yy, colour = cohort, shape = cohort)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed", colour = "grey55", linewidth = 0.35) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi), width = 0, linewidth = 0.45, orientation = "y") +
    ggplot2::geom_point(size = 1.5) +
    ggplot2::scale_colour_manual(values = col_db) + ggplot2::scale_shape_manual(values = shape_db) +
    ggplot2::scale_x_log10(breaks = br[br >= lo * 0.8 & br <= hi * 1.25], limits = c(lo * 0.92, hi * 1.08)) +
    ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0)) +
    ggplot2::labs(x = xlab, y = NULL) +
    theme_paper() + ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank(),
                                   axis.line.y = ggplot2::element_blank(), legend.position = "top",
                                   legend.margin = ggplot2::margin(0, 0, 0, 0))
  tx <- d; tx$x <- ifelse(tx$cohort == "MIMIC-IV", 0, 1)
  hdr <- data.frame(x = c(0, 1), y = if (is.null(hdr_y)) max(heads$y) else hdr_y, label = c("MIMIC-IV", "eICU-CRD"))
  pt <- ggplot2::ggplot(tx, ggplot2::aes(x, y, label = txt)) +
    ggplot2::geom_text(size = 2.3, family = fig_font, hjust = 0.5) +
    (if (is.null(extra)) NULL else ggplot2::geom_text(data = extra, ggplot2::aes(x, y, label = txt), size = 2.2, family = fig_font, fontface = "italic", inherit.aes = FALSE)) +
    ggplot2::geom_text(data = hdr, ggplot2::aes(x, y, label = label), fontface = "bold", size = 2.4, family = fig_font) +
    ggplot2::scale_x_continuous(limits = c(-0.55, 1.55), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0)) + ggplot2::theme_void()
  list(pl, pm, pt, tx)
}

fig_forest <- function(res) {
  est <- res$estimates
  rows <- list(); heads <- list(); dd <- list(); y <- 0
  for (blk in rev(forest_spec)) {
    for (it in rev(blk[[2]])) {
      y <- y + 1; rows[[length(rows) + 1]] <- data.frame(y = y, label = it[2])
      for (s in names(lab_db)) {
        r <- est[est$source == s & est$analysis == it[1] & est$measure == "OR", ]
        ok <- nrow(r) == 1 && r$status == "estimated"
        dd[[length(dd) + 1]] <- data.frame(y = y, cohort = lab_db[[s]], est = if (ok) r$effect else NA,
          lo = if (ok) r$low else NA, hi = if (ok) r$high else NA,
          txt = if (nrow(r) == 0) "Not applicable" else if (!ok) "Too few events" else fmt_ci(r$effect, r$low, r$high))
      }
    }
    y <- y + 1; heads[[length(heads) + 1]] <- data.frame(y = y, label = blk[[1]]); y <- y + 0.4
  }
  d <- do.call(rbind, dd); d$cohort <- factor(d$cohort, levels = names(col_db))
  d$yy <- d$y + ifelse(d$cohort == "MIMIC-IV", 0.18, -0.18)
  p <- forest_panels(do.call(rbind, rows), do.call(rbind, heads), d, "Odds ratio per 5 breaths/min (log scale)")
  patchwork::wrap_plots(p[[1]], p[[2]], p[[3]], nrow = 1, widths = c(1.15, 1.05, 1.0))
}

fig_subgroups <- function(res) {
  sg <- do.call(rbind, lapply(names(lab_db), function(s) res$by[[s]]$subgroups))
  titles <- c(o2lvl = "Oxygen support, hours 0\u20135", set_doc = "Ventilator rate charted, hours 0\u20135", older = "Age", male = "Sex", case_mix = "Case mix")
  rows <- list(); heads <- list(); dd <- list(); pint <- list(); y <- 0
  for (k in rev(names(titles))) {
    for (s in rev(names(lab_db))) {
      z <- sg[sg$source == s & sg$modifier == k, ]
      for (j in rev(seq_len(nrow(z)))) {
        lvl <- if (k == "case_mix") paste0(z$level[j], " (", lab_db[[s]], ")") else z$level[j]
        if (!(k != "case_mix" && s == "eicu")) { y <- y + 1; rows[[length(rows) + 1]] <- data.frame(y = y, label = lvl, key = paste(k, j, if (k == "case_mix") s else "")) }
      }
    }
    y <- y + 1; heads[[length(heads) + 1]] <- data.frame(y = y, label = titles[[k]], key = k); y <- y + 0.4
  }
  rows <- do.call(rbind, rows); heads <- do.call(rbind, heads)
  for (s in names(lab_db)) for (k in names(titles)) {
    z <- sg[sg$source == s & sg$modifier == k, ]
    for (j in seq_len(nrow(z))) {
      key <- paste(k, j, if (k == "case_mix") s else "")
      yy <- rows$y[rows$key == key]
      dd[[length(dd) + 1]] <- data.frame(y = yy, cohort = lab_db[[s]], est = z$effect[j], lo = z$low[j], hi = z$high[j],
                                         txt = if (is.na(z$effect[j])) "Too few events" else fmt_ci(z$effect[j], z$low[j], z$high[j]))
    }
    pint[[length(pint) + 1]] <- data.frame(y = heads$y[heads$key == k], x = if (s == "mimic") 0 else 1,
      txt = if (is.na(z$p_int[1])) "" else sprintf("P interaction %s", ifelse(z$p_int[1] < 0.001, "<0.001", sprintf("%.2f", z$p_int[1]))))
  }
  d <- do.call(rbind, dd); d$cohort <- factor(d$cohort, levels = names(col_db))
  d$yy <- d$y + ifelse(d$cohort == "MIMIC-IV", 0.15, -0.15)
  d$yy[grepl("\\(", rows$label[match(d$y, rows$y)])] <- d$y[grepl("\\(", rows$label[match(d$y, rows$y)])]
  p <- forest_panels(rows, heads, d, "Odds ratio per 5 breaths/min (log scale)", ylim_pad = 1.4,
                     hdr_y = max(heads$y) + 0.9, extra = do.call(rbind, pint))
  patchwork::wrap_plots(p[[1]], p[[2]], p[[3]], nrow = 1, widths = c(1.15, 1.05, 1.1))
}

make_figures <- function(res, out_dir) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  save_fig(file.path(out_dir, "Figure_1"), 174, 125, function() draw_flow(res), res = 1000)
  p2 <- fig_curve(res); save_fig(file.path(out_dir, "Figure_2"), 120, 90, function() print(p2))
  p3 <- fig_forest(res); save_fig(file.path(out_dir, "Figure_S2"), 174, 175, function() print(p3))
  ps <- fig_subgroups(res); save_fig(file.path(out_dir, "Figure_S1"), 174, 130, function() print(ps))
  invisible(out_dir)
}
