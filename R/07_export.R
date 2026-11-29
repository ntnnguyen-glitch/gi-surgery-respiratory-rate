# Aggregate outputs only (no patient-level rows).
export_results <- function(res, out) {
  utils::write.csv(res$estimates, file.path(out, "estimates.csv"), row.names = FALSE)
  if (res$gate) {
    for (s in names(res$by)) {
      utils::write.csv(res$by[[s]]$baseline, file.path(out, paste0("baseline_", s, ".csv")), row.names = FALSE)
      utils::write.csv(res$by[[s]]$subgroups, file.path(out, paste0("subgroups_", s, ".csv")), row.names = FALSE)
      utils::write.csv(res$by[[s]]$curve, file.path(out, paste0("standardized_curve_", s, ".csv")), row.names = FALSE)
    }
  }
  jsonlite::write_json(list(gate = res$gate, flows = res$flows), file.path(out, "summary.json"), auto_unbox = TRUE, pretty = TRUE)
  saveRDS(res, file.path(out, "results.rds"))
}
