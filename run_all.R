# Respiratory rate in ICU hours 0-5 and in-hospital death after gastrointestinal surgery
# with preserved mean oxygen saturation. MIMIC-IV v3.1 and eICU-CRD v2.0, analyzed separately.
# Usage:
#   Rscript run_all.R --mimic /path/mimic-iv-3.1 --eicu /path/eicu-crd-2.0 --private /path/private --output results [--reuse]

args <- commandArgs(trailingOnly = TRUE)
opt <- list(private = "private", output = "results", reuse = FALSE)
i <- 1
while (i <= length(args)) {
  key <- sub("^--", "", args[i])
  if (key == "reuse") { opt$reuse <- TRUE; i <- i + 1; next }
  opt[[key]] <- args[i + 1]; i <- i + 2
}
suppressPackageStartupMessages({
  library(DBI); library(duckdb); library(sandwich); library(survival); library(mice)
  library(ggplot2); library(patchwork); library(officer); library(flextable); library(jsonlite); library(pROC)
})
set.seed(20261129)
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) source(f)
dir.create(opt$output, showWarnings = FALSE, recursive = TRUE)

built <- list()
for (s in c("mimic", "eicu")) {
  if (!(opt$reuse && file.exists(file.path(opt$private, paste0(s, ".duckdb")))))
    extract_source(s, opt[[s]], "sql", opt$private)
  raw <- read_source(opt$private, s)
  built[[s]] <- build_cohort(raw, s)
  if (s == "mimic") { ext <- build_cohort(raw, s, "gi_ext"); built[[s]]$ext <- ext$data; built[[s]]$ext_flow <- ext$flow }
}
res <- run_analysis(built)
res$session <- utils::sessionInfo()
export_results(res, opt$output)
if (!res$gate) stop("Primary criterion not met in both databases; only primary estimates were written.")
make_tables(res, file.path(opt$output, "tables.docx"))
make_figures(res, file.path(opt$output, "figures"))
cat("Primary criterion met in both databases.\n")
