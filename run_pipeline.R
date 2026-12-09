# Rebuild curated tables from data/raw/.
#
# From the repository root:
#   Rscript run_pipeline.R
#   Rscript run_pipeline.R --skip-verify
#   Rscript run_pipeline.R --stage-deposit
#
# Steps 01–07 write data/output/ and data/intermediate/validation/.
# By default, R/qa/verify_curated_outputs.R then checks SHA256SUMS.
# --stage-deposit also runs R/08_stage_deposit.R (Zenodo zip).

args <- commandArgs(trailingOnly = TRUE)
skip_verify <- "--skip-verify" %in% args
stage_deposit <- "--stage-deposit" %in% args

if (!file.exists("R/01_clean_environmental_data.R")) {
  stop("Working directory must be the cn_antibiotics repository root.")
}

scripts <- c(
  "R/01_clean_environmental_data.R",
  "R/02_clean_resistance_data.R",
  "R/03_clean_yearbook_data.R",
  "R/04_env_abx_per_province.R",
  "R/04b_env_abx_per_site.R",
  "R/05_build_codebook.R",
  "R/06_build_join_key.R",
  "R/07_curate_yearbook_core.R"
)

if (stage_deposit) {
  scripts <- c(scripts, "R/08_stage_deposit.R")
}

run_script <- function(path) {
  message("\n==> ", path)
  # Each pipeline script is a standalone program; isolate with Rscript so
  # earlier steps cannot leave objects or options that affect later ones.
  status <- system2(
    command = "Rscript",
    args = path,
    stdout = "",
    stderr = ""
  )
  if (!identical(status, 0L)) {
    stop("Pipeline failed at ", path, " (exit status ", status, ").", call. = FALSE)
  }
}

message("Running curated-data pipeline (", length(scripts), " scripts)")
for (path in scripts) {
  run_script(path)
}

if (!skip_verify) {
  message("\n==> R/qa/verify_curated_outputs.R")
  status <- system2("Rscript", "R/qa/verify_curated_outputs.R", stdout = "", stderr = "")
  if (!identical(status, 0L)) {
    stop("Pipeline finished but curated-output verification failed.", call. = FALSE)
  }
}

message("\nPipeline complete.")
