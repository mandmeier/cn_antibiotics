# Rebuild manuscript Figures 1–3 (submission PDFs in figures/).
#
# From the repository root, after curated tables exist:
#   Rscript run_figures.R
#   Rscript run_figures.R --only 1
#   Rscript run_figures.R --only 2,3
#
# Requires cairo (capabilities("cairo") == TRUE) and Helvetica.
# Map panels also need GDAL/PROJ (see README) and data/raw/cn_shp/.

args <- commandArgs(trailingOnly = TRUE)

if (!file.exists("R/figures/fig01_pipeline_schematic.R")) {
  stop("Working directory must be the cn_antibiotics repository root.")
}
if (!isTRUE(capabilities("cairo"))) {
  stop("cairo is not available. Figures need cairo_pdf.")
}

wanted <- c("1", "2", "3")
if ("--only" %in% args) {
  i <- match("--only", args)
  if (is.na(i) || i == length(args)) {
    stop("Usage: Rscript run_figures.R [--only 1,2,3]")
  }
  wanted <- trimws(strsplit(args[[i + 1L]], ",", fixed = TRUE)[[1]])
  bad <- setdiff(wanted, c("1", "2", "3"))
  if (length(bad)) {
    stop("Unknown figure id(s): ", paste(bad, collapse = ", "))
  }
}

scripts <- c(
  "1" = "R/figures/fig01_pipeline_schematic.R",
  "2" = "R/figures/fig02.R",
  "3" = "R/figures/fig03.R"
)

for (id in wanted) {
  path <- unname(scripts[id])
  message("\n==> Figure ", id, ": ", path)
  expr <- sprintf("source(%s, local = new.env(parent = globalenv()))", deparse(path))
  status <- system2("Rscript", c("-e", expr), stdout = "", stderr = "")
  if (!identical(status, 0L)) {
    stop("Figure build failed at ", path, " (exit status ", status, ").", call. = FALSE)
  }
}

message("\nWrote figures/Figure_{", paste(wanted, collapse = ","), "}.pdf")
