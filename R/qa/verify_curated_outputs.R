# Check curated and validation files against SHA256SUMS at the repo root.
#
# From the repository root:
#   Rscript R/qa/verify_curated_outputs.R
#
# After run_pipeline.R, write_csv_reproducible() leaves unchanged tables
# byte-identical, so this check confirms a rebuild did not alter products.
# If you delete outputs and regenerate from scratch, floating-point CSV
# text may differ even when values match; keep the committed files in place
# (or restore them from git/Zenodo) before verifying in that case.

if (!file.exists("SHA256SUMS")) {
  stop("Working directory must be the cn_antibiotics repository root.")
}

sha256_file <- function(path) {
  out <- system2("shasum", c("-a", "256", path), stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(out, "status")) && attr(out, "status") != 0L) {
    stop("shasum failed for ", path, ": ", paste(out, collapse = " "))
  }
  tolower(sub(" .*", "", out[[1]]))
}

lines <- readLines("SHA256SUMS", warn = FALSE)
lines <- lines[nzchar(lines) & !startsWith(lines, "#")]

parse_sum_line <- function(line) {
  # shasum / coreutils format: "<hash><two spaces or space-star><path>"
  m <- regexec("^([0-9a-fA-F]+) [ *](.+)$", line)
  parts <- regmatches(line, m)[[1]]
  if (length(parts) != 3L) {
    stop("Unrecognized SHA256SUMS line: ", line)
  }
  list(hash = tolower(parts[[2]]), path = parts[[3]])
}

entries <- lapply(lines, parse_sum_line)
failed <- character()

for (entry in entries) {
  if (!file.exists(entry$path)) {
    message("MISSING  ", entry$path)
    failed <- c(failed, entry$path)
    next
  }
  got_hash <- sha256_file(entry$path)
  if (!identical(got_hash, entry$hash)) {
    message("FAIL     ", entry$path)
    failed <- c(failed, entry$path)
  } else {
    message("OK       ", entry$path)
  }
}

if (length(failed)) {
  stop(
    length(failed), " file(s) differ from SHA256SUMS:\n  ",
    paste(failed, collapse = "\n  "),
    call. = FALSE
  )
}

message("All ", length(entries), " curated/validation files match SHA256SUMS.")
