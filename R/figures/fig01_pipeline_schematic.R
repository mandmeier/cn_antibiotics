# Figure 1. Schematic of the data pipeline.
#
# Three inputs, one harmonization step, three province-level tables.
# The counts printed in the output boxes are read from the curated CSVs,
# so re-sourcing this file after a data update refreshes the figure.
#
# Run from cn_antibiotics/ (the RStudio project root):
#   source("R/figures/fig01_pipeline_schematic.R")
#
# Writes figures/Figure_1.pdf (cairo_pdf, Helvetica embedded), same page
# width as Figure 2 and Figure 3. Icons are the literature, CARSS, and NBS
# marks stored as raw RGBA in R/figures/assets/. No LibreOffice step.

if (!file.exists("data/output/primary/env_province.csv")) {
  stop("Working directory must be cn_antibiotics/.")
}
if (!isTRUE(capabilities("cairo"))) {
  stop("cairo is not available. Figure 1 needs cairo_pdf.")
}

library(readr)

# ---- inputs -----------------------------------------------------------------

env_province <- read_csv(
  "data/output/primary/env_province.csv",
  show_col_types = FALSE
)
resistance <- read_csv(
  "data/output/primary/resistance_province.csv",
  show_col_types = FALSE
)
yearbook <- read_csv(
  "data/output/primary/yearbook_province.csv",
  show_col_types = FALSE
)
env_records <- read_csv(
  "data/output/supporting/env_records.csv",
  show_col_types = FALSE
)

fmt_n <- function(x) {
  format(as.integer(x), big.mark = ",", scientific = FALSE, trim = TRUE)
}

n_levels <- function(x) length(unique(x[!is.na(x)]))

year_span <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) stop("A year column used in Figure 1 is empty.")
  sprintf("%d-%d", min(x), max(x))
}

# env_province keeps the papers' sample_type labels, which are finer than
# the six harmonized matrices. The matrix count is the harmonized set on
# env_records, the table the province medians were aggregated from.
env_lines <- c(
  paste(fmt_n(nrow(env_province)), "Records"),
  paste(n_levels(env_province$province), "Provinces"),
  paste(n_levels(env_province$antibiotic), "Antibiotics"),
  paste(n_levels(env_records$matrix), "Matrices"),
  paste(n_levels(env_province$reference_number), "Source refs"),
  paste("Years", year_span(env_province$sample_year))
)
res_lines <- c(
  paste(fmt_n(nrow(resistance)), "Records"),
  paste(n_levels(resistance$province), "Provinces"),
  paste(n_levels(resistance$antibiotic), "Antibiotics"),
  paste(n_levels(resistance$bacteria_species), "Pathogens"),
  paste("Years", year_span(resistance$year))
)
yb_lines <- c(
  paste(fmt_n(nrow(yearbook)), "Records"),
  paste(n_levels(yearbook$province), "Provinces"),
  paste(n_levels(yearbook$metric), "Metrics"),
  paste("Years", year_span(yearbook$year))
)

# ---- page geometry (cm) -----------------------------------------------------
# 18.3 cm is the Nature double-column width used for Figures 2 and 3.

FIG_W <- 18.3
PAD <- 0.40
IN_W <- 3.62
MID_W <- 5.55
OUT_W <- 4.40
BOX_H <- 2.70
BOX_GAP <- 0.50
BOTTOM <- 0.36

gutter <- (FIG_W - 2 * PAD - IN_W - MID_W - OUT_W) / 2
if (gutter < 1.2) stop("Figure 1 columns overlap. Narrow a box.")

x_in <- PAD
x_mid <- x_in + IN_W + gutter
x_out <- x_mid + MID_W + gutter

y_bot <- BOTTOM
y_midbox <- BOTTOM + BOX_H + BOX_GAP
y_top <- BOTTOM + 2 * (BOX_H + BOX_GAP)
boxes_top <- y_top + BOX_H
mid_h <- boxes_top - y_bot

HEADER_PT <- 12
header_h <- 2 * HEADER_PT * 0.95 * 2.54 / 72
FIG_H <- boxes_top + 0.20 + header_h + 0.30

COL_ENV <- "#B6CBBE"   # #2F6B45 at 35% over white
COL_RES <- "#B6C7D0"   # #2F5F7A at 35% over white
COL_YB <- "#CBC0D0"    # #6B4C7A at 35% over white
COL_HARM <- "#F7E8D0"
COL_LINE <- "#3D4A54"
COL_ARROW <- "#5A6A76"
COL_INK <- "#181F26"

# Stroke widths are centimetres. cairo_pdf treats lwd = 1 as 1/96 inch.
lwd_cm <- function(cm) cm / 2.54 * 96

# ---- icons ------------------------------------------------------------------

read_rgba <- function(path) {
  con <- file(path, "rb")
  on.exit(close(con), add = TRUE)
  magic <- readChar(con, 4L, useBytes = TRUE)
  if (!identical(magic, "RGBA")) stop("Not an RGBA icon: ", path)
  wh <- readBin(con, "integer", n = 2L, size = 4L, endian = "little")
  n <- wh[1] * wh[2]
  bytes <- readBin(con, "raw", n = n * 4L)
  if (length(bytes) != n * 4L) stop("Truncated icon: ", path)
  list(w = wh[1], h = wh[2], rgba = bytes)
}

rgba_raster <- function(img) {
  n <- img$w * img$h
  bytes <- as.integer(img$rgba)
  cols <- sprintf(
    "#%02X%02X%02X%02X",
    bytes[seq(1L, by = 4L, length.out = n)],
    bytes[seq(2L, by = 4L, length.out = n)],
    bytes[seq(3L, by = 4L, length.out = n)],
    bytes[seq(4L, by = 4L, length.out = n)]
  )
  as.raster(matrix(cols, nrow = img$h, ncol = img$w, byrow = TRUE))
}

icon_literature <- rgba_raster(read_rgba("R/figures/assets/icon_literature.rgba"))
icon_carss <- rgba_raster(read_rgba("R/figures/assets/icon_carss.rgba"))
icon_nbs <- rgba_raster(read_rgba("R/figures/assets/icon_nbs.rgba"))

# ---- drawing ----------------------------------------------------------------

cm <- function(x) grid::unit(x, "cm")

str_w <- function(label, pt, face = "plain") {
  grob <- grid::textGrob(
    label,
    gp = grid::gpar(fontsize = pt, fontfamily = "Helvetica", fontface = face)
  )
  grid::convertWidth(grid::grobWidth(grob), "cm", valueOnly = TRUE)
}

pt_cm <- function(pt) pt * 2.54 / 72

draw_box <- function(x, y, w, h, fill) {
  grid::grid.rect(
    x = cm(x + w / 2), y = cm(y + h / 2),
    width = cm(w), height = cm(h),
    gp = grid::gpar(fill = fill, col = COL_LINE, lwd = lwd_cm(0.045))
  )
}

draw_arrow <- function(x0, y0, x1, y1) {
  grid::grid.lines(
    x = cm(c(x0, x1)), y = cm(c(y0, y1)),
    arrow = grid::arrow(angle = 22, length = cm(0.28), type = "closed"),
    gp = grid::gpar(
      col = COL_ARROW, fill = COL_ARROW,
      lwd = lwd_cm(0.04), lineend = "round"
    )
  )
}

# A bullet is a filled circle, so the PDF does not depend on a bullet glyph.
draw_bullets <- function(x, y, w, h, lines, pt) {
  line_h <- pt_cm(pt) * 1.18
  bullet_gap <- 0.20
  widths <- vapply(lines, str_w, numeric(1), pt = pt, face = "plain")
  too_wide <- widths + bullet_gap > w - 0.24
  if (any(too_wide)) {
    stop(
      "Figure 1 stat does not fit its box: ",
      paste(lines[too_wide], collapse = "; ")
    )
  }
  block_w <- max(widths) + bullet_gap
  block_h <- length(lines) * line_h
  x_left <- x + (w - block_w) / 2
  y_line <- y + h / 2 + block_h / 2 - line_h / 2
  for (i in seq_along(lines)) {
    grid::grid.circle(
      x = cm(x_left + 0.045), y = cm(y_line),
      r = cm(0.048),
      gp = grid::gpar(fill = COL_INK, col = NA)
    )
    grid::grid.text(
      lines[i],
      x = cm(x_left + bullet_gap), y = cm(y_line),
      just = c("left", "centre"),
      gp = grid::gpar(
        fontfamily = "Helvetica", fontsize = pt, col = COL_INK
      )
    )
    y_line <- y_line - line_h
  }
}

draw_output <- function(x, y, title, lines, fill) {
  draw_box(x, y, OUT_W, BOX_H, fill)
  title_pt <- 8.5
  line_pt <- 8
  title_h <- pt_cm(title_pt)
  line_h <- pt_cm(line_pt) * 1.18
  block_h <- title_h + 0.10 + length(lines) * line_h
  if (block_h > BOX_H - 0.16) {
    stop("Figure 1 output box is too short for ", title)
  }
  if (str_w(title, title_pt, "bold") > OUT_W - 0.16) {
    stop("Figure 1 filename does not fit its box: ", title)
  }
  top <- y + BOX_H / 2 + block_h / 2
  grid::grid.text(
    title,
    x = cm(x + OUT_W / 2), y = cm(top - title_h / 2),
    just = "centre",
    gp = grid::gpar(
      fontfamily = "Helvetica", fontface = "bold",
      fontsize = title_pt, col = COL_INK
    )
  )
  stats_top <- top - title_h - 0.10
  stats_h <- length(lines) * line_h
  draw_bullets(x, stats_top - stats_h, OUT_W, stats_h, lines, line_pt)
}

draw_icon <- function(raster, x, y, w, h) {
  grid::grid.raster(
    raster,
    x = cm(x + w / 2), y = cm(y + h / 2),
    width = cm(w), height = cm(h),
    interpolate = TRUE
  )
}

draw_input <- function(x, y, fill, icon, icon_w, icon_h, title, lines) {
  draw_box(x, y, IN_W, BOX_H, fill)
  pad <- 0.16
  icon_x <- x + pad
  icon_y <- y + BOX_H - pad - icon_h
  draw_icon(icon, icon_x, icon_y, icon_w, icon_h)
  if (identical(title, "Literature")) {
    grid::grid.rect(
      x = cm(icon_x + icon_w / 2), y = cm(icon_y + icon_h / 2),
      width = cm(icon_w), height = cm(icon_h),
      gp = grid::gpar(fill = NA, col = COL_LINE, lwd = lwd_cm(0.025))
    )
  }
  title_x <- icon_x + icon_w + 0.14
  title_pt <- 11
  if (str_w(title, title_pt, "bold") > x + IN_W - title_x - 0.10) {
    stop("Figure 1 input title does not fit: ", title)
  }
  grid::grid.text(
    title,
    x = cm(title_x), y = cm(icon_y + icon_h / 2),
    just = c("left", "centre"),
    gp = grid::gpar(
      fontfamily = "Helvetica", fontface = "bold",
      fontsize = title_pt, col = COL_INK
    )
  )
  body_pt <- 9
  body <- paste(lines, collapse = "\n")
  body_w <- max(vapply(lines, str_w, numeric(1), pt = body_pt))
  if (body_w > IN_W - 0.24) stop("Figure 1 input text does not fit: ", title)
  body_top <- icon_y - 0.06
  body_bot <- y + 0.10
  grid::grid.text(
    body,
    x = cm(x + IN_W / 2), y = cm((body_top + body_bot) / 2),
    just = "centre",
    gp = grid::gpar(
      fontfamily = "Helvetica", fontsize = body_pt, col = COL_INK,
      lineheight = 1.05
    )
  )
}

draw_figure1 <- function() {
  grid::grid.rect(
    gp = grid::gpar(fill = "white", col = NA)
  )

  headers <- c(
    "Input Data",
    "Standardization and\nHarmonization",
    "Province-level\ninteroperable datasets"
  )
  header_x <- c(x_in + IN_W / 2, x_mid + MID_W / 2, x_out + OUT_W / 2)
  header_y <- boxes_top + 0.20 + header_h / 2
  # Headings may run wider than their column. They still must not meet.
  widths <- vapply(strsplit(headers, "\n", fixed = TRUE), function(lines) {
    max(vapply(lines, str_w, numeric(1), pt = HEADER_PT, face = "bold"))
  }, numeric(1))
  for (i in seq_len(length(headers) - 1L)) {
    gap <- (header_x[i + 1L] - widths[i + 1L] / 2) - (header_x[i] + widths[i] / 2)
    if (gap < 0.25) stop("Figure 1 column headings collide.")
  }
  for (i in seq_along(headers)) {
    grid::grid.text(
      headers[i],
      x = cm(header_x[i]), y = cm(header_y),
      just = "centre",
      gp = grid::gpar(
        fontfamily = "Helvetica", fontface = "bold",
        fontsize = HEADER_PT, col = COL_INK, lineheight = 0.95
      )
    )
  }

  draw_input(
    x_in, y_top, COL_ENV, icon_literature, 0.82, 0.82,
    "Literature",
    c("Environmental", "antibiotics", "concentrations")
  )
  draw_input(
    x_in, y_midbox, COL_RES, icon_carss, 0.70, 0.79,
    "CARSS",
    c("Clinical microbial", "antibiotics", "resistance")
  )
  draw_input(
    x_in, y_bot, COL_YB, icon_nbs, 0.78, 0.75,
    "NBS",
    c("Statistical Yearbook", "Socioeconomic", "metrics")
  )

  draw_box(x_mid, y_bot, MID_W, mid_h, COL_HARM)
  harm <- list(
    c("Consistent Antibiotic", "names (INN)"),
    c("Mapping to Antibiotic", "classes"),
    c("Unifying sample types", "(Matrices)"),
    "Harmonizing Provinces",
    c("Standardized matrix-", "specific units")
  )
  harm_pt <- 10
  line_h <- pt_cm(harm_pt) * 1.12
  item_gap <- line_h * 0.45
  harm_h <- sum(vapply(harm, length, integer(1))) * line_h +
    (length(harm) - 1L) * item_gap
  text_indent <- 0.28
  harm_widths <- vapply(unlist(harm), str_w, numeric(1), pt = harm_pt)
  if (max(harm_widths) + text_indent + 0.36 > MID_W) {
    stop("Figure 1 harmonization text does not fit.")
  }
  block_w <- max(harm_widths) + text_indent
  x_text <- x_mid + (MID_W - block_w) / 2
  y_line <- y_bot + mid_h / 2 + harm_h / 2 - line_h / 2
  for (item in harm) {
    item <- as.character(item)
    grid::grid.circle(
      x = cm(x_text + 0.05), y = cm(y_line),
      r = cm(0.055),
      gp = grid::gpar(fill = COL_INK, col = NA)
    )
    for (j in seq_along(item)) {
      grid::grid.text(
        item[j],
        x = cm(x_text + text_indent), y = cm(y_line),
        just = c("left", "centre"),
        gp = grid::gpar(
          fontfamily = "Helvetica", fontsize = harm_pt, col = COL_INK
        )
      )
      y_line <- y_line - line_h
    }
    y_line <- y_line - item_gap
  }

  draw_output(x_out, y_top, "env_province.csv", env_lines, COL_ENV)
  draw_output(x_out, y_midbox, "resistance_province.csv", res_lines, COL_RES)
  draw_output(x_out, y_bot, "yearbook_province.csv", yb_lines, COL_YB)

  # Arrows leave the input boxes and arrive on the harmonization box,
  # then leave that box for the three outputs. Outer arrows angle in.
  in_x2 <- x_in + IN_W + 0.08
  mid_x1 <- x_mid - 0.06
  mid_x2 <- x_mid + MID_W + 0.06
  out_x1 <- x_out - 0.08
  cy <- function(y) y + BOX_H / 2
  mid_top <- y_bot + mid_h
  draw_arrow(in_x2, cy(y_top), mid_x1, mid_top - 0.22 * mid_h)
  draw_arrow(in_x2, cy(y_midbox), mid_x1, cy(y_midbox))
  draw_arrow(in_x2, cy(y_bot), mid_x1, mid_top - 0.78 * mid_h)
  draw_arrow(mid_x2, mid_top - 0.22 * mid_h, out_x1, cy(y_top))
  draw_arrow(mid_x2, cy(y_midbox), out_x1, cy(y_midbox))
  draw_arrow(mid_x2, mid_top - 0.78 * mid_h, out_x1, cy(y_bot))
}

out_pdf <- "figures/Figure_1.pdf"
dir.create("figures", showWarnings = FALSE)

render_figure1 <- function() {
  grDevices::cairo_pdf(
    out_pdf,
    width = FIG_W / 2.54,
    height = FIG_H / 2.54,
    family = "Helvetica",
    bg = "white"
  )
  on.exit(grDevices::dev.off(), add = TRUE)
  draw_figure1()
}
render_figure1()

message(
  "Wrote ", out_pdf,
  " (", FIG_W, " cm x ", round(FIG_H, 1), " cm, cairo_pdf)"
)
message("env_province: ", paste(env_lines, collapse = "; "))
message("resistance_province: ", paste(res_lines, collapse = "; "))
message("yearbook_province: ", paste(yb_lines, collapse = "; "))
