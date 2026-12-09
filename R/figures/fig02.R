# Figure 2. Assemble panels A–C into figures/Figure_2.pdf.
#
# Run from cn_antibiotics/:
#   source("R/figures/fig02.R")
#
# Panels are built by fig02a, fig02b, and fig02c (those scripts also
# refresh their own PDF/PNG files when sourced). This file only places
# the panels and chooses the PDF device. cairo_pdf embeds Helvetica
# instead of converting letters to shapes.
#
# The page is 18.3 cm wide (Nature double column). Panels A and B place
# their marks in inches, so that width is the one the type was measured
# against. The file is vector, so it has no dpi.

if (!file.exists("R/figures/fig02a_harmonization_uniques.R")) {
  stop("Working directory must be cn_antibiotics/.")
}
if (!isTRUE(capabilities("cairo"))) {
  stop("cairo is not available. Figure 2 needs cairo_pdf.")
}

library(ggplot2)
library(patchwork)

load_panel <- function(path) {
  env <- new.env(parent = globalenv())
  sys.source(path, envir = env)
  env
}

message("Building panel A")
panel_a <- load_panel("R/figures/fig02a_harmonization_uniques.R")
message("Building panel B")
panel_b <- load_panel("R/figures/fig02b_env_qc_flow.R")
message("Building panel C")
panel_c <- load_panel("R/figures/fig02c_env_measurement_map.R")

gap_in <- 0.08
fig_w <- panel_a$panel_w
w_c <- fig_w - panel_b$panel_w - gap_in
if (w_c < 2.6) {
  stop("The map slot is narrower than 2.6 in. Shorten the QC stage labels.")
}

# One heading strip per panel. The letter and the title share a baseline,
# and panels on the same row use the same strip height so those lines match.
text_width_in <- function(label, pt, face) {
  grob <- grid::textGrob(
    label,
    gp = grid::gpar(fontsize = pt, fontfamily = "Helvetica", fontface = face)
  )
  grid::convertWidth(grid::grobWidth(grob), "in", valueOnly = TRUE)
}
grDevices::cairo_pdf(tempfile(fileext = ".pdf"), width = 4, height = 1, family = "Helvetica")

panel_heading <- function(tag, title, width_in) {
  tag_w <- text_width_in(tag, 8, "bold")
  title_x <- 0.04 + tag_w + 0.07
  if (title_x + text_width_in(title, 7, "bold") > width_in - 0.04) {
    stop("Panel ", tag, " title does not fit its column.")
  }
  ggplot() +
    annotate(
      "text", x = 0.04, y = 0.045, label = tag,
      hjust = 0, vjust = 0,
      size = 8 * 25.4 / 72, fontface = "bold", family = "Helvetica",
      colour = "#1F2933"
    ) +
    annotate(
      "text", x = title_x, y = 0.045, label = title,
      hjust = 0, vjust = 0,
      size = 7 * 25.4 / 72, fontface = "bold", family = "Helvetica",
      colour = "#1F2933"
    ) +
    coord_cartesian(xlim = c(0, width_in), ylim = c(0, head_h), expand = FALSE) +
    theme_void() +
    theme(
      plot.margin = margin(0, 0, 0, 0),
      plot.background = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA)
    )
}

head_h <- 0.20
head_a <- panel_heading("a", "Unique values before and after cleaning", fig_w)
head_b <- panel_heading("b", "Environmental records QC filters", panel_b$panel_w)
head_c <- panel_heading("c", "Measurements per province", w_c)
grDevices::dev.off()

# A across the top. B and the map share the row under it.
# The spacer is the gap the outside count labels were running into.
# The colour bar is rectangles, not ggplot's bitmap guide.
map_h <- panel_b$panel_h - panel_c$legend_h
if (map_h < 1.8) {
  stop("The map row is too short for the legend.")
}
b_col <- (head_b / panel_b$fig02b) +
  plot_layout(heights = c(head_h, panel_b$panel_h))
c_col <- wrap_plots(
  head_c, panel_c$fig02c, panel_c$fig02c_legend,
  ncol = 1,
  heights = c(head_h, map_h, panel_c$legend_h)
)

bottom <- wrap_plots(
  b_col, plot_spacer(), c_col,
  nrow = 1,
  widths = c(panel_b$panel_w, gap_in, w_c)
)

a_col <- (head_a / panel_a$fig02a) +
  plot_layout(heights = c(head_h, panel_a$panel_h))
fig2 <- wrap_plots(
  wrap_elements(full = a_col),
  wrap_elements(full = bottom),
  ncol = 1,
  heights = c(head_h + panel_a$panel_h, head_h + panel_b$panel_h)
)

fig_h <- head_h + panel_a$panel_h + head_h + panel_b$panel_h
fig_w_cm <- 18.3
fig_h_cm <- fig_h * 2.54

out_pdf <- "figures/Figure_2.pdf"
ggsave(
  out_pdf,
  fig2,
  width = fig_w_cm,
  height = fig_h_cm,
  units = "cm",
  device = grDevices::cairo_pdf,
  family = "Helvetica",
  bg = "white"
)

message(
  "Wrote ", out_pdf,
  " (", fig_w_cm, " cm x ", round(fig_h_cm, 1), " cm, cairo_pdf)"
)
message(
  "Panel B is ", round(panel_b$panel_w, 2), " in; map slot ", round(w_c, 2), " in"
)
