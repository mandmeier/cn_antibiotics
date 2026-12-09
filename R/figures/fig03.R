# Figure 3. Assemble panels A–C into figures/Figure_3.pdf.
#
# Run from cn_antibiotics/:
#   source("R/figures/fig03.R")
#
# Panels are built by fig03a, fig03b, and fig03c (those scripts also
# refresh their own PDF/PNG files when sourced). This file only places
# the panels and chooses the PDF device. cairo_pdf embeds Helvetica
# instead of converting letters to shapes.
#
# The page is 18.3 cm wide (Nature double column). Panel A places drug
# names and the class bars in inches, so that width is the one they were
# measured for. The file is vector, so it has no dpi.

if (!file.exists("R/figures/fig03a_antibiotic_coverage.R")) {
  stop("Working directory must be cn_antibiotics/.")
}
if (!isTRUE(capabilities("cairo"))) {
  stop("cairo is not available. Figure 3 needs cairo_pdf.")
}

library(ggplot2)
library(patchwork)
library(sf)

# ggplot text size is millimetres. 5 pt is Nature's minimum.
PT_TO_MM <- 25.4 / 72
MIN_TEXT_MM <- 5 * PT_TO_MM

load_panel <- function(path) {
  env <- new.env(parent = globalenv())
  sys.source(path, envir = env)
  env
}

# geom_text / geom_sf_text sizes are absolute. Scale them to the slot
# the panel is placed in, and do not go under 5 pt.
scale_text_mm <- function(plot, factor, min_mm = MIN_TEXT_MM) {
  plot$layers <- lapply(plot$layers, function(layer) {
    geom <- class(layer$geom)[1]
    if (!geom %in% c("GeomText", "GeomSfText")) {
      return(layer)
    }
    if (!is.null(layer$aes_params$size)) {
      layer$aes_params$size <- max(layer$aes_params$size * factor, min_mm)
    }
    if ("size" %in% names(layer$data) && is.numeric(layer$data$size)) {
      layer$data$size <- pmax(layer$data$size * factor, min_mm)
    }
    layer
  })
  plot
}

tag_theme <- theme(
  text = element_text(family = "Helvetica", colour = "#1F2933"),
  plot.tag = element_text(family = "Helvetica", face = "bold", size = 8),
  plot.tag.position = "topleft",
  plot.title = element_text(family = "Helvetica", face = "bold", size = 11, colour = "#1F2933"),
  plot.background = element_rect(fill = "white", colour = NA),
  panel.background = element_rect(fill = "white", colour = NA)
)

message("Building panel A")
panel_a <- load_panel("R/figures/fig03a_antibiotic_coverage.R")
message("Building panel B")
panel_b <- load_panel("R/figures/fig03b_env_carss_venn.R")
message("Building panel C")
panel_c <- load_panel("R/figures/fig03c_env_antibiotics_map.R")

ylim <- panel_a$panel_left$coordinates$limits$y
if (length(ylim) != 2L || anyNA(ylim)) {
  stop("Panel A is missing coord limits; the layout cannot match row spacing.")
}
y_top <- ylim[[2]]
# Distance from the last drug row (y = 1) to the bottom of the left panel.
pad_below <- 1 - ylim[[1]]
y_last_right <- panel_a$y_scale_n - panel_a$n_right + 1
y_lo <- y_last_right - pad_below

panel_right <- panel_a$panel_right
panel_right$coordinates$limits$y <- c(y_lo, y_top)

# Drug columns have no title of their own. The letter and title are a
# separate strip, so both columns start on the same row.
col_margin <- theme(
  plot.margin = margin(2, panel_a$MARGIN_R_PT, 2, panel_a$MARGIN_L_PT)
)
panel_left <- panel_a$panel_left + col_margin
panel_right <- panel_right +
  col_margin +
  theme(plot.background = element_rect(fill = "white", colour = NA))

# Drug columns share a y scale. The right column is only as tall as its
# own rows; B and C use the space under it.
range_left <- y_top - ylim[[1]]
range_right <- y_top - y_lo
pad_in <- (2 + 2) / 72
h_coord_left <- panel_a$PANEL_H_IN
h_coord_right <- h_coord_left * range_right / range_left
h_left <- h_coord_left + pad_in
h_right <- h_coord_right + pad_in
h_bc <- h_left - h_right
fig_w_cm <- panel_a$FIG_W_CM
fig_w <- fig_w_cm / 2.54

# Right column is half the page. The map is wider than the Venn.
# b is wide enough for its letter and title on one line.
bc_widths <- c(1.15, 1.55)
right_w <- fig_w / 2
slot_w_b <- right_w * bc_widths[[1]] / sum(bc_widths)
slot_w_c <- right_w * bc_widths[[2]] / sum(bc_widths)

# Letter and title share a baseline. b and c use the same strip height.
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
head_a <- panel_heading(
  "a", "Antibiotics coverage by dataset and sample groups", fig_w
)
head_b <- panel_heading("b", "Environmental vs CARSS", slot_w_b)
head_c <- panel_heading("c", "Antibiotics per province", slot_w_c)
grDevices::dev.off()

h_body <- h_bc - head_h
if (h_body < 1.5) {
  stop("Panels B and C have no room under the headings.")
}

venn <- panel_b$fig +
  labs(title = NULL, subtitle = NULL, tag = NULL) +
  theme(
    plot.subtitle = element_blank(),
    plot.margin = margin(1, 2, 1, 2)
  )
venn <- scale_text_mm(venn, min(slot_w_b / 6.0, h_body / 5.2))

map <- panel_c$fig03c +
  coord_sf(xlim = c(73, 135.5), ylim = c(17, 54), expand = FALSE) +
  labs(title = NULL, subtitle = NULL, tag = NULL) +
  theme(
    plot.subtitle = element_blank(),
    plot.margin = margin(1, 2, 1, 2)
  )
# 4 pt keeps counts inside the small provinces. 5 pt overlaps on the coast.
map <- scale_text_mm(
  map,
  min(1, slot_w_c / 8.5, h_body / 7.2),
  min_mm = 4 * PT_TO_MM
)

bc_heads <- head_b | head_c
bc_heads <- bc_heads + plot_layout(widths = bc_widths)
bc_body <- venn | map
bc_body <- bc_body + plot_layout(widths = bc_widths)
bottom <- (bc_heads / bc_body) +
  plot_layout(heights = c(head_h, h_body))

right_col <- (panel_right / bottom) +
  plot_layout(heights = c(h_right, h_bc))
drugs <- panel_left | right_col

fig3 <- (head_a / drugs) +
  plot_layout(heights = c(head_h, h_left))
fig3 <- fig3 & theme(
  plot.background = element_rect(fill = "white", colour = NA)
)
fig_h <- head_h + h_left

out_pdf <- "figures/Figure_3.pdf"
ggsave(
  out_pdf,
  fig3,
  width = fig_w_cm,
  height = fig_h * 2.54,
  units = "cm",
  device = grDevices::cairo_pdf,
  family = "Helvetica",
  bg = "white"
)

message(
  "Wrote ", out_pdf,
  " (", fig_w_cm, " cm x ", round(fig_h * 2.54, 1), " cm, cairo_pdf)"
)
message(
  "Right-hand drugs use y ", round(y_lo, 2), " to ", round(y_top, 2),
  "; B/C height ", round(h_bc, 2), " in"
)
