# Fig. 2B — Environmental records QC filter funnel
#
# Horizontal stacked bars: retained (left) vs removed (right) at each stage.
# Counts come from R/01 (data/intermediate/validation/flow_stages.csv).
#
# RStudio: WD = cn_antibiotics/; run after R/01_clean_environmental_data.R

library(dplyr)
library(ggplot2)
library(readr)
library(tidyr)
library(scales)

conflicts_prefer(dplyr::lag)
conflicts_prefer(dplyr::filter)

# ---- inputs -----------------------------------------------------------------

out_dir <- "figures"
dir.create(out_dir, showWarnings = FALSE)

flow_stages <- read_csv(
  "data/intermediate/validation/flow_stages.csv",
  show_col_types = FALSE
)

flow_stages

# Short stage names. The long forms collide with the bars once the
# panel sits beside the map.
label_map <- c(
  "Combined (Zhang unique + supplemental)" = "Combined inputs",
  "After missing conc. / name" = "Missing concentration or name",
  "After non-province place drop" = "Non-province places",
  "After class totals / non-antibiotics / solid waste" =
    "Class totals, non-antibiotics, solid waste",
  "After incompatible unit–matrix pairs" = "Incompatible unit–matrix pairs",
  "After duplicates (source-rank / season)" = "Duplicates",
  "env_records (cleaned)" = "Cleaned records"
)

COL_RETAINED <- "#A8C99A"
COL_REMOVED <- "#C97B7B"
COL_INK <- "#1F2933"
COL_LINE <- "#3D4A54"

pt_to_mm <- function(pt) pt * 25.4 / 72

text_size <- function(labels, pt, face = "plain") {
  vapply(labels, function(label) {
    grob <- grid::textGrob(
      label,
      gp = grid::gpar(
        fontsize = pt,
        fontfamily = "Helvetica",
        fontface = face,
        lineheight = 0.95
      )
    )
    c(
      w = grid::convertWidth(grid::grobWidth(grob), "in", valueOnly = TRUE),
      h = grid::convertHeight(grid::grobHeight(grob), "in", valueOnly = TRUE)
    )
  }, numeric(2))
}

# x and y are inches. A count is centered on a segment only when the
# segment is wider than the text; otherwise it sits just past the bar.
TAG_PT <- 8
TITLE_PT <- 7
LAB_PT <- 7
NUM_PT <- 7
AXIS_PT <- 6.5

fig_w <- 18.3 / 2.54
map_min <- 2.85
gap_in <- 0.08

stages <- flow_stages %>%
  mutate(
    stage_lab = unname(label_map[stage_lab]),
    stage = as.integer(stage)
  )
if (anyNA(stages$stage_lab)) {
  stop("A QC stage has no short label.")
}

# Inputs at the top, cleaned records at the bottom.
stages <- stages %>% arrange(desc(stage))

grDevices::cairo_pdf(tempfile(fileext = ".pdf"), width = 5, height = 2, family = "Helvetica")

lab_size <- text_size(stages$stage_lab, LAB_PT, "plain")
# Wrap a label that would leave the map less than map_min inches wide.
max_lab <- fig_w - gap_in - map_min - 2.15
too_wide <- lab_size["w", ] > max_lab
if (any(too_wide)) {
  stages$stage_lab[too_wide] <- vapply(stages$stage_lab[too_wide], function(label) {
    parts <- strsplit(label, ", ", fixed = TRUE)[[1]]
    if (length(parts) == 1) {
      words <- strsplit(label, " ", fixed = TRUE)[[1]]
      mid <- ceiling(length(words) / 2)
      paste(
        paste(words[seq_len(mid)], collapse = " "),
        paste(words[-seq_len(mid)], collapse = " "),
        sep = "\n"
      )
    } else {
      paste(parts[1], paste(parts[-1], collapse = ", "), sep = ",\n")
    }
  }, character(1))
  lab_size <- text_size(stages$stage_lab, LAB_PT, "plain")
}

count_labs <- comma(c(stages$retained, stages$removed[stages$removed > 0]))
num_size <- text_size(unique(count_labs), NUM_PT, "plain")
num_w <- setNames(num_size["w", ], unique(count_labs))
num_h <- max(num_size["h", ])

axis_breaks <- c(0, 2000, 4000, 6000, 8000)
axis_size <- text_size(comma(axis_breaks), AXIS_PT, "plain")
tag_size <- text_size("b", TAG_PT, "bold")
title_size <- text_size("Environmental records QC filters", TITLE_PT, "bold")
legend_size <- text_size(c("Retained", "Removed"), LAB_PT, "plain")

max_n <- max(stages$retained + stages$removed)
lab_w <- max(lab_size["w", ])
bar_left <- 0.14 + lab_w + 0.08
# Room for an axis label centered on the last tick.
right_pad <- max(axis_size["w", ]) / 2 + 0.04
panel_w <- fig_w - gap_in - map_min
bar_span <- panel_w - bar_left - right_pad
if (bar_span < 1.7) {
  stop("QC bars would be too short for the count labels.")
}

# Place each count. Repeat if a label that missed its segment also
# sticks out past the longest bar — that shrinks the scale.
pad_in <- 0.04
out_gap <- 0.05
place_counts <- function(span) {
  scale <- span / max_n
  pieces <- bind_rows(
    stages %>% transmute(
      stage, stage_lab, component = "Retained",
      n = retained, xmin = 0, xmax = retained
    ),
    stages %>% filter(removed > 0) %>% transmute(
      stage, stage_lab, component = "Removed",
      n = removed, xmin = retained, xmax = retained + removed
    )
  ) %>%
    mutate(
      label = comma(n),
      w_in = (xmax - xmin) * scale,
      label_w = unname(num_w[label]),
      inside = w_in > label_w + 2 * pad_in,
      x = if_else(
        inside,
        bar_left + (xmin + xmax) / 2 * scale,
        bar_left + xmax * scale + out_gap
      ),
      hjust = if_else(inside, 0.5, 0)
    )
  pieces
}

pieces <- place_counts(bar_span)
repeat {
  right_edge <- if_else(pieces$inside, pieces$x + pieces$label_w / 2, pieces$x + pieces$label_w)
  overflow <- max(right_edge) - (bar_left + bar_span)
  if (overflow <= 0.005) break
  bar_span <- bar_span - overflow - 0.01
  panel_w <- bar_left + bar_span + right_pad
  pieces <- place_counts(bar_span)
  if (bar_span < 1.7) stop("QC bars would be too short for the count labels.")
}

# Give back any width the map can use.
panel_w <- bar_left + bar_span + right_pad

inside <- pieces %>% filter(inside)
if (any(inside$x - inside$label_w / 2 < bar_left + inside$xmin * (bar_span / max_n) + 0.01)) {
  stop("A count crosses the left edge of its segment.")
}
if (any(inside$x + inside$label_w / 2 > bar_left + inside$xmax * (bar_span / max_n) - 0.01)) {
  stop("A count crosses the right edge of its segment.")
}
outside <- pieces %>% filter(!inside)
if (nrow(outside) > 0) {
  seg_right <- bar_left + outside$xmax * (bar_span / max_n)
  if (any(outside$x < seg_right + 0.03)) {
    stop("A count outside a bar still touches that bar.")
  }
}

row_h <- max(lab_size["h", ])
row_pitch <- max(0.32, row_h + 0.12, num_h + 0.14)
bar_h <- min(0.18, row_pitch - 0.12)
legend_y <- 0.05
axis_lab_y <- legend_y + 0.14 + 0.08
axis_line_y <- axis_lab_y + max(axis_size["h", ]) + 0.07
y_bottom <- axis_line_y + 0.08 + bar_h / 2
# stages is bottom-to-top after arrange(desc): row 1 of `stages` is the last stage.
# Recompute y with stage number so inputs (stage 1) are on top.
n_stage <- nrow(stages)
y_of <- function(stage) y_bottom + (n_stage - stage) * row_pitch
pieces$y <- y_of(pieces$stage)
stage_y <- y_of(stages$stage)

# The panel letter and title are drawn by fig02.R, on one baseline.
panel_h <- max(stage_y) + bar_h / 2 + 0.06

# Axis labels must not meet each other or the stage names.
axis_x <- bar_left + axis_breaks / max_n * bar_span
for (i in seq_len(length(axis_breaks) - 1)) {
  if (axis_x[i] + axis_size["w", i] / 2 + 0.03 > axis_x[i + 1] - axis_size["w", i + 1] / 2) {
    stop("QC axis labels would overlap.")
  }
}
if (axis_x[1] - axis_size["w", 1] / 2 < bar_left - lab_w - 0.02) {
  stop("The zero tick would meet the stage labels.")
}
grDevices::dev.off()

fill_of <- c(Retained = COL_RETAINED, Removed = COL_REMOVED)
pieces$fill <- unname(fill_of[pieces$component])

# ---- plot -------------------------------------------------------------------

fig02b <- ggplot() +
  geom_rect(
    data = pieces,
    aes(
      xmin = bar_left + xmin * (bar_span / max_n),
      xmax = bar_left + xmax * (bar_span / max_n),
      ymin = y - bar_h / 2,
      ymax = y + bar_h / 2,
      fill = fill
    ),
    colour = COL_LINE,
    linewidth = 0.2
  ) +
  geom_text(
    data = pieces,
    aes(x = x, y = y, label = label, hjust = hjust),
    size = pt_to_mm(NUM_PT),
    family = "Helvetica",
    colour = COL_INK
  ) +
  geom_text(
    data = tibble(x = bar_left - 0.07, y = stage_y, label = stages$stage_lab),
    aes(x = x, y = y, label = label),
    hjust = 1,
    vjust = 0.5,
    size = pt_to_mm(LAB_PT),
    family = "Helvetica",
    lineheight = 0.95,
    colour = COL_INK
  ) +
  geom_segment(
    aes(
      x = bar_left, xend = bar_left + bar_span,
      y = axis_line_y, yend = axis_line_y
    ),
    colour = COL_LINE,
    linewidth = 0.3
  ) +
  geom_segment(
    data = tibble(x = axis_x),
    aes(x = x, xend = x, y = axis_line_y, yend = axis_line_y - 0.04),
    colour = COL_LINE,
    linewidth = 0.3
  ) +
  geom_text(
    data = tibble(x = axis_x, label = comma(axis_breaks)),
    aes(x = x, label = label),
    y = axis_lab_y,
    vjust = 0,
    size = pt_to_mm(AXIS_PT),
    family = "Helvetica",
    colour = COL_INK
  ) +
  annotate(
    "rect",
    xmin = 0.08, xmax = 0.22,
    ymin = legend_y, ymax = legend_y + 0.12,
    fill = COL_RETAINED, colour = COL_LINE, linewidth = 0.2
  ) +
  annotate(
    "text",
    x = 0.26, y = legend_y + 0.06,
    label = "Retained",
    hjust = 0, vjust = 0.5,
    size = pt_to_mm(LAB_PT),
    family = "Helvetica",
    colour = COL_INK
  ) +
  annotate(
    "rect",
    xmin = 0.26 + legend_size["w", 1] + 0.10,
    xmax = 0.26 + legend_size["w", 1] + 0.24,
    ymin = legend_y, ymax = legend_y + 0.12,
    fill = COL_REMOVED, colour = COL_LINE, linewidth = 0.2
  ) +
  annotate(
    "text",
    x = 0.26 + legend_size["w", 1] + 0.28,
    y = legend_y + 0.06,
    label = "Removed",
    hjust = 0, vjust = 0.5,
    size = pt_to_mm(LAB_PT),
    family = "Helvetica",
    colour = COL_INK
  ) +
  scale_fill_identity() +
  coord_cartesian(
    xlim = c(0, panel_w),
    ylim = c(0, panel_h),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    plot.margin = margin(0, 0, 0, 0),
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = NA)
  )

fig02b

# ---- save -------------------------------------------------------------------

ggsave(
  file.path(out_dir, "fig02b_env_qc_flow.pdf"),
  fig02b,
  width = panel_w,
  height = panel_h,
  units = "in",
  device = grDevices::cairo_pdf,
  family = "Helvetica",
  bg = "white"
)
ggsave(
  file.path(out_dir, "fig02b_env_qc_flow.png"),
  fig02b,
  width = panel_w,
  height = panel_h,
  units = "in",
  dpi = 300,
  bg = "white"
)

message(
  "Wrote figures/fig02b_env_qc_flow.pdf/.png (",
  round(panel_w, 2), " x ", round(panel_h, 2), " in)"
)
