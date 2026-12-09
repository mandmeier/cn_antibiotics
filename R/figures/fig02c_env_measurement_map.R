# Fig. 2C — Geographical distribution of environmental measurements
#
# Choropleth of n measurements per province from supporting/env_records.csv
# (after the QC filters in Fig. 2B). Log colour scale so coastal highs do not
# wash out western lows.
#
# RStudio: WD = cn_antibiotics/; requires R/01 output.
# Geometry: data/raw/cn_shp/cn.shp (deposit shapefile).

library(dplyr)
library(ggplot2)
library(patchwork)
library(readr)
library(sf)
library(scales)

conflicts_prefer(dplyr::filter)

source("R/utils/plot_on_china_map.R")

# ---- paths ------------------------------------------------------------------

out_dir <- "figures"
dir.create(out_dir, showWarnings = FALSE)

env_path <- "data/output/supporting/env_records.csv"
shp_path <- "data/raw/cn_shp/cn.shp"

# ---- coverage counts --------------------------------------------------------

env_records <- read_csv(env_path, show_col_types = FALSE)

coverage <- env_records %>%
  group_by(province) %>%
  summarise(
    n_measurements = n(),
    n_compounds = n_distinct(antibiotic),
    .groups = "drop"
  ) %>%
  arrange(desc(n_measurements))

coverage
coverage %>% arrange(n_measurements) %>% slice_head(n = 5)

# ---- map --------------------------------------------------------------------

fig02c <- plot_on_china_map(
  plot_data = coverage,
  plot_variable = "n_measurements",
  legend_title = "n measurements",
  border_col = "#4A5560",
  color_pallette = "C",
  china_geometry_shapefile_path = shp_path
)

fig02c <- fig02c +
  scale_fill_viridis_c(
    option = "C",
    trans = "log10",
    na.value = "#E5E7EB",
    guide = "none"
  ) +
  coord_sf(xlim = c(73, 135.5), ylim = c(17, 54), expand = FALSE) +
  labs(title = NULL, tag = NULL) +
  theme(
    text = element_text(family = "Helvetica", colour = "#1F2933"),
    legend.position = "none",
    plot.margin = margin(0, 2, 0, 1),
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = NA)
  )

# ggplot's colour bar is a bitmap. Draw the same log scale as rectangles
# so the page stays vector, and keep the tick labels off one another.
n_min <- min(coverage$n_measurements)
n_max <- max(coverage$n_measurements)
n_steps <- 80L
bar_w <- 1.70
bar_x <- 0.02
logs <- seq(log10(n_min), log10(n_max), length.out = n_steps)
legend_rects <- tibble(
  xmin = bar_x + (seq_len(n_steps) - 1) * bar_w / n_steps,
  xmax = bar_x + seq_len(n_steps) * bar_w / n_steps,
  fill = viridisLite::viridis(n_steps, option = "C")
)
breaks <- c(10, 100, 1000)
break_x <- bar_x + (log10(breaks) - log10(n_min)) / (log10(n_max) - log10(n_min)) * bar_w
break_lab <- comma(breaks)

grDevices::cairo_pdf(tempfile(fileext = ".pdf"), width = 3, height = 1, family = "Helvetica")
lab_w <- vapply(break_lab, function(label) {
  grob <- grid::textGrob(
    label,
    gp = grid::gpar(fontsize = 6.5, fontfamily = "Helvetica")
  )
  grid::convertWidth(grid::grobWidth(grob), "in", valueOnly = TRUE)
}, numeric(1))
grDevices::dev.off()
for (i in seq_len(length(breaks) - 1L)) {
  if (break_x[i] + lab_w[i] / 2 + 0.04 > break_x[i + 1] - lab_w[i + 1] / 2) {
    stop("Map legend labels would overlap.")
  }
}

legend_h <- 0.46
fig02c_legend <- ggplot() +
  annotate(
    "text",
    x = bar_x, y = 0.42,
    label = "n measurements",
    hjust = 0, vjust = 1,
    size = 7 * 25.4 / 72,
    family = "Helvetica",
    colour = "#1F2933"
  ) +
  geom_rect(
    data = legend_rects,
    aes(xmin = xmin, xmax = xmax, ymin = 0.18, ymax = 0.27, fill = fill),
    colour = NA
  ) +
  geom_text(
    data = tibble(x = break_x, label = break_lab),
    aes(x = x, label = label),
    y = 0.02,
    vjust = 0,
    size = 6.5 * 25.4 / 72,
    family = "Helvetica",
    colour = "#1F2933"
  ) +
  scale_fill_identity() +
  coord_cartesian(xlim = c(0, 2.85), ylim = c(0, legend_h), expand = FALSE) +
  theme_void() +
  theme(
    plot.margin = margin(0, 0, 0, 0),
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = NA)
  )

# ---- save -------------------------------------------------------------------

fig02c_page <- fig02c / fig02c_legend +
  plot_layout(heights = c(2.36, legend_h))

ggsave(
  file.path(out_dir, "fig02c_env_measurement_map.pdf"),
  fig02c_page,
  width = 2.85,
  height = 2.36 + legend_h,
  units = "in",
  device = grDevices::cairo_pdf,
  family = "Helvetica",
  bg = "white"
)
ggsave(
  file.path(out_dir, "fig02c_env_measurement_map.png"),
  fig02c_page,
  width = 2.85,
  height = 2.36 + legend_h,
  units = "in",
  dpi = 300,
  bg = "white"
)

message("Wrote figures/fig02c_env_measurement_map.pdf/.png")
message(
  "n_measurements range: ",
  min(coverage$n_measurements), "-", max(coverage$n_measurements),
  " | max province: ", coverage$province[[1]]
)
