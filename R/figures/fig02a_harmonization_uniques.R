# Fig. 2A — Unique values before vs after harmonization
#
# Circle area scaled within each column (Before ↔ After).
# Green = environmental; blue = CARSS; purple = yearbook.
#
# RStudio: WD = cn_antibiotics/; run line by line or source this file.
# Requires curated outputs from R/01–R/07 plus raw inputs for "before".

library(dplyr)
library(ggplot2)
library(readr)
library(readxl)
library(stringr)
library(scales)

conflicts_prefer(dplyr::filter)

# ---- colours ----------------------------------------------------------------

COL_ENV <- "#2F6B45"
COL_RES <- "#2F5F7A"
COL_YB <- "#6B4C7A"
COL_INK <- "#1F2933"
COL_MUTED <- "#5A6A76"

out_dir <- "figures"
dir.create(out_dir, showWarnings = FALSE)

# ---- inputs -----------------------------------------------------------------

env_records <- read_csv(
  "data/output/supporting/env_records.csv",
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
carss_raw <- read_csv(
  "data/raw/resistance_data/carss_drug_resistance_full.csv",
  show_col_types = FALSE
)
yearbook_raw <- read_csv(
  "data/raw/yearbook_data/yearbook_data_combined.csv",
  show_col_types = FALSE
)

# ---- reconstruct "before" from raw environmental sources --------------------

zhang_raw <- read_excel(
  "data/raw/environmental_data/Zhang_2022.xls",
  sheet = "Records"
)

zhang_early <- zhang_raw %>%
  transmute(
    antibiotic = ABX_subcat,
    province = as.character(loc_l1),
    sample_type = sem_type,
    mean_concentration = as.numeric(ABX_conc_mean),
    max_concentration = as.numeric(ABX_conc_max),
    reference_number = as.character(pub_id),
    concentration_unit = "ng/g"
  ) %>%
  mutate(
    concentration_unit = case_when(
      reference_number == "223" ~ "mg/kg dw",
      reference_number == "113" ~ "µg/kg dw",
      TRUE ~ concentration_unit
    )
  )

supp_early <- read_csv(
  "data/raw/environmental_data/China_Environmental_Supplemental.csv",
  show_col_types = FALSE
) %>%
  transmute(
    antibiotic,
    province = as.character(province),
    sample_type,
    mean_concentration = as.numeric(mean_concentration),
    max_concentration = as.numeric(max_concentration),
    reference_number = as.character(reference_number),
    concentration_unit
  )

before_env <- bind_rows(zhang_early, supp_early) %>%
  filter(!is.na(mean_concentration) | !is.na(max_concentration)) %>%
  filter(!is.na(antibiotic), str_squish(antibiotic) != "") %>%
  mutate(
    antibiotic = str_squish(antibiotic),
    sample_type = str_squish(as.character(sample_type)),
    province = str_squish(province),
    province = if_else(province == "", NA_character_, province)
  )

carss_prov_before <- carss_raw %>% distinct(province) %>% pull(province)
carss_abx_before <- carss_raw %>%
  filter(province != "National") %>%
  distinct(antibiotic) %>%
  mutate(
    antibiotic = if_else(antibiotic == "Polymixin B", "Polymyxin B", antibiotic)
  ) %>%
  pull(antibiotic)

# ---- unique-value counts ----------------------------------------------------

n_env_abx_b <- n_distinct(before_env$antibiotic)
n_env_abx_a <- n_distinct(env_records$antibiotic)
n_env_matrix_b <- n_distinct(before_env$sample_type)
n_env_matrix_a <- n_distinct(env_records$matrix)
n_env_unit_b <- n_distinct(before_env$concentration_unit)
n_env_unit_a <- n_distinct(env_records$concentration_unit)
n_env_prov_b <- n_distinct(before_env$province)
n_env_prov_a <- n_distinct(env_records$province)

n_carss_abx_b <- length(carss_abx_before)
n_carss_abx_a <- n_distinct(resistance$antibiotic)
n_carss_prov_b <- length(carss_prov_before) # includes National
n_carss_prov_a <- n_distinct(resistance$province)

n_yb_prov_b <- n_distinct(yearbook_raw$province)
n_yb_prov_a <- n_distinct(yearbook$province)

panel_data <- tibble(
  domain = c(rep("env", 8), rep("CARSS", 4), rep("Yearbook", 2)),
  variable = c(
    "antibiotic", "antibiotic",
    "matrix", "matrix",
    "concentration_unit", "concentration_unit",
    "province", "province",
    "antibiotic", "antibiotic",
    "province", "province",
    "province", "province"
  ),
  stage = rep(c("Before", "After"), 7),
  n = c(
    n_env_abx_b, n_env_abx_a,
    n_env_matrix_b, n_env_matrix_a,
    n_env_unit_b, n_env_unit_a,
    n_env_prov_b, n_env_prov_a,
    n_carss_abx_b, n_carss_abx_a,
    n_carss_prov_b, n_carss_prov_a,
    n_yb_prov_b, n_yb_prov_a
  )
) %>%
  mutate(
    domain = factor(domain, levels = c("env", "CARSS", "Yearbook")),
    stage = factor(stage, levels = c("After", "Before")),
    col = factor(
      case_when(
        domain == "env" & variable == "antibiotic" ~ "1",
        domain == "env" & variable == "matrix" ~ "2",
        domain == "env" & variable == "concentration_unit" ~ "3",
        domain == "env" & variable == "province" ~ "4",
        domain == "CARSS" & variable == "antibiotic" ~ "5",
        domain == "CARSS" & variable == "province" ~ "6",
        domain == "Yearbook" & variable == "province" ~ "7"
      ),
      levels = as.character(1:7)
    ),
    circle_col = case_when(
      domain == "env" ~ COL_ENV,
      domain == "CARSS" ~ COL_RES,
      domain == "Yearbook" ~ COL_YB
    ),
    circle_fill = alpha(circle_col, 0.35)
  ) %>%
  group_by(col) %>%
  mutate(pt_size = 5 + 22 * (n / max(n))) %>%
  ungroup()

# x and y are inches. fig02.R draws this panel panel_w inches wide,
# so a count stays inside its circle instead of scaling apart from the type.
pt_to_mm <- function(pt) pt * 25.4 / 72

text_size <- function(labels, pt, face = "plain") {
  size_pt <- pt
  vapply(labels, function(label) {
    grob <- grid::textGrob(
      label,
      gp = grid::gpar(
        fontsize = size_pt,
        fontfamily = "Helvetica",
        fontface = face,
        lineheight = 0.95
      )
    )
    c(
      w = grid::convertWidth(grid::grobWidth(grob), "in", valueOnly = TRUE),
      h = grid::convertHeight(grid::grobHeight(grob), "in", valueOnly = TRUE)
    )
  }, numeric(2), USE.NAMES = TRUE)
}

TAG_PT <- 8
TITLE_PT <- 7
HEADER_PT <- 7
NUM_PT <- 7
STAGE_PT <- 7
DOMAIN_PT <- 7

panel_w <- 18.3 / 2.54

grDevices::cairo_pdf(tempfile(fileext = ".pdf"), width = 5, height = 2, family = "Helvetica")

stage_size <- text_size(c("Before", "After"), STAGE_PT, "bold")
stage_w <- max(stage_size["w", ])

left <- 0.05 + stage_w + 0.10
right_pad <- 0.05
pitch <- (panel_w - left - right_pad) / 7
x_cols <- left + (seq_len(7) - 0.5) * pitch

header_txt <- c(
  "antibiotic", "matrix", "concentration_unit", "province",
  "antibiotic", "province", "province"
)
header_w <- text_size(header_txt, HEADER_PT, "bold")["w", ]
header_txt <- ifelse(
  header_w > pitch - 0.06,
  gsub("_", "\n", header_txt, fixed = TRUE),
  header_txt
)
header_size <- text_size(header_txt, HEADER_PT, "bold")

# Diameter follows the share of the larger count in that column.
# Cap it so neighbouring circles stay apart, and floor it so the
# number sits inside the stroke.
d_max <- pitch - 0.08
d_min <- 0.24
panel_data <- panel_data %>%
  group_by(col) %>%
  mutate(d_in = d_min + (d_max - d_min) * (n / max(n))) %>%
  ungroup()
num_size <- text_size(comma(panel_data$n), NUM_PT, "bold")
panel_data <- panel_data %>%
  mutate(
    num_w = num_size["w", ],
    num_h = num_size["h", ],
    d_in = pmax(d_in, num_w + 0.07, num_h + 0.06)
  )

if (any(panel_data$d_in > pitch - 0.04)) {
  stop("A count is wider than its column. Reduce NUM_PT.")
}

r_before <- panel_data$d_in[panel_data$stage == "Before"] / 2
r_after <- panel_data$d_in[panel_data$stage == "After"] / 2
for (i in seq_len(6)) {
  if (x_cols[i + 1] - x_cols[i] < r_before[i] + r_before[i + 1] + 0.03) {
    stop("Before circles in neighbouring columns would touch.")
  }
  if (x_cols[i + 1] - x_cols[i] < r_after[i] + r_after[i + 1] + 0.03) {
    stop("After circles in neighbouring columns would touch.")
  }
}

domain_size <- text_size(
  c("Environmental", "CARSS", "Yearbook"), DOMAIN_PT, "bold"
)
header_h <- max(header_size["h", ])

y_domain <- 0.08
y_after <- y_domain + max(domain_size["h", ]) + 0.14 + max(r_after)
y_before <- y_after + max(r_after) + 0.10 + max(r_before)
y_header <- y_before + max(r_before) + 0.10
# The panel letter and title are drawn by fig02.R, on one baseline.
panel_h <- y_header + header_h + 0.06

if (y_domain + max(domain_size["h", ]) > y_after - max(r_after) - 0.03) {
  stop("Domain labels would meet the lower circles.")
}
if (y_header < y_before + max(r_before) + 0.03) {
  stop("Column headers would meet the upper circles.")
}
circle_left <- x_cols[1] - max(r_before[1], r_after[1])
if (0.05 + stage_w + 0.04 > circle_left) {
  stop("Before/After labels would meet the first circles.")
}
for (i in seq_len(6)) {
  right_i <- x_cols[i] + header_size["w", i] / 2
  left_j <- x_cols[i + 1] - header_size["w", i + 1] / 2
  if (right_i + 0.03 > left_j) {
    stop("Column headers would overlap.")
  }
}
grDevices::dev.off()

xs <- tibble(
  col = factor(as.character(1:7), levels = as.character(1:7)),
  x = x_cols
)
panel_data <- panel_data %>%
  left_join(xs, by = "col") %>%
  mutate(y = if_else(stage == "Before", y_before, y_after))

header_labs <- tibble(
  x = x_cols,
  y = y_header,
  label = header_txt
)
domain_labs <- tibble(
  x = c(mean(x_cols[1:4]), mean(x_cols[5:6]), x_cols[7]),
  y = y_domain,
  label = c("Environmental", "CARSS", "Yearbook"),
  colour = c(COL_ENV, COL_RES, COL_YB)
)
dividers <- tibble(x = (x_cols[c(4, 6)] + x_cols[c(5, 7)]) / 2)

# ---- plot -------------------------------------------------------------------

fig02a <- ggplot(panel_data) +
  geom_segment(
    data = dividers,
    aes(x = x, xend = x),
    y = y_after - max(r_after),
    yend = y_before + max(r_before),
    colour = COL_MUTED,
    linewidth = 0.3,
    linetype = "dashed"
  ) +
  geom_point(
    aes(x = x, y = y, size = d_in * 25.4, colour = circle_col, fill = circle_fill),
    shape = 21,
    stroke = 0.25
  ) +
  geom_text(
    aes(x = x, y = y, label = comma(n)),
    size = pt_to_mm(NUM_PT),
    fontface = "bold",
    family = "Helvetica",
    colour = COL_INK
  ) +
  geom_text(
    data = header_labs,
    aes(x = x, y = y, label = label),
    vjust = 0,
    size = pt_to_mm(HEADER_PT),
    fontface = "bold",
    family = "Helvetica",
    lineheight = 0.95,
    colour = COL_INK
  ) +
  geom_text(
    data = domain_labs,
    aes(x = x, y = y, label = label, colour = colour),
    vjust = 0,
    size = pt_to_mm(DOMAIN_PT),
    fontface = "bold",
    family = "Helvetica"
  ) +
  geom_text(
    data = tibble(y = c(y_before, y_after), label = c("Before", "After")),
    aes(y = y, label = label),
    x = 0.05,
    hjust = 0,
    vjust = 0.5,
    size = pt_to_mm(STAGE_PT),
    fontface = "bold",
    family = "Helvetica",
    colour = COL_INK
  ) +
  scale_colour_identity() +
  scale_fill_identity() +
  scale_size_identity() +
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

fig02a

# ---- save -------------------------------------------------------------------

ggsave(
  file.path(out_dir, "fig02a_harmonization_uniques.pdf"),
  fig02a,
  width = panel_w,
  height = panel_h,
  units = "in",
  device = grDevices::cairo_pdf,
  family = "Helvetica",
  bg = "white"
)
ggsave(
  file.path(out_dir, "fig02a_harmonization_uniques.png"),
  fig02a,
  width = panel_w,
  height = panel_h,
  units = "in",
  dpi = 300,
  bg = "white"
)

message(
  "Wrote figures/fig02a_harmonization_uniques.pdf/.png (",
  round(panel_w, 2), " x ", round(panel_h, 2), " in)"
)
message(
  "env: abx ", n_env_abx_b, "→", n_env_abx_a,
  " | matrix ", n_env_matrix_b, "→", n_env_matrix_a,
  " | unit ", n_env_unit_b, "→", n_env_unit_a,
  " | province ", n_env_prov_b, "→", n_env_prov_a
)
message(
  "CARSS: abx ", n_carss_abx_b, "→", n_carss_abx_a,
  " | province ", n_carss_prov_b, "→", n_carss_prov_a
)
message("Yearbook: province ", n_yb_prov_b, "→", n_yb_prov_a)
