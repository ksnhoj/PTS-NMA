suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(ggplot2)
  library(stringr)
  library(tibble)
  library(scales)
  library(patchwork)
  library(grid)
  library(tidyr)
})

base_dir <- "."
input_xlsx <- file.path(base_dir, "canonical_estimates.xlsx")

output_dir <- file.path("figure3")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

out_pdf  <- file.path(output_dir, "Figure3_DesignStratifiedForest_v3.pdf")
out_png  <- file.path(output_dir, "Figure3_DesignStratifiedForest_v3.png")
out_tiff <- file.path(output_dir, "Figure3_DesignStratifiedForest_v3.tiff")

clean_names_simple <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}

read_single_sheet <- function(path) {
  sheets <- excel_sheets(path)
  preferred <- c("canonical_estimates", "Template", "template", "Sheet1", "sheet1")
  sheet_use <- preferred[preferred %in% sheets][1]
  if (is.na(sheet_use) || length(sheet_use) == 0) sheet_use <- sheets[1]
  read_xlsx(path, sheet = sheet_use)
}

standardize_columns <- function(df) {
  names(df) <- clean_names_simple(names(df))
  if (!"or" %in% names(df) && "estimate" %in% names(df)) df$or <- df$estimate
  if (!"lo" %in% names(df) && "ci_lo" %in% names(df)) df$lo <- df$ci_lo
  if (!"hi" %in% names(df) && "ci_hi" %in% names(df)) df$hi <- df$ci_hi
  if (!"k_studies" %in% names(df) && "n_studies" %in% names(df)) df$k_studies <- df$n_studies
  df
}

fmt_num <- function(x, digits = 2) {
  ifelse(is.na(x), "NA", formatC(x, format = "f", digits = digits))
}

outcome_levels <- c("early", "late", "mort")
outcome_labels <- c(
  early = "Early seizure",
  late  = "Late seizure",
  mort  = "Mortality"
)
comparison_levels <- c("LEV vs PHT", "LEV vs NoTx", "PHT vs NoTx")
design_levels <- c("Randomized", "Observational")

raw <- read_single_sheet(input_xlsx) |> standardize_columns()

required_cols <- c("outcome", "spec", "role", "comparison", "or", "lo", "hi")
missing_cols <- setdiff(required_cols, names(raw))
if (length(missing_cols) > 0) {
  stop(
    "Missing required columns in canonical_estimates.xlsx: ",
    paste(missing_cols, collapse = ", ")
  )
}

dat <- raw %>%
  mutate(
    outcome = tolower(as.character(outcome)),
    spec = tolower(as.character(spec)),
    role = tolower(as.character(role)),
    comparison = as.character(comparison)
  ) %>%
  filter(
    role == "primary_stratum",
    outcome %in% outcome_levels,
    str_detect(spec, "^p1|^p2"),
    comparison %in% comparison_levels
  ) %>%
  mutate(
    design = if_else(str_detect(spec, "^p1"), "Randomized", "Observational"),
    outcome_label = recode(outcome, !!!outcome_labels),
    comparison = factor(comparison, levels = comparison_levels),
    design = factor(design, levels = design_levels),
    outcome = factor(outcome, levels = outcome_levels),
    comp_order = as.integer(comparison),
    design_order = as.integer(design),
    outcome_order = as.integer(outcome),
    or = as.numeric(or),
    lo = as.numeric(lo),
    hi = as.numeric(hi),
    k_studies = as.numeric(k_studies)
  ) %>%
  arrange(outcome_order, design_order, comp_order)

if (nrow(dat) != 18) {
  warning("Expected 18 primary-stratum rows for Figure 3, got ", nrow(dat),
          ". Check the workbook / filters.")
}

qc_block <- dat %>%
  group_by(outcome, design) %>%
  summarise(n = n(), k_unique = n_distinct(k_studies), .groups = "drop")
if (any(qc_block$n != 3)) {
  warning("One or more outcome/design blocks do not contain exactly 3 contrasts.")
}

dat <- dat %>%
  mutate(
    x_or = log10(or),
    x_lo = log10(lo),
    x_hi = log10(hi)
  )

x_min_data <- min(dat$x_lo, na.rm = TRUE)
x_max_data <- max(dat$x_hi, na.rm = TRUE)

x_comp      <- x_min_data - 1.55
x_effect    <- x_min_data - 0.55
x_left_lim  <- x_comp - 0.25
x_right_lim <- x_max_data + 0.25

comparison_header_x <- x_comp
effect_header_x <- x_effect

build_panel <- function(outcome_key, panel_letter, show_x_axis = FALSE, show_headers = FALSE) {
  panel_data <- dat %>%
    filter(as.character(outcome) == outcome_key) %>%
    arrange(design_order, comp_order) %>%
    group_by(design) %>%
    mutate(row_in_group = row_number()) %>%
    ungroup() %>%
    mutate(
      y = case_when(
        design == "Randomized"    ~ 5.4 - (row_in_group - 1) * 0.65,
        design == "Observational" ~ 2.3 - (row_in_group - 1) * 0.65,
        TRUE ~ NA_real_
      ),
      design = factor(design, levels = design_levels)
    )

  group_headings <- panel_data %>%
    group_by(design) %>%
    summarise(
      k_group = first(na.omit(k_studies)),
      .groups = "drop"
    ) %>%
    mutate(
      label = paste0(as.character(design), " (k = ", k_group, " studies)"),
      y = if_else(as.character(design) == "Randomized", 5.95, 2.85),
      x = x_comp
    )

  line_y <- 3.75
  header_y <- 0.15

  p <- ggplot() +
    geom_vline(
      xintercept = log10(1),
      linewidth = 0.45,
      linetype = "dashed",
      colour = "black"
    ) +
    geom_hline(yintercept = line_y, linewidth = 0.30, color = "grey88") +
    annotate(
      "text",
      x = -Inf, y = Inf, label = panel_letter,
      hjust = -0.15, vjust = 1.15,
      fontface = "bold", size = 3.8
    ) +
    geom_segment(
      data = panel_data,
      aes(x = x_lo, xend = x_hi, y = y, yend = y, color = design),
      linewidth = 0.6,
      lineend = "round"
    ) +
    geom_point(
      data = panel_data,
      aes(x = x_or, y = y, color = design, shape = design),
      size = 2.8,
      stroke = 0.35
    ) +
    geom_text(
      data = panel_data,
      aes(x = x_comp, y = y, label = as.character(comparison)),
      hjust = 0, size = 2.95
    ) +
    geom_text(
      data = panel_data,
      aes(
        x = x_effect,
        y = y,
        label = paste0(fmt_num(or, 2), "\n(", fmt_num(lo, 2), "–", fmt_num(hi, 2), ")")
      ),
      hjust = 0, size = 2.8, lineheight = 0.92
    ) +
    geom_text(
      data = group_headings,
      aes(x = x, y = y, label = label),
      hjust = 0, fontface = "bold", size = 3.0
    )

  if (show_headers) {
    p <- p +
      annotate("text", x = comparison_header_x, y = header_y, label = "Comparison",
               hjust = 0, fontface = "bold", size = 3.1) +
      annotate("text", x = effect_header_x, y = header_y, label = "OR (95% CI)",
               hjust = 0, fontface = "bold", size = 3.1)
  }

  p <- p +
    annotate("text", x = log10(0.1), y = -0.34, label = "Favours LEV",
             hjust = 0, vjust = 1.2, size = 2.95) +
    annotate("text", x = log10(5), y = -0.34, label = "Favours comparator",
             hjust = 1, vjust = 1.2, size = 2.95) +
    scale_color_manual(
      values = c("Randomized" = "black", "Observational" = "grey25"),
      guide = "none"
    ) +
    scale_shape_manual(
      values = c("Randomized" = 15, "Observational" = 16),
      guide = "none"
    ) +
    scale_x_continuous(
      limits = c(x_left_lim, x_right_lim),
      breaks = log10(c(0.1, 0.2, 0.5, 1, 2, 5, 10)),
      labels = c("0.1", "0.2", "0.5", "1", "2", "5", "10"),
      expand = expansion(mult = c(0.02, 0.03))
    ) +
    scale_y_reverse(
      breaks = NULL,
      limits = c(6.95, -0.5),
      expand = expansion(mult = c(0, 0))
    ) +
    coord_cartesian(clip = "off") +
    theme_minimal(base_size = 9) +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_line(color = "grey92", linewidth = 0.22),
      axis.title = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      plot.margin = margin(3, 6, 3, 6),
      axis.text.x = if (show_x_axis) element_text(size = 8.2) else element_blank(),
      axis.ticks.x = if (show_x_axis) element_line(color = "grey50", linewidth = 0.22) else element_blank()
    )

  if (!show_x_axis) {
    p <- p + theme(
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank()
    )
  }

  p
}

p_early <- build_panel("early", "A", show_x_axis = FALSE, show_headers = TRUE)
p_late  <- build_panel("late",  "B", show_x_axis = FALSE, show_headers = FALSE)
p_mort  <- build_panel("mort",  "C", show_x_axis = TRUE,  show_headers = FALSE)

fig3 <- p_early / p_late / p_mort + plot_layout(heights = c(1, 1, 1))

ggsave(out_pdf, fig3, width = 11.0, height = 8.4, units = "in", device = cairo_pdf)
ggsave(out_png, fig3, width = 11.0, height = 8.4, units = "in", dpi = 300)
ggsave(out_tiff, fig3, width = 11.0, height = 8.4, units = "in", dpi = 900, compression = "lzw")

message("Saved Figure 3 files to: ", output_dir)
print(fig3)
