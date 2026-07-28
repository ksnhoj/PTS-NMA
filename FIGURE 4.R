suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(ggplot2)
  library(stringr)
  library(scales)
  library(tibble)
})

# ---- Paths -----------------------------------------------------------------
input_xlsx <- file.path("data", "canonical_estimates.xlsx")

output_dir <- "figure4"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

out_tiff <- file.path(output_dir, "Figure4_CI_vs_PI_journalwidth.tiff")
out_png  <- file.path(output_dir, "Figure4_CI_vs_PI_journalwidth.png")
out_pdf  <- file.path(output_dir, "Figure4_CI_vs_PI_journalwidth.pdf")

# ---- Helpers ----------------------------------------------------------------
clean_names_simple <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}

standardize_columns <- function(df) {
  names(df) <- clean_names_simple(names(df))

  if (!"or" %in% names(df) && "estimate" %in% names(df)) df$or <- df$estimate
  if (!"ci_lo" %in% names(df) && "lo" %in% names(df)) df$ci_lo <- df$lo
  if (!"ci_hi" %in% names(df) && "hi" %in% names(df)) df$ci_hi <- df$hi
  if (!"pi_lo" %in% names(df) && "pi_lower" %in% names(df)) df$pi_lo <- df$pi_lower
  if (!"pi_hi" %in% names(df) && "pi_upper" %in% names(df)) df$pi_hi <- df$pi_upper
  if (!"tau2" %in% names(df) && "tau_sq" %in% names(df)) df$tau2 <- df$tau_sq
  if (!"i2" %in% names(df) && "i_2" %in% names(df)) df$i2 <- df$i_2
  if (!"k_studies" %in% names(df) && "k" %in% names(df)) df$k_studies <- df$k

  df
}

fmt_num <- function(x, digits = 2) {
  ifelse(is.na(x), "NA", formatC(x, format = "f", digits = digits))
}

# ---- Read and standardize ---------------------------------------------------
raw <- read_xlsx(input_xlsx)
raw <- standardize_columns(raw)

required_cols <- c("outcome", "spec", "role", "comparison", "or", "ci_lo", "ci_hi")
missing_cols <- setdiff(required_cols, names(raw))
if (length(missing_cols) > 0) {
  stop(
    "Missing required columns in canonical_estimates sheet: ",
    paste(missing_cols, collapse = ", ")
  )
}

raw <- raw %>%
  mutate(
    outcome = tolower(as.character(outcome)),
    spec = tolower(as.character(spec)),
    role = tolower(as.character(role)),
    comparison = as.character(comparison)
  )

primary <- raw %>%
  filter(role == "primary_stratum", str_detect(spec, "^p1|^p2")) %>%
  select(any_of(c(
    "outcome", "spec", "comparison", "treat1", "treat2", "is_vs_reference",
    "or", "ci_lo", "ci_hi", "p_value", "tau2", "i2", "k_studies", "n_treatments"
  ))) %>%
  distinct()

companion <- raw %>%
  filter(role == "companion_pi", str_detect(spec, "^p1|^p2")) %>%
  select(any_of(c(
    "outcome", "spec", "comparison", "treat1", "treat2", "is_vs_reference",
    "or", "ci_lo", "ci_hi", "pi_lo", "pi_hi", "p_value", "tau2", "i2",
    "k_studies", "n_treatments"
  ))) %>%
  distinct()

plot_df <- inner_join(
  primary,
  companion,
  by = c("outcome", "spec", "comparison"),
  suffix = c("_ci", "_pi")
) %>%
  mutate(
    design = case_when(
      str_detect(spec, "^p1") ~ "Randomized",
      str_detect(spec, "^p2") ~ "Observational",
      TRUE ~ spec
    ),
    outcome_label = recode(
      outcome,
      "early" = "Early seizure",
      "late"  = "Late seizure",
      "mort"  = "Mortality",
      .default = str_to_sentence(outcome)
    ),
    comparison_order = case_when(
      comparison == "LEV vs NoTx" ~ 1L,
      comparison == "LEV vs PHT"  ~ 2L,
      comparison == "NoTx vs PHT"  ~ 3L,
      TRUE ~ 99L
    ),
    design_order = case_when(
      design == "Randomized" ~ 1L,
      design == "Observational" ~ 2L,
      TRUE ~ 99L
    ),
    outcome_order = case_when(
      outcome == "early" ~ 1L,
      outcome == "late"  ~ 2L,
      outcome == "mort"  ~ 3L,
      TRUE ~ 99L
    ),
    comparison_label = comparison,
    effect_label = paste0(
      fmt_num(or_ci, 2),
      " (",
      fmt_num(ci_lo_ci, 2),
      "–",
      fmt_num(ci_hi_ci, 2),
      ")"
    ),
    pi_label = paste0(
      fmt_num(pi_lo, 2),
      "–",
      fmt_num(pi_hi, 2)
    )
  ) %>%
  arrange(outcome_order, design_order, comparison_order)

if (nrow(plot_df) != 18) {
  warning(
    "Expected 18 joined primary/companion rows, got ", nrow(plot_df),
    ". Check the workbook sheet and join keys."
  )
}

outcomes <- plot_df %>%
  distinct(outcome_label, outcome_order) %>%
  arrange(outcome_order) %>%
  pull(outcome_label)

designs <- c("Randomized", "Observational")

plot_rows <- list()
y_cursor <- 0L

for (o in outcomes) {
  o_block <- plot_df %>% filter(outcome_label == o) %>% arrange(design_order, comparison_order)

  for (d in designs) {
    block <- o_block %>% filter(design == d) %>% arrange(comparison_order)
    if (nrow(block) == 0) next
    for (i in seq_len(nrow(block))) {
      y_cursor <- y_cursor + 1L
      plot_rows[[length(plot_rows) + 1L]] <- block[i, ] %>%
        mutate(
          y = y_cursor,
          is_spacer = FALSE
        )
    }
  }

  if (o != tail(outcomes, 1)) {
    y_cursor <- y_cursor + 1L
    plot_rows[[length(plot_rows) + 1L]] <- tibble(
      outcome_order = NA_integer_,
      design_order = NA_integer_,
      y = y_cursor,
      is_spacer = TRUE,
      outcome_label = "",
      design = "",
      comparison_label = "",
      show_outcome = "",
      show_design = "",
      show_comparison = "",
      show_effect = "",
      show_pi = "",
      or_ci = NA_real_,
      ci_lo_ci = NA_real_,
      ci_hi_ci = NA_real_,
      pi_lo = NA_real_,
      pi_hi = NA_real_,
      x_or = NA_real_,
      x_ci_lo = NA_real_,
      x_ci_hi = NA_real_,
      x_pi_lo = NA_real_,
      x_pi_hi = NA_real_,
      colour_group = NA_character_
    )
  }
}

plot_rows <- bind_rows(plot_rows) %>%
  mutate(
    colour_group = if_else(design == "Randomized", "Randomized", "Observational"),
    x_or    = log10(or_ci),
    x_ci_lo = log10(ci_lo_ci),
    x_ci_hi = log10(ci_hi_ci),
    x_pi_lo = log10(pi_lo),
    x_pi_hi = log10(pi_hi),
    show_outcome = if_else(!is_spacer & !duplicated(outcome_label), outcome_label, ""),
    show_design = if_else(!is_spacer & !duplicated(interaction(outcome_label, design, drop = TRUE)), design, ""),
    show_comparison = if_else(!is_spacer, comparison_label, ""),
    show_effect = if_else(!is_spacer, effect_label, ""),
    show_pi = if_else(!is_spacer, pi_label, "")
  )

data_rows <- plot_rows %>% filter(!is_spacer)

x_min_data <- min(c(data_rows$x_pi_lo, data_rows$x_ci_lo, data_rows$x_or), na.rm = TRUE)
x_max_data <- max(c(data_rows$x_pi_hi, data_rows$x_ci_hi, data_rows$x_or), na.rm = TRUE)

x_outcome    <- x_min_data - 2.20
x_design     <- x_min_data - 1.45
x_comparison <- x_min_data - 0.55
x_effect     <- x_max_data + 0.45
x_pi         <- x_max_data + 1.55

x_left_lim  <- x_outcome - 0.30
x_right_lim <- x_pi + 0.40

header_y <- 0.15

legend_y1 <- max(plot_rows$y, na.rm = TRUE) + 1.10
legend_y2 <- legend_y1 + 0.42
legend_y3 <- legend_y2 + 0.42
legend_x  <- x_outcome
legend_x2 <- x_outcome + 0.75

p <- ggplot() +
  geom_segment(
    data = data_rows,
    aes(x = x_pi_lo, xend = x_pi_hi, y = y, yend = y),
    linewidth = 0.45,
    color = "grey70",
    lineend = "round"
  ) +
  geom_segment(
    data = data_rows,
    aes(x = x_ci_lo, xend = x_ci_hi, y = y, yend = y, color = colour_group),
    linewidth = 0.9,
    lineend = "round"
  ) +
  geom_point(
    data = data_rows,
    aes(x = x_or, y = y, color = colour_group),
    size = 1.8
  ) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4, color = "grey35") +
  geom_text(
    data = plot_rows,
    aes(x = x_outcome, y = y, label = show_outcome),
    hjust = 0, fontface = "bold", size = 3.0
  ) +
  geom_text(
    data = plot_rows,
    aes(x = x_design, y = y, label = show_design),
    hjust = 0, fontface = "plain", size = 2.95
  ) +
  geom_text(
    data = plot_rows,
    aes(x = x_comparison, y = y, label = show_comparison),
    hjust = 0, size = 2.95
  ) +
  geom_text(
    data = plot_rows,
    aes(x = x_effect, y = y, label = show_effect),
    hjust = 0, size = 2.85
  ) +
  geom_text(
    data = plot_rows,
    aes(x = x_pi, y = y, label = show_pi),
    hjust = 0, size = 2.85
  ) +
  geom_hline(
    data = plot_rows %>% filter(is_spacer),
    aes(yintercept = y),
    linewidth = 0.30,
    color = "grey88"
  ) +
  annotate("text", x = x_outcome, y = header_y, label = "Outcome",
           hjust = 0, fontface = "bold", size = 3.2) +
  annotate("text", x = x_design, y = header_y, label = "Design",
           hjust = 0, fontface = "bold", size = 3.2) +
  annotate("text", x = x_comparison, y = header_y, label = "Comparison",
           hjust = 0, fontface = "bold", size = 3.2) +
  annotate("text", x = x_effect, y = header_y, label = "OR (95% CI)",
           hjust = 0, fontface = "bold", size = 3.2) +
  annotate("text", x = x_pi, y = header_y, label = "95% PI",
           hjust = 0, fontface = "bold", size = 3.2) +
  annotate("point", x = legend_x, y = legend_y1, shape = 16, size = 1.8, color = "black") +
  annotate("text", x = legend_x2, y = legend_y1, label = "Odds ratio",
           hjust = 0, size = 2.7) +
  annotate("segment", x = legend_x, xend = legend_x + 0.55, y = legend_y2, yend = legend_y2,
           linewidth = 0.9, color = "black") +
  annotate("text", x = legend_x2, y = legend_y2, label = "95% confidence interval",
           hjust = 0, size = 2.7) +
  annotate("segment", x = legend_x, xend = legend_x + 0.55, y = legend_y3, yend = legend_y3,
           linewidth = 0.45, color = "grey70") +
  annotate("text", x = legend_x2, y = legend_y3, label = "95% prediction interval",
           hjust = 0, size = 2.7) +
  scale_color_manual(
    values = c("Randomized" = "black", "Observational" = "grey25"),
    guide = "none"
  ) +
  scale_x_continuous(
    limits = c(x_left_lim, x_right_lim),
    breaks = log10(c(0.25, 0.5, 1, 2, 4, 8)),
    labels = c("0.25", "0.5", "1", "2", "4", "8"),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_y_reverse(
    breaks = NULL,
    expand = expansion(mult = c(0.14, 0.18))
  ) +
  labs(
    title = "Figure 4. Confidence intervals versus prediction intervals for primary network estimates",
    subtitle = "Compact journal-width version. Rows are grouped by outcome and study-design stratum; confidence intervals come from the Mantel–Haenszel common-effect model, and prediction intervals from the corresponding random-effects model.",
    x = "Odds ratio (log scale)",
    y = NULL
  ) +
  coord_cartesian(clip = "off") +
  theme_minimal(base_size = 9) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(color = "grey92", linewidth = 0.25),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.title.y = element_blank(),
    plot.title = element_text(face = "bold", size = 12, margin = margin(b = 5)),
    plot.subtitle = element_text(size = 9, color = "grey25", margin = margin(b = 10)),
    axis.title.x = element_text(face = "plain", size = 9, margin = margin(t = 7)),
    plot.margin = margin(14, 16, 12, 16),
    legend.position = "none"
  )

ggsave(out_tiff, p, width = 11.5, height = 7.8, units = "in", dpi = 900, compression = "lzw")
ggsave(out_png,  p, width = 11.5, height = 7.8, units = "in", dpi = 300)
ggsave(out_pdf,  p, width = 11.5, height = 7.8, units = "in", device = cairo_pdf)

message("Saved Figure 4 files to: ", output_dir)
print(p)
