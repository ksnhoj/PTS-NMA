# Supplementary Figures S1 and S2
# LEV vs PHT post-traumatic seizure prophylaxis NMA
#
# S-Fig 1: Sensitivity and subgroup network estimates versus the primary
#          design-stratified estimates.
# S-Fig 2: Leave-one-out influence for the exploratory pooled (P3) network.
#
# ASCII only.

suppressPackageStartupMessages({
  pkgs <- c("readxl", "dplyr", "tidyr", "ggplot2", "forcats", "scales", "stringr")
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) install.packages(missing)
  invisible(lapply(pkgs, library, character.only = TRUE))
})

# Project root: run from the repository root.
BASE <- "."
XLSX <- file.path(BASE, "PTS_NMA_results_v1.5.xlsx")
OUTDIR <- file.path(BASE, "figures")
if (!dir.exists(OUTDIR)) dir.create(OUTDIR, recursive = TRUE)
stopifnot(file.exists(XLSX))

DPI <- 600

spec_labels <- c(
  "P1_randomised_only"                 = "Randomised only - P1 (primary)",
  "P2_nonrandomised_only"              = "Non-randomised only - P2 (primary)",
  "P3_pooled_EXPLORATORY_do_not_quote"  = "Pooled network - P3 (exploratory)",
  "S1_adult_only"                      = "Pooled network - S1 adults only",
  "S7_Bahey_as_published"              = "Pooled network - S7 Bahey as published",
  "T4_Clinical"                        = "Pooled network - T4 clinical ascertainment",
  "T4_EEG-based"                       = "Pooled network - T4 EEG-based ascertainment"
)

spec_order <- unname(spec_labels)

outcome_labels <- c(
  early = "Early seizure",
  late  = "Late seizure",
  mort  = "Mortality"
)

model_labels <- c(
  common_MH = "Mantel-Haenszel (common effect)",
  random_IV = "Random effects (inverse variance)"
)

model_cols <- c(
  "Mantel-Haenszel (common effect)"   = "#1B4965",
  "Random effects (inverse variance)" = "#C1666B"
)

theme_supp <- theme_bw(base_size = 10) +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(linewidth = 0.25, colour = "grey90"),
    strip.background   = element_rect(fill = "grey94", colour = "grey70"),
    strip.text         = element_text(face = "bold", size = 9),
    legend.position    = "bottom",
    legend.title       = element_blank(),
    plot.caption       = element_text(hjust = 0, size = 7.5, colour = "grey30"),
    plot.title         = element_text(face = "bold", size = 11),
    axis.title.y       = element_blank()
  )

# =============================================================================
# S-FIG 1: Sensitivity and subgroup estimates against the primary strata
# =============================================================================

est <- read_excel(XLSX, sheet = "canonical_estimates") %>%
  mutate(across(c(OR, lo, hi, k_studies), as.numeric)) %>%
  filter(!is.na(OR), !is.na(comparison)) %>%
  filter(spec %in% c("P1_randomised", "P2_nonrandomised", "P3_pooled",
                     "S_sensitivity", "T4_subgroup")) %>%
  mutate(
    spec_lab = factor(spec_labels[analysis], levels = rev(spec_order)),
    outcome  = factor(outcome_labels[outcome], levels = unname(outcome_labels)),
    model    = factor(model_labels[model], levels = unname(model_labels)),
    comparison = factor(comparison,
                        levels = c("LEV vs NoTx", "LEV vs PHT", "NoTx vs PHT"))
  ) %>%
  filter(!is.na(spec_lab))

stopifnot(nrow(est) == 96)

xr <- range(c(est$lo, est$hi), na.rm = TRUE)
brk <- c(0.05, 0.1, 0.25, 0.5, 1, 2, 4, 10)
brk <- brk[brk >= xr[1] * 0.8 & brk <= xr[2] * 1.2]
k_lab <- est %>% filter(model == model_labels["common_MH"])

p1 <- ggplot(est, aes(x = OR, y = spec_lab, colour = model, shape = model)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey45", linewidth = 0.4) +
  geom_linerange(aes(xmin = lo, xmax = hi),
                 position = position_dodge(width = 0.6), linewidth = 0.5) +
  geom_point(position = position_dodge(width = 0.6), size = 1.7, fill = "white") +
  geom_text(
    data = k_lab,
    aes(x = xr[2] * 1.15, label = paste0("k=", k_studies)),
    hjust = 1, size = 2.2, colour = "grey35", show.legend = FALSE,
    inherit.aes = TRUE
  ) +
  facet_grid(outcome ~ comparison, scales = "free_y", space = "free_y") +
  scale_x_log10(breaks = brk, labels = scales::number_format(accuracy = 0.01)) +
  scale_colour_manual(values = model_cols) +
  scale_shape_manual(values = c(16, 21)) +
  coord_cartesian(xlim = c(xr[1] * 0.85, xr[2] * 1.2)) +
  labs(
    title = "Supplementary Figure S1. Sensitivity and subgroup network estimates",
    x = "Odds ratio (log scale)",
    caption = paste(
      "Primary inference rests on the design-stratified networks (P1, P2), shown here for reference only.",
      "All sensitivity (S1, S7) and subgroup (T4) analyses were fitted on the pooled P3 corpus and therefore",
      "perturb the exploratory pooled network, not the primary stratified estimates. k denotes contributing studies.",
      "Late-seizure T4 EEG-based ascertainment (k=2) did not meet the fitting threshold and is omitted.",
      sep = "\n"
    )
  ) +
  theme_supp

ggsave(file.path(OUTDIR, "SuppFig_S1_sensitivity_subgroup.pdf"),
       p1, width = 11, height = 9, device = cairo_pdf)
ggsave(file.path(OUTDIR, "SuppFig_S1_sensitivity_subgroup.tiff"),
       p1, width = 11, height = 9, dpi = DPI, compression = "lzw")

# =============================================================================
# S-FIG 2: Leave-one-out influence in the exploratory pooled (P3) network
# =============================================================================

ref <- est %>%
  filter(spec == "P3_pooled", model == model_labels["common_MH"]) %>%
  transmute(
    outcome, comparison,
    ref_OR = OR, ref_lo = lo, ref_hi = hi,
    ref_excl1 = (lo > 1 | hi < 1)
  )

loo <- read_excel(XLSX, sheet = "leave_one_out") %>%
  mutate(across(c(OR, lo, hi), as.numeric)) %>%
  filter(spec == "P3_pooled") %>%
  mutate(
    outcome = factor(outcome_labels[outcome], levels = unname(outcome_labels)),
    comparison = factor(comparison,
                        levels = c("LEV vs NoTx", "LEV vs PHT", "NoTx vs PHT"))
  ) %>%
  left_join(ref, by = c("outcome", "comparison")) %>%
  mutate(
    loo_excl1 = (lo > 1 | hi < 1),
    influence = if_else(
      loo_excl1 != ref_excl1,
      "Omission changes whether the interval excludes 1",
      "No change in interval status"
    )
  )

stopifnot(nrow(loo) == 120)

ord <- loo %>%
  filter(comparison == "LEV vs NoTx") %>%
  arrange(outcome, OR) %>%
  mutate(key = paste(outcome, omitted, sep = "|")) %>%
  pull(key)

loo <- loo %>%
  mutate(key = factor(paste(outcome, omitted, sep = "|"), levels = rev(ord)))

xr2 <- range(c(loo$lo, loo$hi), na.rm = TRUE)
brk2 <- c(0.1, 0.25, 0.5, 1, 2, 4, 8)
brk2 <- brk2[brk2 >= xr2[1] * 0.8 & brk2 <= xr2[2] * 1.2]

p2 <- ggplot(loo, aes(x = OR, y = key)) +
  geom_rect(
    data = ref, inherit.aes = FALSE,
    aes(xmin = ref_lo, xmax = ref_hi, ymin = -Inf, ymax = Inf),
    fill = "#1B4965", alpha = 0.10
  ) +
  geom_vline(
    data = ref, inherit.aes = FALSE,
    aes(xintercept = ref_OR), colour = "#1B4965", linewidth = 0.45
  ) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey45", linewidth = 0.4) +
  geom_linerange(aes(xmin = lo, xmax = hi, colour = influence), linewidth = 0.45) +
  geom_point(aes(colour = influence), size = 1.4) +
  facet_grid(outcome ~ comparison, scales = "free_y", space = "free_y") +
  scale_y_discrete(labels = function(x) sub("^[^|]*\\|", "", x)) +
  scale_x_log10(breaks = brk2, labels = scales::number_format(accuracy = 0.01)) +
  scale_colour_manual(values = c(
    "No change in interval status" = "grey40",
    "Omission changes whether the interval excludes 1" = "#C1666B"
  )) +
  coord_cartesian(xlim = c(xr2[1] * 0.85, xr2[2] * 1.2)) +
  labs(
    title = "Supplementary Figure S2. Leave-one-out influence in the exploratory pooled network",
    x = "Odds ratio (log scale)",
    caption = paste(
      "Each row omits the named study and refits the pooled (P3) common-effect Mantel-Haenszel network.",
      "The solid vertical line and shaded band give the all-studies pooled estimate and its 95% CI.",
      "The pooled network is exploratory and is not quoted as a result; this figure documents whether its",
      "incoherence is attributable to any single study, and so supports the pre-specified design stratification.",
      sep = "\n"
    )
  ) +
  theme_supp +
  theme(axis.text.y = element_text(size = 6.5))

ggsave(file.path(OUTDIR, "SuppFig_S2_leave_one_out.pdf"),
       p2, width = 10, height = 11.5, device = cairo_pdf)
ggsave(file.path(OUTDIR, "SuppFig_S2_leave_one_out.tiff"),
       p2, width = 10, height = 11.5, dpi = DPI, compression = "lzw")

# -----------------------------------------------------------------------------
# Audit artefacts
# -----------------------------------------------------------------------------

write.csv(
  est %>% select(outcome, comparison, spec, analysis, model, OR, lo, hi, k_studies),
  file.path(OUTDIR, "SuppFig_S1_plot_data.csv"),
  row.names = FALSE
)

write.csv(
  loo %>% select(outcome, comparison, omitted, OR, lo, hi, ref_OR, ref_lo, ref_hi, influence),
  file.path(OUTDIR, "SuppFig_S2_plot_data.csv"),
  row.names = FALSE
)

flips <- loo %>%
  filter(loo_excl1 != ref_excl1) %>%
  select(outcome, comparison, omitted, OR, lo, hi, ref_OR, ref_lo, ref_hi)

cat("\nOmissions that flip significance status in the pooled network:\n")
if (nrow(flips) == 0) cat("  none\n") else print(as.data.frame(flips), row.names = FALSE)

writeLines(capture.output(sessionInfo()),
           file.path(OUTDIR, "SuppFig_sessionInfo.txt"))

cat("\nWritten to:", OUTDIR, "\n")
