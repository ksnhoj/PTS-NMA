suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(ggplot2)
  library(stringr)
  library(tibble)
  library(scales)
  library(patchwork)
  library(grid)
  library(purrr)
})

# Figure 2: Evidence structure and sources of network inconsistency
# Repository version: cleaner journal-ready script with unchanged logic.

# Paths
base_dir <- "."
table1_xlsx <- file.path(base_dir, "table1_all_included.xlsx")
output_dir <- file.path(base_dir, "figure2")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

out_pdf  <- file.path(output_dir, "Figure2_EvidenceStructure_v2.pdf")
out_png  <- file.path(output_dir, "Figure2_EvidenceStructure_v2.png")
out_tiff <- file.path(output_dir, "Figure2_EvidenceStructure_v2.tiff")

panel_b_candidates <- c(
  file.path(output_dir, "fig4_direct_indirect_early.pdf"),
  file.path("figure4", "fig4_direct_indirect_early.pdf"),
  "fig4_direct_indirect_early.pdf"
)
panel_b_pdf <- panel_b_candidates[file.exists(panel_b_candidates)][1]
if (length(panel_b_pdf) == 0 || is.na(panel_b_pdf)) panel_b_pdf <- NA_character_

clean_names_simple <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}

read_single_sheet <- function(path) {
  sheets <- excel_sheets(path)
  preferred <- c("Template", "template", "Sheet1", "sheet1")
  sheet_use <- preferred[preferred %in% sheets][1]
  if (is.na(sheet_use) || length(sheet_use) == 0) sheet_use <- sheets[1]
  read_xlsx(path, sheet = sheet_use)
}

standardize_columns <- function(df) {
  names(df) <- clean_names_simple(names(df))
  df
}

edge_label <- function(a, b) {
  pair <- sort(c(a, b))
  paste(pair, collapse = " vs ")
}

pairwise_from_nodes <- function(nodes) {
  nodes <- sort(unique(nodes))
  if (length(nodes) < 2) return(NULL)
  combn(nodes, 2, simplify = FALSE) |>
    lapply(function(z) sort(z))
}

offset_segment <- function(x1, y1, x2, y2, offset = 0) {
  dx <- x2 - x1
  dy <- y2 - y1
  len <- sqrt(dx^2 + dy^2)
  if (is.na(len) || len == 0) {
    return(list(x1 = x1, y1 = y1, x2 = x2, y2 = y2))
  }
  nx <- -dy / len
  ny <-  dx / len
  list(
    x1 = x1 + nx * offset,
    y1 = y1 + ny * offset,
    x2 = x2 + nx * offset,
    y2 = y2 + ny * offset
  )
}

fmt_k <- function(k) paste0("k = ", k)

# Read and prepare Table 1 data
raw <- read_single_sheet(table1_xlsx) |> standardize_columns()

required_cols <- c("study_id", "node", "design_binary", "study_enters_network", "domain")
missing_cols <- setdiff(required_cols, names(raw))
if (length(missing_cols) > 0) {
  stop(
    "Missing required columns in table1_all_included.xlsx: ",
    paste(missing_cols, collapse = ", ")
  )
}

dat <- raw %>%
  mutate(
    study_id = as.character(study_id),
    node = as.character(node),
    domain = tolower(as.character(domain)),
    design_binary = as.character(design_binary),
    study_enters_network = as.character(study_enters_network)
  ) %>%
  filter(
    domain == "early",
    tolower(study_enters_network) == "true",
    node %in% c("LEV", "PHT", "NoTx")
  )

core_dat <- dat %>%
  select(study_id, node, design_binary) %>%
  distinct()

study_pairs <- core_dat %>%
  group_by(study_id) %>%
  summarise(
    design_group = first(design_binary),
    nodes = list(sort(unique(node))),
    .groups = "drop"
  ) %>%
  mutate(
    design_group = if_else(toupper(design_group) == "RCT", "Randomized", "Observational"),
    pairs = lapply(nodes, pairwise_from_nodes)
  ) %>%
  filter(lengths(pairs) > 0)

study_nodes <- purrr::pmap_dfr(
  list(
    study_id = study_pairs$study_id,
    design_group = study_pairs$design_group,
    pairs = study_pairs$pairs
  ),
  function(study_id, design_group, pairs) {
    if (length(pairs) == 0) return(tibble())
    bind_rows(lapply(pairs, function(z) {
      tibble(
        study_id = study_id,
        design_group = design_group,
        node1 = z[1],
        node2 = z[2],
        comparison = edge_label(z[1], z[2])
      )
    }))
  }
)

edge_counts <- study_nodes %>%
  count(comparison, design_group, name = "k")

edge_totals <- study_nodes %>%
  count(comparison, name = "k_total")

node_counts <- core_dat %>%
  group_by(node) %>%
  summarise(k_node = n_distinct(study_id), .groups = "drop")

node_layout <- tibble(
  node = c("NoTx", "LEV", "PHT"),
  x = c(0.00, 1.50, 1.55),
  y = c(0.00, 1.00, -1.00)
) %>%
  left_join(node_counts, by = "node") %>%
  mutate(
    label = node,
    size = rescale(k_node, to = c(10, 18))
  )

edge_layout <- edge_counts %>%
  separate(comparison, into = c("node_a", "node_b"), sep = " vs ", remove = FALSE) %>%
  left_join(node_layout %>% select(node, x, y), by = c("node_a" = "node")) %>%
  rename(x1 = x, y1 = y) %>%
  left_join(node_layout %>% select(node, x, y), by = c("node_b" = "node")) %>%
  rename(x2 = x, y2 = y) %>%
  left_join(edge_totals, by = "comparison") %>%
  mutate(
    design_group = factor(design_group, levels = c("Randomized", "Observational")),
    offset = case_when(
      design_group == "Randomized" ~ 0.05,
      design_group == "Observational" ~ -0.05,
      TRUE ~ 0
    ),
    x1_off = NA_real_,
    y1_off = NA_real_,
    x2_off = NA_real_,
    y2_off = NA_real_
  )

for (i in seq_len(nrow(edge_layout))) {
  seg <- offset_segment(
    edge_layout$x1[i], edge_layout$y1[i],
    edge_layout$x2[i], edge_layout$y2[i],
    offset = edge_layout$offset[i]
  )
  edge_layout$x1_off[i] <- seg$x1
  edge_layout$y1_off[i] <- seg$y1
  edge_layout$x2_off[i] <- seg$x2
  edge_layout$y2_off[i] <- seg$y2
}

label_pos <- edge_layout %>%
  group_by(comparison) %>%
  summarise(
    x = mean(c(x1, x2)),
    y = mean(c(y1, y2)),
    k_total = first(k_total),
    .groups = "drop"
  ) %>%
  mutate(
    label = fmt_k(k_total),
    y = y + if_else(comparison == "LEV vs NoTx", 0.16, 0.08)
  )

pA <- ggplot() +
  geom_segment(
    data = edge_layout,
    aes(x = x1_off, y = y1_off, xend = x2_off, yend = y2_off, color = design_group),
    linewidth = 1.2,
    lineend = "round",
    show.legend = FALSE
  ) +
  geom_text(
    data = label_pos,
    aes(x = x, y = y, label = label),
    size = 3.4,
    fontface = "bold"
  ) +
  geom_point(
    data = node_layout,
    aes(x = x, y = y, size = size),
    shape = 21,
    fill = "white",
    color = "black",
    stroke = 0.7
  ) +
  geom_text(
    data = node_layout,
    aes(x = x, y = y, label = label),
    size = 4.2,
    fontface = "bold"
  ) +
  annotate(
    "text", x = 0.02, y = 1.42,
    label = "A  Network geometry by study design",
    hjust = 0, fontface = "bold", size = 4.2
  ) +
  scale_color_manual(values = c("Randomized" = "black", "Observational" = "grey35")) +
  scale_size_identity() +
  coord_equal(xlim = c(-0.15, 1.95), ylim = c(-1.45, 1.55), expand = FALSE) +
  theme_void(base_size = 11) +
  theme(plot.margin = margin(8, 8, 8, 8)) +
  guides(color = "none")

make_panel_b <- function(pdf_path = NA_character_) {
  if (!is.na(pdf_path) && file.exists(pdf_path)) {
    if (requireNamespace("pdftools", quietly = TRUE) && requireNamespace("magick", quietly = TRUE)) {
      img <- magick::image_read_pdf(pdf_path, density = 250)
      img <- magick::image_trim(img)
      img <- as.raster(img)

      return(
        ggplot() +
          annotation_custom(
            rasterGrob(img, width = unit(1, "npc"), height = unit(1, "npc")),
            xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf
          ) +
          annotate(
            "text", x = 0, y = 1.05,
            label = "B  Direct vs indirect evidence",
            hjust = 0, fontface = "bold", size = 4.2
          ) +
          coord_fixed() +
          theme_void(base_size = 11) +
          theme(plot.margin = margin(8, 8, 8, 8))
      )
    }
  }

  fallback <- tibble(
    label = c("Direct", "Indirect"),
    est = c(0.94, 0.32),
    y = c(2, 1)
  )

  ggplot(fallback, aes(x = est, y = y)) +
    geom_vline(xintercept = 1, linetype = "dashed", linewidth = 0.4, color = "grey35") +
    geom_point(size = 2.3) +
    geom_text(aes(label = paste0("OR ", est)), nudge_x = 0.10, hjust = 0, size = 3.4) +
    scale_x_log10(
      limits = c(0.08, 2.5),
      breaks = c(0.1, 0.2, 0.5, 1, 2),
      labels = c("0.1", "0.2", "0.5", "1", "2")
    ) +
    scale_y_continuous(breaks = NULL) +
    annotate(
      "text", x = 0.09, y = 2.35,
      label = "B  Direct vs indirect evidence",
      hjust = 0, fontface = "bold", size = 4.2
    ) +
    annotate("text", x = 0.09, y = 2.12, label = "Direct", hjust = 0, size = 3.2, fontface = "bold") +
    annotate("text", x = 0.09, y = 1.12, label = "Indirect", hjust = 0, size = 3.2, fontface = "bold") +
    annotate("text", x = 0.92, y = 2.12, label = "OR 0.94", hjust = 0, size = 3.2) +
    annotate("text", x = 0.92, y = 1.12, label = "OR 0.32", hjust = 0, size = 3.2) +
    annotate("text", x = 0.09, y = 0.72, label = "P = 0.003–0.014", hjust = 0, size = 3.0, color = "grey25") +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      axis.title = element_blank(),
      axis.text.y = element_blank(),
      plot.margin = margin(8, 8, 8, 8)
    )
}

pB <- make_panel_b(panel_b_pdf)

fig2 <- pA + pB + plot_layout(widths = c(1.05, 0.95)) +
  plot_annotation(title = "Figure 2. Evidence structure and sources of network inconsistency") &
  theme(plot.title = element_text(face = "bold", size = 13, margin = margin(b = 6)))

ggsave(out_pdf, fig2, width = 13.2, height = 6.8, units = "in", device = cairo_pdf)
ggsave(out_png, fig2, width = 13.2, height = 6.8, units = "in", dpi = 300)
ggsave(out_tiff, fig2, width = 13.2, height = 6.8, units = "in", dpi = 900, compression = "lzw")

message("Saved Figure 2 files to: ", output_dir)
print(fig2)
