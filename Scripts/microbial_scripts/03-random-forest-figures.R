#### Lake Mendota: figures and supplementary OTU table #########################

# Create main manuscript Figure 3 and supplementary figures / tables
required_packages <- c("here", "readr", "dplyr", "tibble", "ggplot2", "ggpubr")
missing_packages <- setdiff(required_packages, rownames(utils::installed.packages()))
if (length(missing_packages)) stop("Install missing packages: ", paste(missing_packages, collapse = ", "))

DATA_DIR <- "Data/Microbial"
OUTPUT_DIR <- "Output"
FIGURE_DIR <- "Figures"
PROCESSED_DIR <- here::here(OUTPUT_DIR, "processed")
CV_DIR <- here::here(OUTPUT_DIR, "cross-validation")
dir.create(here::here(FIGURE_DIR), recursive = TRUE, showWarnings = FALSE)

MAIN_IMPORTANCE_N <- 20  # Fewer bars so OTU labels are readable
# Leave the NMDS text at original size
BASE_TEXT_SIZE <- 22

# Figures 3, S1 and S2 need larger text when scaled
RF_TEXT_SIZE <- 31
RF_TICK_TEXT_SIZE <- 28
PREDICTION_TICK_TEXT_SIZE <- 24  # Slightly smaller numbers in panels a and b
IMPORTANCE_TEXT_SIZE <- 25       # Give the importance bars more horizontal room
IMPORTANCE_TICK_TEXT_SIZE <- 19  # Smaller scientific notation in panels c and d
COMPARISON_TEXT_SIZE <- 26       # Slightly smaller model names in panels e and f
COMPARISON_TICK_TEXT_SIZE <- 23
PANEL_LABEL_SIZE <- 39
SHOW_NMDS_ELLIPSES <- TRUE
NMDS_ELLIPSE_LEVEL <- 0.68  # NMDS ellipses

files_needed <- c("random_forest_model_comparison.csv",
                  "random_forest_all_test_predictions.csv",
                  "random_forest_top20_otu_importance_by_model.csv")
if (any(!file.exists(here::here(OUTPUT_DIR, files_needed))))
  stop("Run 02-random-forest-models.R first. Missing model summaries.")
if (!file.exists(file.path(PROCESSED_DIR, "analysis-metadata.rds")))
  stop("Run 01-data-prep.R first.")
meta <- readRDS(file.path(PROCESSED_DIR, "analysis-metadata.rds"))
otu_means <- meta$otu_means
response_vars <- meta$response_vars
model_comparison <- readr::read_csv(here::here(OUTPUT_DIR, "random_forest_model_comparison.csv"), show_col_types = FALSE)
all_test_predictions <- readr::read_csv(here::here(OUTPUT_DIR, "random_forest_all_test_predictions.csv"), show_col_types = FALSE)
top20_otu_importance_all_models <- readr::read_csv(here::here(OUTPUT_DIR, "random_forest_top20_otu_importance_by_model.csv"), show_col_types = FALSE)
model_names <- unique(all_test_predictions$model)

#### OTU classifications ###################################

# Keep the reviewed tables in Data/ so the model outputs stay unchanged
functional_file <- here::here(DATA_DIR, "otu-functional-evidence-review.csv")
reference_file <- here::here(DATA_DIR, "otu-functional-reference-library.csv")

functional_review <- readr::read_csv(functional_file, show_col_types = FALSE)
functional_references <- readr::read_csv(reference_file, show_col_types = FALSE)

required_review_cols <- c(
  "seqID", "revised_figure_category", "putative_metabolic_function",
  "evidence_strength", "functional_evidence_dois"
)
if (!all(required_review_cols %in% names(functional_review))) {
  stop("Missing columns in OTU functional review: ",
       paste(setdiff(required_review_cols, names(functional_review)), collapse = ", "))
}
if (anyNA(functional_review$seqID) || anyDuplicated(functional_review$seqID)) {
  stop("The functional review must have one non-missing row per seqID.")
}

unreviewed_otus <- setdiff(unique(top20_otu_importance_all_models$seqID),
                           functional_review$seqID)
if (length(unreviewed_otus)) {
  stop("These important OTUs are missing from the functional review: ",
       paste(unreviewed_otus, collapse = ", "))
}

# Preserve the model's original classifications for comparison
top20_otu_importance_all_models <- top20_otu_importance_all_models |>
  dplyr::rename(original_metabolism = Metabolism) |>
  dplyr::left_join(
    functional_review |>
      dplyr::select(seqID, revised_figure_category),
    by = "seqID"
  ) |>
  dplyr::mutate(
    Metabolism = dplyr::coalesce(revised_figure_category, "Unresolved")
  )

#### Microbial metabolism random forest figures #################################

# Use the saved predictions and importance tables
# The same plots also form the all OTU supplementary figure below

metabolism_colors <- c(
  "Oxygenic photoautotrophy" = "#238B45",
  "Putative heterotrophy" = "#E3AE35",
  "Heterotrophy + possible light use" = "#5E79B7",
  "Putative C1 methylotrophy" = "#9165AB",
  "Unresolved" = "#BABABA"
)

# Use the same seasonal colors in the prediction plots and NMDS
season_colors <- c(
  "Spring" = "#704675", "Clearwater" = "#A6C7EB",
  "Early Summer" = "#EA934D", "Late Summer" = "#95D87F",
  "Fall" = "#15959B", "Ice-on" = "#D75CCC"
)

# The model summaries from Script 02 include season for each test date.
unknown_seasons <- setdiff(
  unique(stats::na.omit(as.character(all_test_predictions$season))),
  names(season_colors)
)

all_test_predictions <- all_test_predictions |>
  dplyr::mutate(season = factor(as.character(season), levels = names(season_colors)))
comparison_model_labels <- c(
  "season_only" = "Season only",
  "top50" = "Top 50 OTUs",
  "top50_season" = "Top 50 OTUs + season",
  "all_otus" = "All OTUs"
)

prediction_panels <- list()
importance_panels <- list()
comparison_panels <- list()

#### Observed versus predicted metabolism #######################################

for (response_name in c("npp", "respiration")) {
  response_label <- if (response_name == "npp") {
    "NPP (mg C / L / day)"
  } else {
    "Respiration (mg C / L / day)"
  }
  
  for (model_type in c("top50", "all_otus")) {
    model_name <- paste0(response_name, "_", model_type)
    if (!model_name %in% model_names) next
    
    predictions <- all_test_predictions |>
      dplyr::filter(model == model_name)
    performance <- model_comparison |>
      dplyr::filter(model == model_name)
    if (nrow(performance) != 1 || nrow(predictions) == 0) {
      stop("Missing prediction results for ", model_name)
    }
    
    observed_predicted_plot <- ggplot2::ggplot(
      predictions,
      ggplot2::aes(x = observed, y = predicted)
    ) +
      ggplot2::geom_point(
        ggplot2::aes(color = season), size = 3.2, alpha = 0.85
      ) +
      ggplot2::geom_abline(slope = 1, intercept = 0, linewidth = 0.5) +
      ggplot2::geom_smooth(
        method = "lm", se = FALSE, linetype = "dashed",
        linewidth = 0.65, color = "grey40"
      ) +
      ggplot2::scale_color_manual(
        values = season_colors, na.value = "grey60", guide = "none"
      ) +
      ggplot2::labs(
        x = paste("Observed", response_label),
        y = "Predicted",
        subtitle = paste0("Held-out R² = ", sprintf("%.2f", performance$test_R2),
                          "; n = ", performance$n_test)
      ) +
      ggplot2::theme_classic(base_size = RF_TEXT_SIZE) +
      ggplot2::theme(
        axis.text = ggplot2::element_text(size = PREDICTION_TICK_TEXT_SIZE),
        plot.subtitle = ggplot2::element_text(size = RF_TEXT_SIZE - 1)
      )
    
    prediction_panels[[model_name]] <- observed_predicted_plot
  }
}

#### Important OTUs and putative metabolism ######################################

for (response_name in c("npp", "respiration")) {
  for (model_type in c("top50", "all_otus")) {
    model_name <- paste0(response_name, "_", model_type)
    if (!model_name %in% model_names) next
    
    importance_data <- top20_otu_importance_all_models |>
      dplyr::filter(model == model_name) |>
      dplyr::slice_max(
        order_by = perm_importance, n = MAIN_IMPORTANCE_N, with_ties = FALSE
      ) |>
      dplyr::mutate(
        class = dplyr::coalesce(as.character(class), "Unclassified"),
        Metabolism = dplyr::coalesce(Metabolism, "Unresolved"),
        otu_label = paste0(class, " (", seqID, ")")
      ) |>
      dplyr::arrange(perm_importance)
    
    # Limit the importance axis to a few ticks
    importance_max <- max(importance_data$perm_importance, na.rm = TRUE)
    importance_breaks <- pretty(c(0, importance_max), n = 2)
    importance_breaks <- importance_breaks[
      importance_breaks >= 0 & importance_breaks <= importance_max
    ]
    if (length(importance_breaks) > 3) {
      importance_breaks <- importance_breaks[
        unique(round(seq(1, length(importance_breaks), length.out = 3)))
      ]
    }
    
    importance_plot <- ggplot2::ggplot(
      importance_data,
      ggplot2::aes(
        x = factor(otu_label, levels = otu_label),
        y = perm_importance,
        fill = Metabolism
      )
    ) +
      ggplot2::geom_col(color = "grey35", linewidth = 0.15) +
      ggplot2::coord_flip() +
      ggplot2::scale_y_continuous(
        breaks = importance_breaks,
        labels = function(x) ifelse(
          x == 0, "0", sub("\\.0e", "e", formatC(x, format = "e", digits = 1))
        )
      ) +
      ggplot2::scale_fill_manual(
        values = metabolism_colors, drop = TRUE, guide = "none"
      ) +
      ggplot2::labs(x = NULL, y = "Permutation importance",
                    fill = "Putative metabolism") +
      ggplot2::theme_classic(base_size = RF_TEXT_SIZE) +
      ggplot2::theme(
        axis.text.x = ggplot2::element_text(size = IMPORTANCE_TICK_TEXT_SIZE),
        axis.text.y = ggplot2::element_text(size = IMPORTANCE_TEXT_SIZE),
        axis.title.x = ggplot2::element_text(size = 23),
        legend.position = "none"
      )
    
    importance_panels[[model_name]] <- importance_plot
  }
}

#### Compare random forest model performance ####################################

for (response_name in c("npp", "respiration")) {
  candidates <- paste0(response_name, "_", names(comparison_model_labels))
  comparison_data <- model_comparison |>
    dplyr::filter(model %in% candidates) |>
    dplyr::mutate(
      model_type = sub(paste0("^", response_name, "_"), "", model),
      model_label = factor(
        comparison_model_labels[model_type],
        levels = rev(unname(comparison_model_labels))
      ),
      model_group = ifelse(model_type == "top50_season", "OTUs + season", "Other")
    )
  
  comparison_plot <- ggplot2::ggplot(
    comparison_data,
    ggplot2::aes(x = model_label, y = test_R2, fill = model_group)
  ) +
    ggplot2::geom_col(color = "black", linewidth = 0.3, width = 0.7) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.2f", test_R2)),
      hjust = ifelse(comparison_data$test_R2 >= 0, -0.10, 1.10),
      size = 8.0
    ) +
    ggplot2::scale_fill_manual(
      values = c("OTUs + season" = "grey45", "Other" = "grey78"),
      guide = "none"
    ) +
    ggplot2::coord_flip() +
    # Reserve space beyond the longest bar for the R2 values
    ggplot2::scale_y_continuous(
      limits = c(0, max(comparison_data$test_R2, na.rm = TRUE) * 1.32),
      expand = ggplot2::expansion(mult = c(0, 0.02))
    ) +
    ggplot2::labs(x = NULL, y = "Held-out predictive R²") +
    ggplot2::theme_classic(base_size = RF_TEXT_SIZE) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(size = COMPARISON_TICK_TEXT_SIZE),
      axis.text.y = ggplot2::element_text(size = COMPARISON_TEXT_SIZE)
    )
  
  comparison_panels[[response_name]] <- comparison_plot
}

#### Separate legends for seasons and metabolism ###############################

# Put each legend directly above its panels
season_legend_data <- tibble::tibble(
  label = names(season_colors),
  color = unname(season_colors),
  x = c(5, 37, 70, 5, 37, 70),
  y = c(1.6, 1.6, 1.6, 0.6, 0.6, 0.6)
)
season_legend <- ggplot2::ggplot(
  season_legend_data, ggplot2::aes(x = x, y = y)
) +
  ggplot2::geom_point(ggplot2::aes(color = color), size = 8.5) +
  ggplot2::geom_text(
    ggplot2::aes(x = x + 3.5, label = label), hjust = 0, size = 8.8
  ) +
  ggplot2::annotate(
    "text", x = 2, y = 2.7, label = "Season", hjust = 0,
    fontface = "bold", size = 9.1
  ) +
  ggplot2::scale_color_identity() +
  ggplot2::coord_cartesian(xlim = c(0, 110), ylim = c(0, 3.1), clip = "off") +
  ggplot2::theme_void() +
  ggplot2::theme(
    plot.background = ggplot2::element_rect(fill = "white", color = NA),
    panel.background = ggplot2::element_rect(fill = "white", color = NA),
    plot.margin = ggplot2::margin(2, 18, 2, 18)
  )

# Show only categories present among the OTUs
# Keep the finer classifications in the review tables.
plotted_otus <- top20_otu_importance_all_models |>
  dplyr::filter(model %in% c(
    "npp_top50", "respiration_top50", "npp_all_otus", "respiration_all_otus"
  )) |>
  dplyr::group_by(model) |>
  dplyr::slice_max(perm_importance, n = MAIN_IMPORTANCE_N, with_ties = FALSE) |>
  dplyr::ungroup()

metabolism_legend_labels <- c(
  "Oxygenic photoautotrophy" = "Oxygenic photoautotrophy",
  "Putative heterotrophy" = "Heterotrophy",
  "Heterotrophy + possible light use" = "Heterotrophy + possible light use",
  "Putative C1 methylotrophy" = "C1 methylotrophy",
  "Unresolved" = "Unresolved"
)

metabolism_legend_categories <- names(metabolism_colors)[
  names(metabolism_colors) %in% unique(plotted_otus$Metabolism)
]

# Leave extra room between labels so they fit on a single line
metabolism_legend_positions <- c(
  "Oxygenic photoautotrophy" = 3,
  "Putative heterotrophy" = 58,
  "Heterotrophy + possible light use" = 96,
  "Putative C1 methylotrophy" = 148,
  "Unresolved" = 168
)

# The current figures show four categories
metabolism_legend_data <- tibble::tibble(
  category = metabolism_legend_categories,
  label = unname(metabolism_legend_labels[metabolism_legend_categories]),
  color = unname(metabolism_colors[metabolism_legend_categories]),
  x = unname(metabolism_legend_positions[metabolism_legend_categories]),
  y = 0.55
)
if (nrow(metabolism_legend_data) > 4) {
  metabolism_legend_data$x <- c(5, 55, 94, 5, 55)
  metabolism_legend_data$y <- c(1.2, 1.2, 1.2, 0.35, 0.35)
}

metabolism_legend <- ggplot2::ggplot(
  metabolism_legend_data, ggplot2::aes(x = x, y = y)
) +
  ggplot2::geom_point(ggplot2::aes(color = color), shape = 15, size = 10) +
  ggplot2::geom_text(
    ggplot2::aes(x = x + 4.5, label = label), hjust = 0, size = 8.9
  ) +
  ggplot2::annotate(
    "text", x = 2, y = if (nrow(metabolism_legend_data) > 4) 2.15 else 1.55,
    label = "Putative metabolism", hjust = 0,
    fontface = "bold", size = 9.8
  ) +
  ggplot2::scale_color_identity() +
  ggplot2::coord_cartesian(
    xlim = c(0, 195),
    ylim = if (nrow(metabolism_legend_data) > 4) c(0, 2.7) else c(0, 2.1),
    clip = "off"
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    plot.background = ggplot2::element_rect(fill = "white", color = NA),
    panel.background = ggplot2::element_rect(fill = "white", color = NA),
    plot.margin = ggplot2::margin(2, 18, 2, 18)
  )

#### Combine the six-panel random forest figure ###############################

# Give the prediction and OTU panels more room
figure_row1 <- ggpubr::ggarrange(
  prediction_panels$npp_top50, prediction_panels$respiration_top50,
  labels = c("a", "b"), font.label = list(size = PANEL_LABEL_SIZE, face = "bold"), ncol = 2
)
figure_row2 <- ggpubr::ggarrange(
  importance_panels$npp_top50, importance_panels$respiration_top50,
  labels = c("c", "d"), font.label = list(size = PANEL_LABEL_SIZE, face = "bold"), ncol = 2
)
figure_row3 <- ggpubr::ggarrange(
  comparison_panels$npp, comparison_panels$respiration,
  labels = c("e", "f"), font.label = list(size = PANEL_LABEL_SIZE, face = "bold"), ncol = 2
)

combined_fig3 <- ggpubr::ggarrange(
  season_legend, figure_row1, metabolism_legend, figure_row2, figure_row3,
  ncol = 1, nrow = 5, heights = c(0.38, 1.55, 0.43, 2.20, 1.08)
)
print(combined_fig3)
ggplot2::ggsave(
  here::here(FIGURE_DIR, "microbial-metabolism-random-forest-models.png"),
  plot = combined_fig3, width = 19, height = 24,
  units = "in", dpi = 400, bg = "white", limitsize = FALSE
)

#### Supplementary OTU taxonomy and functional evidence ########################

# Keep model importance separate from the classifications
supplementary_table_models <- c(
  "npp_top50", "respiration_top50",
  "npp_top50_season", "respiration_top50_season"
)

supplementary_otu_table <- top20_otu_importance_all_models |>
  dplyr::filter(model %in% supplementary_table_models) |>
  dplyr::left_join(
    otu_means |>
      dplyr::select(seqID, mean_relative_abundance_pct, prevalence),
    by = "seqID"
  ) |>
  dplyr::left_join(
    functional_review |>
      dplyr::select(
        seqID, dplyr::any_of(c(
          "lineage", "clade", "tribe", "included_as",
          "putative_metabolic_function", "evidence_strength", "evidence_scope",
          "functional_evidence_reference_keys", "functional_evidence_dois",
          "functional_evidence_urls", "background_reference_keys",
          "background_reference_dois", "direct_otu_to_genome_match",
          "functional_caveat", "review_status"
        ))
      ),
    by = "seqID"
  ) |>
  dplyr::select(
    model, response, importance_rank, seqID,
    phylum, class, order, dplyr::any_of(c("lineage", "clade", "tribe")),
    perm_importance, mean_relative_abundance_pct, prevalence,
    original_metabolism, revised_figure_category,
    dplyr::any_of(c(
      "putative_metabolic_function", "evidence_strength", "evidence_scope",
      "functional_evidence_reference_keys", "functional_evidence_dois",
      "functional_evidence_urls", "background_reference_keys",
      "background_reference_dois", "direct_otu_to_genome_match",
      "functional_caveat", "review_status"
    ))
  ) |>
  dplyr::arrange(model, importance_rank)

readr::write_csv(
  supplementary_otu_table,
  here::here(OUTPUT_DIR, "important-otus-metabolic-classification.csv")
)

# OTU review and the DOI library are saved separately from rankings
readr::write_csv(
  functional_review,
  here::here(OUTPUT_DIR, "otu-functional-evidence-review.csv")
)
readr::write_csv(
  functional_references,
  here::here(OUTPUT_DIR, "otu-functional-reference-library.csv")
)


#### Seasonal microbial community ordination ####################################

scores_file <- here::here(OUTPUT_DIR, "microbial_community_nmds_scores.csv")
if (file.exists(scores_file)) {
  nmds_scores <- readr::read_csv(scores_file, show_col_types = FALSE)
  nmds_scores$season <- factor(nmds_scores$season, levels = names(season_colors))
  nmds_centroids <- nmds_scores |>
    dplyr::group_by(season) |>
    dplyr::summarise(NMDS1 = mean(NMDS1), NMDS2 = mean(NMDS2),
                     n = dplyr::n(), .groups = "drop")
  ordination_note <- "Dashed ellipses: 68% descriptive spread; crosses: group centroids"
  nmds_summary_file <- here::here(OUTPUT_DIR, "microbial_community_nmds_summary.csv")
  if (file.exists(nmds_summary_file)) {
    nm <- readr::read_csv(nmds_summary_file, show_col_types = FALSE)
    if (nrow(nm)) ordination_note <- paste0(
      "NMDS stress = ", sprintf("%.2f", nm$nmds_stress[1])
    )
  }
  permanova_file <- here::here(OUTPUT_DIR, "microbial_community_permanova.csv")
  if (file.exists(permanova_file)) {
    perm <- readr::read_csv(permanova_file, show_col_types = FALSE)
    season_term <- perm |> dplyr::filter(term == "season")
    if (nrow(season_term)) {
      ordination_note <- paste0(
        ordination_note, "\nSeason PERMANOVA: R² = ",
        sprintf("%.2f", season_term$R2[1]), ", p = ",
        format(season_term[["Pr(>F)"]][1], digits = 3)
      )
    }
  }
  nmds_plot <- ggplot2::ggplot(
    nmds_scores, ggplot2::aes(NMDS1, NMDS2, color = season)
  ) +
    ggplot2::geom_point(size = 3.2, alpha = 0.72) +
    ggplot2::scale_color_manual(values = season_colors, drop = TRUE) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = "NMDS1", y = "NMDS2", color = "Season",
                  subtitle = ordination_note) +
    ggplot2::theme_classic(base_size = BASE_TEXT_SIZE) +
    ggplot2::theme(legend.text = ggplot2::element_text(size = BASE_TEXT_SIZE - 1),
                   plot.subtitle = ggplot2::element_text(size = BASE_TEXT_SIZE - 3))
  # Ellipses summarize dispersion around the seasonal centroids
  if (SHOW_NMDS_ELLIPSES) {
    enough <- nmds_centroids |> dplyr::filter(n >= 5) |> dplyr::pull(season)
    if (length(enough)) {
      nmds_plot <- nmds_plot + ggplot2::stat_ellipse(
        data = nmds_scores |> dplyr::filter(season %in% enough),
        ggplot2::aes(group = season), type = "norm", level = NMDS_ELLIPSE_LEVEL,
        linewidth = 0.9, linetype = "dashed", show.legend = FALSE
      )
    }
  }
  # Highlight seasonal centroids above the points and ellipses
  nmds_plot <- nmds_plot +
    ggplot2::geom_point(
      data = nmds_centroids,
      ggplot2::aes(NMDS1, NMDS2),
      inherit.aes = FALSE, shape = 21, fill = "white", color = "black",
      size = 5.2, stroke = 1.2, show.legend = FALSE
    ) +
    ggplot2::geom_point(
      data = nmds_centroids,
      ggplot2::aes(NMDS1, NMDS2, color = season),
      inherit.aes = FALSE, shape = 4, size = 7, stroke = 1.8,
      show.legend = FALSE
    )
  
  print(nmds_plot)
  ggplot2::ggsave(
    here::here(FIGURE_DIR, "microbial-community-seasonal-nmds.png"),
    plot = nmds_plot, width = 12, height = 8.5, dpi = 400
  )
}


#### Random versus leave-one-year-out validation ###############################

cv_file <- file.path(CV_DIR, "cross-validation-performance.csv")
if (file.exists(cv_file)) {
  cv_performance <- readr::read_csv(cv_file, show_col_types = FALSE)
  compared_models <- c("npp_top50", "npp_season_only", "npp_top50_season",
                       "respiration_top50", "respiration_season_only", "respiration_top50_season")
  validation_comparison <- dplyr::bind_rows(
    model_comparison |>
      dplyr::filter(model %in% compared_models) |>
      dplyr::select(model, response, test_R2, n_test) |>
      dplyr::mutate(validation = "Random 70/30"),
    cv_performance |>
      dplyr::filter(model %in% compared_models) |>
      dplyr::select(model, response, test_R2, n_test) |>
      dplyr::mutate(validation = "Leave-one-year-out")
  ) |>
    dplyr::mutate(
      response_group = ifelse(response == response_vars[["npp"]], "NPP", "Respiration"),
      model_group = dplyr::case_when(
        grepl("season_only$", model) ~ "Season only",
        grepl("top50_season$", model) ~ "Top 50 OTUs + season",
        TRUE ~ "Top 50 OTUs"
      ),
      model_group = factor(model_group,
                           levels = c("Top 50 OTUs", "Season only", "Top 50 OTUs + season")),
      validation = factor(validation, levels = c("Random 70/30", "Leave-one-year-out"))
    )
  readr::write_csv(validation_comparison,
                   here::here(OUTPUT_DIR, "random-forest-validation-comparison.csv"))
  validation_plot <- ggplot2::ggplot(
    validation_comparison, ggplot2::aes(model_group, test_R2, fill = validation)
  ) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8),
                      width = 0.7, color = "black", linewidth = 0.2) +
    ggplot2::facet_wrap(~ response_group, nrow = 1) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = c("Random 70/30" = "grey75",
                                          "Leave-one-year-out" = "grey35")) +
    ggplot2::labs(x = NULL, y = "Held-out predictive R²", fill = "Validation") +
    ggplot2::theme_classic(base_size = RF_TEXT_SIZE) +
    ggplot2::theme(
      axis.text = ggplot2::element_text(size = RF_TICK_TEXT_SIZE),
      legend.position = "bottom"
    )
  print(validation_plot)
  ggplot2::ggsave(here::here(FIGURE_DIR, "random-forest-temporal-validation.png"),
                  plot = validation_plot, width = 16, height = 7, dpi = 400)
} else {
  message("No results. Run Script 02 with RUN_CROSS_VALIDATION = TRUE.")
}


#### All-OTU model results ######################################################

if (all(c("npp_all_otus", "respiration_all_otus") %in% model_names)) {
  full_row1 <- ggpubr::ggarrange(
    prediction_panels$npp_all_otus, prediction_panels$respiration_all_otus,
    labels = c("a", "b"), font.label = list(size = PANEL_LABEL_SIZE, face = "bold"), ncol = 2
  )
  full_row2 <- ggpubr::ggarrange(
    importance_panels$npp_all_otus, importance_panels$respiration_all_otus,
    labels = c("c", "d"), font.label = list(size = PANEL_LABEL_SIZE, face = "bold"), ncol = 2
  )
  all_otu_plot <- ggpubr::ggarrange(
    season_legend, full_row1, metabolism_legend, full_row2,
    ncol = 1, nrow = 4, heights = c(0.42, 1.75, 0.44, 2.30)
  )
  print(all_otu_plot)
  ggplot2::ggsave(
    here::here(FIGURE_DIR, "all-otu-random-forest-models.png"),
    plot = all_otu_plot, width = 19, height = 19,
    units = "in", dpi = 400, bg = "white", limitsize = FALSE
  )
}

figure_files <- c(
  "microbial-metabolism-random-forest-models.png",
  "microbial-community-seasonal-nmds.png",
  "random-forest-temporal-validation.png",
  "all-otu-random-forest-models.png"
)
writeLines(c(
  "Lake Mendota figure and table outputs",
  "",
  paste0("Figures/", figure_files),
  "Output/important-otus-metabolic-classification.csv",
  "Output/otu-functional-evidence-review.csv",
  "Output/otu-functional-reference-library.csv"
), here::here(OUTPUT_DIR, "figure-and-table-outputs.txt"))
cat("\nFigures and OTU table saved. No models were refitted.\n")
