LAKE MENDOTA: MICROBIAL COMMUNITY AND ECOSYSTEM METABOLISM
========================================================

This analysis completed. Hyperparameter tuning, fitting,
predictions, figures, and summary tables were completed automatically.
No manual extraction or transfer of model parameters is needed.

START HERE - MAIN OUTPUT TABLES (in Output/):
  random_forest_model_comparison.csv
    One row per model: sample sizes, chosen hyperparameters, test RMSE/R2,
    and out-of-bag RMSE/R2. Lower test RMSE is better within one response.
    NPP and respiration RMSE values should not be compared directly unless
    the response units/scales are comparable.
  random_forest_best_hyperparameters_summary.csv
    Hyperparameters automatically selected for every fitted model; indicates
    whether each model was tuned or reused parameters from the top-50 model.
  random_forest_all_test_predictions.csv
    Observed, predicted, and residual values for every model and test date.
  random_forest_all_variable_importance.csv
    Ranked permutation importance for all OTUs and season (when included).
  random_forest_training_test_dates.csv
    Dates assigned to the 70/30 training and test sets for each response.
  metabolism_sample_sizes_by_year_season.csv
    Numbers of matched observations within each year and season.
  season_dates_invalid.csv (only if needed):
    Blank or unparseable rows in the season lookup; unparseable nonblank
    dates stop the analysis so they can be corrected.
  season_dates_duplicates.csv (only if needed):
    Duplicate date assignments in the season lookup; identical assignments
    are consolidated, while conflicting assignments stop the analysis.

INDIVIDUAL MODELS:
  Output/models/<model>/README-results.txt explains that model's outputs.
  Output/models/<model>/best_hyperparameters.csv has the selected tuning
    values. A complete hyperparameter grid is saved in the same folder.
  Output/models/<model>/model_performance.csv has test and OOB metrics.
  Output/models/<model>/test_set_predictions.csv has date-level predictions.
  Output/models/<model>/otu_importance_taxonomy.csv has OTU classifications.
  Output/models/<model>/random_forest_model.rds is the fitted model object.
  Figures/models/<model>/ has the tuning, prediction, and importance plots.

MAIN FIGURES:
  Output/Figure_3_random_forest_results.png: NEW six-panel Figure 3.
  Figures/Figure_3_random_forest_results.png: same full-resolution Figure 3.
  Output/Figure_3_original_npp_two_panel.png: former two-panel NPP version.
  Figures/Fig_S1_microbial_community_nmds.png: seasonal community NMDS.
  Figures/Fig_S2_random_vs_year_held_out.png: temporal sensitivity;
    created when RUN_YEAR_SENSITIVITY = TRUE and SPLIT_METHOD = 'random'.
  Figures/Fig_S3_all_otu_random_forest_results.png: all-OTU sensitivity.
  Output/Table_S1_important_otus_metabolic_classification.csv: OTU table.
  Output/otu-metabolism-evidence-template.csv: optional curation template.
  Output/otu-metabolism-literature-to-review.csv: sources, not ID matches.
  Output/random_forest_year_held_out_comparison.csv: refit year test metrics.
  Output/random_forest_validation_comparison.csv: plotted validation data.
    This run chooses a common set of held-out years for both responses and
    retunes year-specific models on training years (compact tuning grid).
  Figures/random_forest_main_models_observed_vs_predicted.png:
    four-model comparison using the same plot convention.
  Figures/microbial_community_nmds_by_season.png: seasonal NMDS.

ORIGINAL NPP OUTPUT FILENAMES:
  Original npp_top50 outputs (e.g., ranger_model_performance.csv),
  ranger_hyperparameter_grid_results.csv and the legacy two-panel NPP
  figure are also retained without replacing the six-panel Figure 3.

IMPORTANT COMPARISON NOTES:
  - Seasonal models are fit on observations with non-missing season.
    Check n_training and n_test before comparing to OTU-only models.
  - All-OTU models reuse top-50 tuning parameters; they are sensitivity
    analyses, not independently tuned head-to-head comparisons.
  - Permutation importance reflects prediction, not effect direction.
  - A random 70/30 test split may overstate generalization across years.
  - rclr completion and top-50 selection precede the splitting step,
    including in the year-held-out sensitivity; this is not fully
    leakage-free external validation.
  - Class-level metabolisms are provisional; add OTU-specific literature
    evidence to Data/otu-metabolism-evidence.csv before making claims.

Number of fitted models: 8
Tuning grid: efficient
Respiration source column: EpiR_mgC_L
Runtime (minutes): 5.9
Package and R versions are recorded in Output/sessionInfo.txt.
