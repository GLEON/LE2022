#### Lake Mendota: random forest models and cross-validation #####################

# Run 01-data-prep.R before this script. Set RUN_CROSS_VALIDATION to FALSE
# if only wanting to rerun the main random forest models

required_packages <- c("here", "dplyr", "readr", "tibble", "ranger")
missing_packages <- setdiff(required_packages, rownames(utils::installed.packages()))
if (length(missing_packages)) stop("Install missing packages: ", paste(missing_packages, collapse = ", "))

OUTPUT_DIR <- "Output"
FIGURE_DIR <- "Figures"
MODEL_OUTPUT_DIR <- here::here(OUTPUT_DIR, "models")
MODEL_FIGURE_DIR <- here::here(FIGURE_DIR, "models")
PROCESSED_DIR <- here::here(OUTPUT_DIR, "processed")
CV_DIR <- here::here(OUTPUT_DIR, "cross-validation")
for (path in c(MODEL_OUTPUT_DIR, CV_DIR)) dir.create(path, recursive = TRUE, showWarnings = FALSE)

#### Analysis settings #######################

SEED <- 123
TRAIN_PROP <- 0.70
SPLIT_METHOD <- "random"  # "random" or "year"
NTREE <- 500
RF_THREADS <- 2
RUN_PRIMARY_MODELS <- TRUE
RUN_ALL_OTU_MODELS <- TRUE
RUN_CROSS_VALIDATION <- TRUE
CV_TUNING_GRID <- "compact" # Out-of-box tuning within training years
CV_OVERWRITE <- FALSE      # Set TRUE to rerun saved folds
CV_CACHE_VERSION <- 2L    # Increase after changing the cross-validation algorithm

if (!SPLIT_METHOD %in% c("random", "year")) stop("Invalid SPLIT_METHOD.")

needed <- c("rf-input-top50.rds", "analysis-metadata.rds")
missing <- needed[!file.exists(file.path(PROCESSED_DIR, needed))]
if (length(missing)) stop("Run 01-data-prep.R first. Missing: ", paste(missing, collapse = ", "))

rf_input <- readRDS(file.path(PROCESSED_DIR, "rf-input-top50.rds"))
meta <- readRDS(file.path(PROCESSED_DIR, "analysis-metadata.rds"))
otu_predictors_top <- meta$otu_predictors_top
OTU_data_long <- meta$taxonomy
otu_means <- meta$otu_means
TOP_N_OTUS <- length(otu_predictors_top)
response_vars <- meta$response_vars

if (RUN_PRIMARY_MODELS) {
  
  #### Create training and test split for random forest models ##########################
  
  # Set seed for reproducible train/test splits and ranger models
  set.seed(SEED)
  
  # Set proportion of data for training (70% training, 30% testing)
  # TRAIN_PROP is set above
  
  # This analysis uses a random split. A year-held-out split is also used
  # to assess performance across years rather than across random dates.
  # SPLIT_METHOD is set near the start of this script.
  
  if (!SPLIT_METHOD %in% c("random", "year")) {
    stop("SPLIT_METHOD must be 'random' or 'year'.")
  }
  
  # Prepare a separate split for each response. OTU-only models retain all dates
  # with the response available.
  # Seasonal models use the same original split after omitting missing seasons.
  make_response_split <- function(response, split_seed) {
    rf_response <- rf_input |>
      dplyr::filter(is.finite(.data[[response]]))
    
    if (SPLIT_METHOD == "year") {
      rf_response <- rf_response |>
        dplyr::filter(!is.na(year))
    }
    
    if (nrow(rf_response) < 12) {
      stop("Fewer than 12 usable observations for ", response, ".")
    }
    
    set.seed(split_seed)
    
    if (SPLIT_METHOD == "year") {
      available_years <- unique(as.character(rf_response$year))
      if (length(available_years) < 3) {
        stop("At least three years are needed for year-held-out splitting.")
      }
      train_years <- sample(
        available_years,
        size = max(1, floor(TRAIN_PROP * length(available_years)))
      )
      train_index <- which(as.character(rf_response$year) %in% train_years)
    } else {
      # Reproduce the manuscript's randomly selected 70/30 train-test split.
      train_index <- sample(
        seq_len(nrow(rf_response)),
        size = floor(TRAIN_PROP * nrow(rf_response)),
        replace = FALSE
      )
    }
    
    rf_training <- rf_response[train_index, , drop = FALSE]
    rf_test <- rf_response[-train_index, , drop = FALSE]
    
    if (nrow(rf_test) < 3) {
      stop("Insufficient test observations for ", response,
           ". Consider a different SEED or split method.")
    }
    
    list(training = rf_training, test = rf_test)
  }
  
  response_vars <- c(
    npp = "EpiNPP_mgC_L",
    respiration = "EpiResp_mgC_L"
  )
  
  response_splits <- list(
    npp = make_response_split(response_vars[["npp"]], SEED),
    respiration = make_response_split(response_vars[["respiration"]], SEED + 1)
  )
  
  # Record the actual dates used for each response so that the 70/30 split
  # can be checked without manual inspection
  split_summary <- dplyr::bind_rows(lapply(names(response_splits), function(nm) {
    dplyr::bind_rows(
      response_splits[[nm]]$training |>
        dplyr::transmute(response = nm, sampledate, date, season, year,
                         dataset = "training"),
      response_splits[[nm]]$test |>
        dplyr::transmute(response = nm, sampledate, date, season, year,
                         dataset = "test")
    )
  }))
  readr::write_csv(
    split_summary,
    here::here(OUTPUT_DIR, "random_forest_training_test_dates.csv")
  )
  
  # Preserve the original training/test files for the NPP model
  rf_training <- response_splits$npp$training
  rf_test <- response_splits$npp$test
  
  readr::write_csv(
    rf_training,
    here::here(OUTPUT_DIR, "random_forest_training_data.csv")
  )
  readr::write_csv(
    rf_test,
    here::here(OUTPUT_DIR, "random_forest_test_data.csv")
  )
  
  readr::write_csv(
    response_splits$respiration$training,
    here::here(OUTPUT_DIR, "respiration_random_forest_training_data.csv")
  )
  readr::write_csv(
    response_splits$respiration$test,
    here::here(OUTPUT_DIR, "respiration_random_forest_test_data.csv")
  )
  
  #### Hyperparameter tuning using ranger #######################
  
  # Random forest performance can depend on the values of several
  # hyperparameters. Here we conduct a grid search across combinations of:
  #
  #   mtry            = number of predictor variables randomly considered
  #                     at each split
  #
  #   min.node.size   = minimum number of observations allowed in a
  #                     terminal node
  #
  #   sample.fraction = proportion of the training dataset sampled for
  #                     each tree
  #
  # For each combination, a random forest is fit using ranger and evaluated
  # using out-of-bag (OOB) root mean squared error (RMSE). The combination
  # that minimizes OOB RMSE is selected separately for each primary model.
  #
  # We use a reduced tuning grid to make a full run practical and
  # less time-intensive.
  
  # Number of decision trees to grow in the model = NTREE
  # NTREE is set near the start of this script.
  
  # Helper: fit and evaluate one random forest model with its own predictors
  fit_rf_model <- function(model_name, response, training, test, predictors,
                           tune = TRUE, fixed_parameters = NULL,
                           parameter_source = NULL) {
    
    # Save all files for this model together
    model_output_dir <- file.path(MODEL_OUTPUT_DIR, model_name)
    dir.create(model_output_dir, showWarnings = FALSE, recursive = TRUE)
    
    cat("\n", strrep("=", 65), "\n", sep = "")
    cat("Fitting model:", model_name, "| Response:", response, "\n")
    
    # Only models that use season require a season assignment
    if ("season" %in% predictors) {
      training <- training |>
        dplyr::filter(!is.na(season))
      test <- test |>
        dplyr::filter(!is.na(season))
      
      training$season <- droplevels(training$season)
      test$season <- factor(as.character(test$season),
                            levels = levels(training$season))
      
      if (nrow(training) < 12 || nrow(test) < 3 || anyNA(test$season)) {
        stop("Insufficient seasonal observations or unseen test seasons for ",
             model_name, ". Check the dates and seasonal assignments.")
      }
    }
    
    training_model <- training |>
      dplyr::select(dplyr::all_of(c(response, predictors))) |>
      as.data.frame()
    test_model <- test |>
      dplyr::select(dplyr::all_of(predictors)) |>
      as.data.frame()
    
    if (anyNA(training_model) || anyNA(test_model)) {
      stop("Model predictors contain missing values: ", model_name)
    }
    if (any(!is.finite(training_model[[response]]))) {
      stop("Response contains invalid values: ", model_name)
    }
    if ("season" %in% predictors &&
        nlevels(droplevels(training_model$season)) < 2) {
      stop("At least two training seasons are required for ", model_name)
    }
    
    n_predictors <- length(predictors)
    
    if (tune) {
      # Define candidate hyperparameter values
      # mtry doesn't exceedthe number of OTU + season predictors in this particular model
      mtry_grid <- unique(as.integer(round(
        seq(1, n_predictors, length.out = min(8, n_predictors))
      )))
      min_node_size_grid <- c(3, 5, 9)
      sample_fraction_grid <- c(0.55, 0.632, 0.80)
      
      hyper_grid <- expand.grid(
        mtry = mtry_grid,
        min_node_size = min_node_size_grid,
        sample_fraction = sample_fraction_grid,
        OOB_RMSE = NA_real_,
        status = "not_run"
      )
      
      cat("Tuning", model_name, "with", nrow(hyper_grid), "hyperparameter combinations.\n")
      
      for (i in seq_len(nrow(hyper_grid))) {
        # Each row of the tuning grid is fit automatically
        # Failed combinations are recorded
        model_i <- tryCatch(
          ranger::ranger(
            dependent.variable.name = response,
            data = training_model,
            num.trees = NTREE,
            mtry = hyper_grid$mtry[i],
            min.node.size = hyper_grid$min_node_size[i],
            sample.fraction = hyper_grid$sample_fraction[i],
            importance = "none", # importance calculated only in final model
            respect.unordered.factors = "partition",
            na.action = "na.fail",
            num.threads = RF_THREADS,
            seed = SEED
          ),
          error = function(e) e
        )
        
        if (inherits(model_i, "error")) {
          hyper_grid$status[i] <- conditionMessage(model_i)
        } else {
          hyper_grid$OOB_RMSE[i] <- sqrt(model_i$prediction.error)
          hyper_grid$status[i] <- "ok"
        }
        
        # Print progress as it runs
        if (i == 1 || i %% max(1, ceiling(nrow(hyper_grid) / 10)) == 0 ||
            i == nrow(hyper_grid)) {
          cat("  Hyperparameter combinations:", i, "/", nrow(hyper_grid), "\n")
        }
      }
      
      # The best successful combination is passed to the final model
      # The complete grid (including failures) is saved
      n_failed <- sum(!is.finite(hyper_grid$OOB_RMSE))
      if (n_failed == nrow(hyper_grid)) {
        stop("All tuning combinations failed for ", model_name,
             ". See errors in the tuning grid or inspect model inputs.")
      }
      if (n_failed > 0) {
        warning(n_failed, " tuning combinations failed for ", model_name,
                "; see status in the saved grid.")
      }
      
      hyper_grid <- hyper_grid |>
        dplyr::arrange(is.na(OOB_RMSE), OOB_RMSE)
      best_hyperparameters <- hyper_grid |>
        dplyr::filter(is.finite(OOB_RMSE)) |>
        dplyr::slice(1)
      
      cat("  Selected hyperparameters: mtry = ", best_hyperparameters$mtry,
          ", min.node.size = ", best_hyperparameters$min_node_size,
          ", sample.fraction = ", best_hyperparameters$sample_fraction,
          "; tuning OOB RMSE = ", round(best_hyperparameters$OOB_RMSE, 5),
          "\n", sep = "")
      
      # Save complete grid search results and optimal parameter combination
      readr::write_csv(
        hyper_grid,
        file.path(model_output_dir, "hyperparameter_grid_results.csv")
      )
      readr::write_csv(
        best_hyperparameters,
        file.path(model_output_dir, "best_hyperparameters.csv")
      )
      
      if (model_name == "npp_top50") {
        readr::write_csv(
          hyper_grid,
          here::here(OUTPUT_DIR, "ranger_hyperparameter_grid_results.csv")
        )
        readr::write_csv(
          best_hyperparameters,
          here::here(OUTPUT_DIR, "ranger_best_hyperparameters.csv")
        )
      }
      
    } else {
      best_hyperparameters <- fixed_parameters
      hyper_grid <- NULL
      if (is.null(best_hyperparameters)) {
        stop("Supply fixed_parameters when tune = FALSE.")
      }
      # Mark the source of fixed parameters; these were not tuned on all OTUs.
      readr::write_csv(
        best_hyperparameters,
        file.path(model_output_dir, "parameters_reused_from_top50.csv")
      )
    }
    
    #### Fit random forest model with training data ############################
    
    rf_model <- ranger::ranger(
      dependent.variable.name = response,
      data = training_model,
      num.trees = NTREE,
      mtry = min(as.integer(best_hyperparameters$mtry[1]), n_predictors),
      min.node.size = as.integer(best_hyperparameters$min_node_size[1]),
      sample.fraction = as.numeric(best_hyperparameters$sample_fraction[1]),
      importance = "permutation",
      respect.unordered.factors = "partition",
      na.action = "na.fail",
      seed = SEED,
      keep.inbag = TRUE,
      num.threads = RF_THREADS
    )
    
    print(rf_model) # Print full results
    
    # Save model object for reproducibility
    saveRDS(
      rf_model,
      file = file.path(model_output_dir, "random_forest_model.rds")
    )
    
    if (model_name == "npp_top50") {
      saveRDS(
        rf_model,
        file = here::here(OUTPUT_DIR, "ranger_top_random_forest_model.rds")
      )
    }
    
    #### Evaluate model on held-out test data ##########
    
    rf_predictions <- predict(rf_model, data = test_model)
    rf_test_results <- test |>
      dplyr::mutate(
        observed = .data[[response]],
        predicted = as.numeric(rf_predictions$predictions),
        residual = observed - predicted
      )
    rf_test_results[[paste0("predicted_", response)]] <- rf_test_results$predicted
    
    test_rmse <- sqrt(mean(rf_test_results$residual^2))
    # Predictive R2 uses the held-out mean as its reference
    test_sst <- sum((rf_test_results$observed - mean(rf_test_results$observed))^2)
    test_r2 <- if (test_sst > 0) {
      1 - sum(rf_test_results$residual^2) / test_sst
    } else {
      NA_real_
    }
    
    model_performance <- tibble::tibble(
      model = model_name,
      response = response,
      n_training = nrow(training),
      n_test = nrow(test),
      n_predictors = n_predictors,
      tuned = tune,
      tuning_grid = if (tune) "efficient" else "reused_top50",
      parameters_from = if (tune) model_name else parameter_source,
      n_tuning_combinations = if (tune) nrow(hyper_grid) else 0L,
      mtry = as.integer(best_hyperparameters$mtry[1]),
      min.node.size = as.integer(best_hyperparameters$min_node_size[1]),
      sample.fraction = as.numeric(best_hyperparameters$sample_fraction[1]),
      num.trees = NTREE,
      test_RMSE = test_rmse,
      test_R2 = test_r2,
      OOB_prediction_error = rf_model$prediction.error,
      OOB_RMSE = sqrt(rf_model$prediction.error),
      OOB_R2 = rf_model$r.squared
    )
    
    print(model_performance)
    
    readr::write_csv(
      rf_test_results,
      file.path(model_output_dir, "test_set_predictions.csv")
    )
    readr::write_csv(
      model_performance,
      file.path(model_output_dir, "model_performance.csv")
    )
    
    if (model_name == "npp_top50") {
      readr::write_csv(
        rf_test_results,
        here::here(OUTPUT_DIR, "ranger_test_set_predictions.csv")
      )
      # Preserve the original long format metrics file for the NPP-only model
      readr::write_csv(
        tibble::tibble(
          metric = c("test_RMSE", "test_R2", "OOB_prediction_error", "OOB_RMSE"),
          value = c(test_rmse, test_r2, rf_model$prediction.error,
                    sqrt(rf_model$prediction.error))
        ),
        here::here(OUTPUT_DIR, "ranger_model_performance.csv")
      )
    }
    
    #### OTU permutation importance #####################
    # Ranger setting = Permutational Importance
    
    variable_importance <- tibble::tibble(
      seqID = names(rf_model$variable.importance),
      perm_importance = as.numeric(rf_model$variable.importance)
    ) |>
      dplyr::arrange(dplyr::desc(perm_importance))
    
    readr::write_csv(
      variable_importance,
      file.path(model_output_dir, "variable_importance.csv")
    )
    
    if (model_name == "npp_top50") {
      readr::write_csv(
        variable_importance |>
          dplyr::rename(OTU = seqID),
        here::here(OUTPUT_DIR, "ranger_variable_importance.csv")
      )
    }
    
    # Keep season importance in the complete table
    variable_importance_otus <- variable_importance |>
      dplyr::filter(seqID != "season")
    
    #### OTU variable importance and taxonomic classifications ################
    
    otu_importance <- variable_importance_otus |>
      dplyr::left_join(
        OTU_data_long |>
          dplyr::select(seqID, phylum, class, order,
                        dplyr::any_of(c("family", "genus", "species"))) |>
          dplyr::distinct(seqID, .keep_all = TRUE),
        by = "seqID"
      )
    
    # Create microbial metabolism traits lookup table
    metab_traits <- tibble::tribble(
      ~class, ~Metabolism,
      "Gammaproteobacteria", "Chemoheterotrophy / Chemoautotrophy",
      "Actinobacteria",      "Chemoheterotrophy",
      "Bacteroidia",         "Chemoheterotrophy",
      "Cyanobacteriia",      "Photoautotrophy",
      "Planctomycetes",      "Chemoautotrophy",
      "Acidimicrobiia",      "Chemoheterotrophy",
      "Alphaproteobacteria", "Chemoheterotrophy",
      "Bacilli",             "Chemoheterotrophy",
      "Polyangia",           "Chemoheterotrophy",
      "Kapabacteria",        "Chemoheterotrophy",
      "Verrucomicrobiae",    "Unclassified",
      "unclassified.",       "Unclassified"
    )
    
    otu_importance <- otu_importance |>
      dplyr::left_join(metab_traits, by = "class") |>
      dplyr::mutate(Metabolism = dplyr::coalesce(Metabolism, "Unclassified"))
    
    readr::write_csv(
      otu_importance,
      file.path(model_output_dir, "otu_importance_taxonomy.csv")
    )
    
    # A short results guide accompanies every model and identifies its outputs.
    model_readme <- c(
      paste0("MODEL: ", model_name),
      paste0("Response: ", response),
      paste0("Predictors: ", n_predictors,
             if ("season" %in% predictors) " (includes categorical season)" else ""),
      paste0("Training / test observations: ", nrow(training), " / ", nrow(test)),
      paste0("Tuned on this dataset: ", tune),
      paste0("Parameters from: ", if (tune) model_name else parameter_source),
      paste0("mtry: ", as.integer(best_hyperparameters$mtry[1])),
      paste0("min.node.size: ", as.integer(best_hyperparameters$min_node_size[1])),
      paste0("sample.fraction: ", as.numeric(best_hyperparameters$sample_fraction[1])),
      paste0("num.trees: ", NTREE),
      paste0("Held-out test RMSE: ", signif(test_rmse, 5)),
      paste0("Held-out test R2: ", signif(test_r2, 5)),
      paste0("OOB RMSE: ", signif(sqrt(rf_model$prediction.error), 5)),
      "",
      "FILES IN THIS FOLDER:",
      "  model_performance.csv: held-out and out-of-bag model evaluation",
      "  test_set_predictions.csv: observed, predicted, residual, and sample date",
      "  variable_importance.csv: importance of every predictor (including season)",
      "  otu_importance_taxonomy.csv: OTU importance, taxonomy, and metabolic group",
      "  random_forest_model.rds: fitted ranger model; readRDS() to reload",
      if (tune) "  hyperparameter_grid_results.csv: full tuning grid and OOB RMSE" else
        "  parameters_reused_from_top50.csv: tuning values used from top-50 model",
      if (tune) "  best_hyperparameters.csv: automatically selected grid minimum" else "",
      "Figures are created separately by 03-figures-tables.R"
    )
    writeLines(model_readme, con = file.path(model_output_dir, "README-results.txt"))
    
    cat("Finished", model_name, "| test RMSE:", signif(test_rmse, 4),
        "| test R2:", signif(test_r2, 4), "\n")
    
    list(
      model = rf_model,
      best_hyperparameters = best_hyperparameters,
      hyper_grid = hyper_grid,
      test_results = rf_test_results,
      model_performance = model_performance,
      variable_importance = variable_importance,
      otu_importance = otu_importance,
      model_output_dir = model_output_dir
    )
  }
  
  #### Fit NPP and respiration models with and without season ###################
  
  # Main models use the same training and testing observations
  # Season is included as a categorical (factor) predictor
  
  rf_models <- list()
  
  rf_models$npp_top50 <- fit_rf_model(
    model_name = "npp_top50",
    response = response_vars[["npp"]],
    training = response_splits$npp$training,
    test = response_splits$npp$test,
    predictors = otu_predictors_top
  )
  
  rf_models$respiration_top50 <- fit_rf_model(
    model_name = "respiration_top50",
    response = response_vars[["respiration"]],
    training = response_splits$respiration$training,
    test = response_splits$respiration$test,
    predictors = otu_predictors_top
  )
  
  rf_models$npp_top50_season <- fit_rf_model(
    model_name = "npp_top50_season",
    response = response_vars[["npp"]],
    training = response_splits$npp$training,
    test = response_splits$npp$test,
    predictors = c(otu_predictors_top, "season")
  )
  
  rf_models$respiration_top50_season <- fit_rf_model(
    model_name = "respiration_top50_season",
    response = response_vars[["respiration"]],
    training = response_splits$respiration$training,
    test = response_splits$respiration$test,
    predictors = c(otu_predictors_top, "season")
  )
  
  rf_models$npp_season_only <- fit_rf_model(
    model_name = "npp_season_only",
    response = response_vars[["npp"]],
    training = response_splits$npp$training,
    test = response_splits$npp$test,
    predictors = "season"
  )
  
  rf_models$respiration_season_only <- fit_rf_model(
    model_name = "respiration_season_only",
    response = response_vars[["respiration"]],
    training = response_splits$respiration$training,
    test = response_splits$respiration$test,
    predictors = "season"
  )
  
  # Retain names of the main NPP objects
  rf_top <- rf_models$npp_top50$model
  rf_test_results <- rf_models$npp_top50$test_results
  model_performance <- rf_models$npp_top50$model_performance
  otu_importance <- rf_models$npp_top50$otu_importance
  
  # A single combined comparison table is assembled at the end of the script
  
  #### Compare top OTUs associated with NPP and respiration ####################
  
  # test whether OTUs important for NPP prediction are also important for
  # respiration prediction
  importance_comparison <- dplyr::full_join(
    rf_models$npp_top50$otu_importance |>
      dplyr::select(seqID, importance_npp = perm_importance),
    rf_models$respiration_top50$otu_importance |>
      dplyr::select(seqID, importance_respiration = perm_importance),
    by = "seqID"
  ) |>
    dplyr::left_join(
      OTU_data_long |>
        dplyr::select(seqID, phylum, class, order,
                      dplyr::any_of(c("family", "genus", "species"))) |>
        dplyr::distinct(seqID, .keep_all = TRUE),
      by = "seqID"
    )
  
  readr::write_csv(
    importance_comparison,
    here::here(OUTPUT_DIR, "npp_respiration_otu_importance_comparison.csv")
  )
  
  #### Supplementary analysis: Random forest models with all OTUs ########################
  
  # Compare the top-50 OTU models with models incorporating all OTUs,
  # separately for NPP and respiration
  # RUN_ALL_OTU_MODELS is set near the start of this script
  
  # Use the transformed all-OTU data saved by Script 01
  if (RUN_ALL_OTU_MODELS) {
    if (!file.exists(file.path(PROCESSED_DIR, "rf-input-all-otus.rds")))
      stop("Run 01-data-prep.R with RUN_ALL_OTU_PREP = TRUE.")
    rf_input_all <- readRDS(file.path(PROCESSED_DIR, "rf-input-all-otus.rds"))
    otu_predictors_all <- setdiff(names(rf_input_all),
                                  c("sampledate", "date", "EpiNPP_mgC_L",
                                    "EpiResp_mgC_L", "season", "year"))
    
    for (response_name in names(response_vars)) {
      response <- response_vars[[response_name]]
      original_split <- response_splits[[response_name]]
      
      # Use the same training and test dates as the top-50 model
      rf_training_all <- rf_input_all |>
        dplyr::semi_join(original_split$training |> dplyr::select(date), by = "date")
      rf_test_all <- rf_input_all |>
        dplyr::semi_join(original_split$test |> dplyr::select(date), by = "date")
      
      if (!setequal(rf_training_all$date, original_split$training$date) ||
          !setequal(rf_test_all$date, original_split$test$date)) {
        stop("All-OTU and top-50 models do not share the same dates for ", response_name)
      }
      
      rf_models[[paste0(response_name, "_all_otus")]] <- fit_rf_model(
        model_name = paste0(response_name, "_all_otus"),
        response = response,
        training = rf_training_all,
        test = rf_test_all,
        predictors = otu_predictors_all,
        tune = FALSE,
        fixed_parameters = rf_models[[paste0(response_name, "_top50")]]$best_hyperparameters,
        parameter_source = paste0(response_name, "_top50")
      )
    }
    
    # Retain the original name for the all-OTU NPP model
    rf_all <- rf_models$npp_all_otus$model
    
    # Compare abundance and prevalence of OTUs ranked highly in each model
    all_otu_importance_summary <- rf_models$npp_all_otus$otu_importance |>
      dplyr::left_join(
        otu_means |>
          dplyr::select(seqID, mean_relative_abundance, prevalence),
        by = "seqID"
      )
    
    top20_all <- all_otu_importance_summary |>
      dplyr::slice_max(perm_importance, n = 20, with_ties = FALSE) |>
      dplyr::mutate(model = "All OTUs")
    
    top20_top50 <- rf_models$npp_top50$otu_importance |>
      dplyr::left_join(
        otu_means |>
          dplyr::select(seqID, mean_relative_abundance, prevalence),
        by = "seqID"
      ) |>
      dplyr::slice_max(perm_importance, n = 20, with_ties = FALSE) |>
      dplyr::mutate(model = "Top 50 OTUs")
    
    comparison_abundance <- dplyr::bind_rows(top20_all, top20_top50) |>
      dplyr::group_by(model) |>
      dplyr::summarise(
        mean_abundance = mean(mean_relative_abundance),
        median_abundance = median(mean_relative_abundance),
        mean_prevalence = mean(prevalence),
        .groups = "drop"
      )
    
    print(comparison_abundance)
    readr::write_csv(
      comparison_abundance,
      here::here(OUTPUT_DIR, "all_otu_top50_importance_abundance_comparison.csv")
    )
    
    rm(rf_input_all)
    invisible(gc())
  }
  
  #### Summarize all models and automatically save results ################################################
  
  # Results from every model are combined here
  # individual model files are saved in Output/models/<model name>/.
  model_comparison <- dplyr::bind_rows(
    lapply(rf_models, function(x) x$model_performance)
  ) |>
    dplyr::arrange(response, model)
  
  best_hyperparameters_summary <- model_comparison |>
    dplyr::select(
      model, response, tuned, tuning_grid, parameters_from,
      n_tuning_combinations, mtry, min.node.size, sample.fraction,
      num.trees, n_training, n_test
    )
  
  # Every held-out prediction is retained with model and sampling date
  all_test_predictions <- dplyr::bind_rows(
    lapply(names(rf_models), function(model_name) {
      rf_models[[model_name]]$test_results |>
        dplyr::select(dplyr::any_of(c(
          "sampledate", "date", "season", "year", "observed", "predicted", "residual"
        ))) |>
        dplyr::mutate(
          model = model_name,
          response = rf_models[[model_name]]$model_performance$response,
          .before = 1
        )
    })
  )
  
  # Combine variable importance from all models
  all_variable_importance <- dplyr::bind_rows(
    lapply(names(rf_models), function(model_name) {
      rf_models[[model_name]]$variable_importance |>
        dplyr::mutate(
          model = model_name,
          response = rf_models[[model_name]]$model_performance$response,
          predictor_type = dplyr::if_else(seqID == "season", "season", "OTU"),
          importance_rank = dplyr::row_number(),
          .before = 1
        )
    })
  )
  
  # Metadata is matched to the complete predictor importance table
  all_variable_importance <- all_variable_importance |>
    dplyr::left_join(
      OTU_data_long |>
        dplyr::select(seqID, phylum, class, order,
                      dplyr::any_of(c("family", "genus", "species"))) |>
        dplyr::distinct(seqID, .keep_all = TRUE),
      by = "seqID"
    )
  
  readr::write_csv(
    model_comparison,
    here::here(OUTPUT_DIR, "random_forest_model_comparison.csv")
  )
  readr::write_csv(
    best_hyperparameters_summary,
    here::here(OUTPUT_DIR, "random_forest_best_hyperparameters_summary.csv")
  )
  readr::write_csv(
    all_test_predictions,
    here::here(OUTPUT_DIR, "random_forest_all_test_predictions.csv")
  )
  readr::write_csv(
    all_variable_importance,
    here::here(OUTPUT_DIR, "random_forest_all_variable_importance.csv")
  )
  
  # Keep a smaller table containing just the top 20 OTUs from each model
  # Season-only models have no OTU predictors and are excluded here
  top20_otu_importance_all_models <- dplyr::bind_rows(
    lapply(names(rf_models), function(model_name) {
      rf_models[[model_name]]$otu_importance |>
        dplyr::slice_max(
          order_by = perm_importance,
          n = 20,
          with_ties = FALSE
        ) |>
        dplyr::mutate(
          model = model_name,
          response = rf_models[[model_name]]$model_performance$response,
          importance_rank = dplyr::row_number(dplyr::desc(perm_importance)),
          .before = 1
        )
    })
  )
  readr::write_csv(
    top20_otu_importance_all_models,
    here::here(OUTPUT_DIR, "random_forest_top20_otu_importance_by_model.csv")
  )
  
  # Calculate how much the seasonal predictor improved prediction relative to
  # the OTU-only model
  season_comparison <- dplyr::bind_rows(
    lapply(names(response_vars), function(response_name) {
      base <- rf_models[[paste0(response_name, "_top50")]]
      seasonal <- rf_models[[paste0(response_name, "_top50_season")]]
      season_only <- rf_models[[paste0(response_name, "_season_only")]]
      
      same_test_dates <- setequal(base$test_results$date,
                                  seasonal$test_results$date)
      # The original split contains unique dates, so compare the saved training
      # dates directly
      base_training_dates <- response_splits[[response_name]]$training$date
      seasonal_training_dates <- base_training_dates[
        !is.na(response_splits[[response_name]]$training$season)
      ]
      same_training_dates <- setequal(base_training_dates,
                                      seasonal_training_dates)
      
      tibble::tibble(
        response = response_name,
        n_test_top50 = base$model_performance$n_test,
        n_test_with_season = seasonal$model_performance$n_test,
        identical_test_dates = same_test_dates,
        identical_training_dates = same_training_dates,
        OTU_only_test_RMSE = base$model_performance$test_RMSE,
        OTU_and_season_test_RMSE = seasonal$model_performance$test_RMSE,
        season_only_test_RMSE = season_only$model_performance$test_RMSE,
        RMSE_improvement_with_season = if (same_test_dates && same_training_dates)
          base$model_performance$test_RMSE - seasonal$model_performance$test_RMSE
        else NA_real_,
        OTU_only_test_R2 = base$model_performance$test_R2,
        OTU_and_season_test_R2 = seasonal$model_performance$test_R2,
        season_only_test_R2 = season_only$model_performance$test_R2,
        R2_improvement_with_season = if (same_test_dates && same_training_dates)
          seasonal$model_performance$test_R2 - base$model_performance$test_R2
        else NA_real_
      )
    })
  )
  readr::write_csv(
    season_comparison,
    here::here(OUTPUT_DIR, "random_forest_season_comparison.csv")
  )
  
  # Summarize the supplementary comparisons separately
  # hyperparameters are reused from top-50 models
  if (RUN_ALL_OTU_MODELS) {
    all_otu_comparison <- dplyr::bind_rows(
      lapply(names(response_vars), function(response_name) {
        base <- rf_models[[paste0(response_name, "_top50")]]
        full <- rf_models[[paste0(response_name, "_all_otus")]]
        tibble::tibble(
          response = response_name,
          n_otus_top50 = base$model_performance$n_predictors,
          n_otus_all = full$model_performance$n_predictors,
          identical_test_dates = setequal(base$test_results$date,
                                          full$test_results$date),
          top50_test_RMSE = base$model_performance$test_RMSE,
          all_otus_test_RMSE = full$model_performance$test_RMSE,
          top50_test_R2 = base$model_performance$test_R2,
          all_otus_test_R2 = full$model_performance$test_R2,
          all_otu_parameters_reused_from = paste0(response_name, "_top50")
        )
      })
    )
    readr::write_csv(
      all_otu_comparison,
      here::here(OUTPUT_DIR, "random_forest_all_otus_comparison.csv")
    )
  }
  
  cat("\nModel fitting complete. Results saved under: ", here::here(OUTPUT_DIR), "\n", sep = "")
  
}

#### Leave-one-year-out cross-validation ########################################

# Each year is held out once. Hyperparameters are tuned on the other years.
# The rclr matrix was completed across all dates in Script 01, so
# this checks transfer across years
if (RUN_CROSS_VALIDATION) {
  if (CV_TUNING_GRID != "compact") stop("CV_TUNING_GRID must be 'compact'.")
  dir.create(file.path(CV_DIR, "folds"), recursive = TRUE, showWarnings = FALSE)
  cv_models <- c("npp_top50", "npp_season_only", "npp_top50_season",
                 "respiration_top50", "respiration_season_only", "respiration_top50_season")
  years <- sort(unique(as.character(stats::na.omit(rf_input$year))))
  if (length(years) < 3) stop("Cross-validation needs at least three years.")
  # Hash the prepared input and settings to prevent mixing incompatible folds
  input_md5 <- as.character(tools::md5sum(file.path(PROCESSED_DIR, "rf-input-top50.rds")))
  cv_signature <- paste(input_md5, SEED, NTREE, CV_TUNING_GRID,
                        CV_CACHE_VERSION, sep = "-")
  
  fit_cv_fold <- function(model_name, held_out_year) {
    # Keep a  record of where a fold stops if something fails
    stage <- "prepare data"
    tryCatch({
      response_name <- if (startsWith(model_name, "npp_")) "npp" else "respiration"
      response <- unname(response_vars[response_name])
      if (length(response) != 1L || is.na(response)) {
        stop("Expected one response column for ", model_name)
      }
      
      predictors <- if (endsWith(model_name, "season_only")) {
        "season"
      } else if (endsWith(model_name, "top50_season")) {
        c(otu_predictors_top, "season")
      } else {
        otu_predictors_top
      }
      predictors <- unique(as.character(predictors))
      
      # Use plain dataframe subsetting
      dat <- as.data.frame(rf_input)
      needed_cols <- c(response, predictors, "year", "date", "sampledate", "season")
      missing_cols <- setdiff(needed_cols, names(dat))
      if (length(missing_cols)) {
        stop("Missing columns: ", paste(missing_cols, collapse = ", "))
      }
      dat <- dat[is.finite(dat[[response]]) & !is.na(dat$year), , drop = FALSE]
      if ("season" %in% predictors) {
        dat <- dat[!is.na(dat$season), , drop = FALSE]
      }
      train <- dat[as.character(dat$year) != held_out_year, , drop = FALSE]
      test <- dat[as.character(dat$year) == held_out_year, , drop = FALSE]
      if (nrow(train) < 12L || nrow(test) < 1L) return(NULL)
      
      if ("season" %in% predictors) {
        train$season <- droplevels(factor(train$season))
        test$season <- factor(as.character(test$season), levels = levels(train$season))
        if (anyNA(test$season)) {
          stop("A test season is absent from training: ", model_name,
               " / ", held_out_year)
        }
      }
      training <- train[, c(response, predictors), drop = FALSE]
      test_data <- test[, predictors, drop = FALSE]
      if (anyNA(training) || anyNA(test_data)) stop("Missing values in CV predictors.")
      if (!is.numeric(training[[response]])) stop("CV response must be numeric.")
      
      stage <- "set up tuning"
      n_predictors <- length(predictors)
      mtry_candidates <- unique(pmin(
        n_predictors,
        c(1L, max(1L, floor(sqrt(n_predictors))),
          max(1L, floor(n_predictors / 2)), n_predictors)
      ))
      tuning <- expand.grid(
        mtry = mtry_candidates,
        min_node_size = c(3L, 9L),
        sample_fraction = c(0.632, 0.80),
        OOB_RMSE = NA_real_,
        status = "not_run"
      )
      fold_seed <- SEED + match(held_out_year, years)
      
      stage <- "tune ranger"
      for (i in seq_len(nrow(tuning))) {
        fitted <- tryCatch(
          ranger::ranger(
            dependent.variable.name = response,
            data = training,
            num.trees = NTREE,
            mtry = as.integer(tuning$mtry[i]),
            min.node.size = as.integer(tuning$min_node_size[i]),
            sample.fraction = as.numeric(tuning$sample_fraction[i]),
            importance = "none",
            respect.unordered.factors = "partition",
            num.threads = RF_THREADS,
            seed = fold_seed
          ),
          error = function(e) e
        )
        if (inherits(fitted, "error")) {
          tuning$status[i] <- conditionMessage(fitted)
        } else {
          tuning$OOB_RMSE[i] <- sqrt(fitted$prediction.error)
          tuning$status[i] <- "ok"
        }
        if (i %% 4L == 0L || i == nrow(tuning)) {
          cat("  CV tuning:", i, "/", nrow(tuning), "\n")
        }
      }
      
      # Save the grid even if all combinations fail
      tuning_dir <- file.path(CV_DIR, "tuning")
      dir.create(tuning_dir, recursive = TRUE, showWarnings = FALSE)
      tuning_file <- file.path(tuning_dir, paste0(model_name, "-", held_out_year, ".csv"))
      readr::write_csv(tuning, tuning_file)
      valid <- which(is.finite(tuning$OOB_RMSE))
      if (!length(valid)) {
        stop("All CV tuning combinations failed. See ", tuning_file,
             ". First error: ", tuning$status[1])
      }
      best <- tuning[valid[which.min(tuning$OOB_RMSE[valid])], , drop = FALSE]
      
      stage <- "fit final ranger model"
      final <- ranger::ranger(
        dependent.variable.name = response,
        data = training,
        num.trees = NTREE,
        mtry = as.integer(best$mtry[1]),
        min.node.size = as.integer(best$min_node_size[1]),
        sample.fraction = as.numeric(best$sample_fraction[1]),
        importance = "none",
        respect.unordered.factors = "partition",
        num.threads = RF_THREADS,
        seed = fold_seed
      )
      
      stage <- "predict held-out year"
      predicted <- as.numeric(predict(final, data = test_data)$predictions)
      observed <- as.numeric(test[[response]])
      if (length(predicted) != nrow(test)) stop("Prediction count does not match test rows.")
      
      stage <- "save fold results"
      predictions <- tibble::tibble(
        model = model_name, response = response, held_out_year = held_out_year,
        date = test$date, sampledate = test$sampledate,
        season = as.character(test$season),
        observed = observed, predicted = predicted,
        residual = observed - predicted
      )
      list(
        signature = cv_signature,
        predictions = predictions,
        parameters = tibble::tibble(
          model = model_name, year = held_out_year,
          n_train = nrow(train), n_test = nrow(test),
          mtry = best$mtry[1], min.node.size = best$min_node_size[1],
          sample.fraction = best$sample_fraction[1],
          OOB_RMSE = best$OOB_RMSE[1]
        )
      )
    }, error = function(e) {
      stop("CV failed for ", model_name, " / ", held_out_year,
           " at stage '", stage, "': ", conditionMessage(e),
           call. = FALSE)
    })
  }
  
  fold_results <- list()
  for (model_name in cv_models) {
    for (held_out_year in years) {
      cache <- file.path(CV_DIR, "folds", paste0(model_name, "-", held_out_year, ".rds"))
      cached <- if (file.exists(cache) && !CV_OVERWRITE) readRDS(cache) else NULL
      if (!is.null(cached) && identical(cached$signature, cv_signature)) {
        result <- cached
        cat("Using saved CV fold:", model_name, held_out_year, "\n")
      } else {
        cat("Fitting CV fold:", model_name, held_out_year, "\n")
        result <- fit_cv_fold(model_name, held_out_year)
        if (!is.null(result)) saveRDS(result, cache)
      }
      if (!is.null(result)) fold_results[[paste(model_name, held_out_year, sep = "-")]] <- result
    }
  }
  
  cv_predictions <- dplyr::bind_rows(lapply(fold_results, `[[`, "predictions"))
  cv_parameters <- dplyr::bind_rows(lapply(fold_results, `[[`, "parameters"))
  metrics <- function(dat) {
    sse <- sum((dat$observed - dat$predicted)^2)
    sst <- sum((dat$observed - mean(dat$observed))^2)
    tibble::tibble(n_test = nrow(dat), test_RMSE = sqrt(sse / nrow(dat)),
                   test_R2 = if (sst > 0) 1 - sse / sst else NA_real_)
  }
  cv_performance <- cv_predictions |>
    dplyr::group_by(model, response) |>
    dplyr::group_modify(~ metrics(.x)) |>
    dplyr::ungroup()
  cv_by_year <- cv_predictions |>
    dplyr::group_by(model, response, held_out_year) |>
    dplyr::group_modify(~ metrics(.x)) |>
    dplyr::ungroup()
  # A year is represented once in each response/model's pooled predictions
  readr::write_csv(cv_predictions, file.path(CV_DIR, "cross-validation-predictions.csv"))
  readr::write_csv(cv_parameters, file.path(CV_DIR, "cross-validation-hyperparameters.csv"))
  readr::write_csv(cv_performance, file.path(CV_DIR, "cross-validation-performance.csv"))
  readr::write_csv(cv_by_year, file.path(CV_DIR, "cross-validation-by-year.csv"))
  print(cv_performance)
}

writeLines(capture.output(sessionInfo()), here::here(OUTPUT_DIR, "sessionInfo-models.txt"))
cat("\nModel analysis complete. Run 03-figures-tables.R for figures and the OTU table.\n")
