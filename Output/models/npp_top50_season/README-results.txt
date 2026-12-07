MODEL: npp_top50_season
Response: EpiNPP_mgC_L
Predictors: 51 (includes categorical season)
Training / test observations: 224 / 97
Tuned on this dataset: TRUE
Parameters from: npp_top50_season
mtry: 51
min.node.size: 9
sample.fraction: 0.55
num.trees: 500
Held-out test RMSE: 0.058347
Held-out test R2: 0.55018
OOB RMSE: 0.049614

FILES IN THIS FOLDER:
  model_performance.csv: held-out and out-of-bag model evaluation
  test_set_predictions.csv: observed, predicted, residual, and sample date
  variable_importance.csv: importance of every predictor (including season)
  otu_importance_taxonomy.csv: OTU importance, taxonomy, and metabolic group
  random_forest_model.rds: fitted ranger model; readRDS() to reload
  hyperparameter_grid_results.csv: full tuning grid and OOB RMSE
  best_hyperparameters.csv: automatically selected grid minimum
Figures are created separately by 03-figures-tables.R
