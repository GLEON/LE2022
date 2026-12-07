MODEL: npp_top50
Response: EpiNPP_mgC_L
Predictors: 50
Training / test observations: 224 / 97
Tuned on this dataset: TRUE
Parameters from: npp_top50
mtry: 1
min.node.size: 9
sample.fraction: 0.632
num.trees: 500
Held-out test RMSE: 0.07184
Held-out test R2: 0.31807
OOB RMSE: 0.054052

FILES IN THIS FOLDER:
  model_performance.csv: held-out and out-of-bag model evaluation
  test_set_predictions.csv: observed, predicted, residual, and sample date
  variable_importance.csv: importance of every predictor (including season)
  otu_importance_taxonomy.csv: OTU importance, taxonomy, and metabolic group
  random_forest_model.rds: fitted ranger model; readRDS() to reload
  hyperparameter_grid_results.csv: full tuning grid and OOB RMSE
  best_hyperparameters.csv: automatically selected grid minimum
Figures are created separately by 03-figures-tables.R
