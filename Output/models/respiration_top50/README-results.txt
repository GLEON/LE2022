MODEL: respiration_top50
Response: EpiResp_mgC_L
Predictors: 50
Training / test observations: 227 / 98
Tuned on this dataset: TRUE
Parameters from: respiration_top50
mtry: 36
min.node.size: 9
sample.fraction: 0.55
num.trees: 500
Held-out test RMSE: 0.012726
Held-out test R2: 0.66784
OOB RMSE: 0.012807

FILES IN THIS FOLDER:
  model_performance.csv: held-out and out-of-bag model evaluation
  test_set_predictions.csv: observed, predicted, residual, and sample date
  variable_importance.csv: importance of every predictor (including season)
  otu_importance_taxonomy.csv: OTU importance, taxonomy, and metabolic group
  random_forest_model.rds: fitted ranger model; readRDS() to reload
  hyperparameter_grid_results.csv: full tuning grid and OOB RMSE
  best_hyperparameters.csv: automatically selected grid minimum
Figures are created separately by 03-figures-tables.R
