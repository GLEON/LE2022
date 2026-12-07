MODEL: respiration_all_otus
Response: EpiResp_mgC_L
Predictors: 30668
Training / test observations: 227 / 98
Tuned on this dataset: FALSE
Parameters from: respiration_top50
mtry: 36
min.node.size: 9
sample.fraction: 0.55
num.trees: 500
Held-out test RMSE: 0.0088334
Held-out test R2: 0.83998
OOB RMSE: 0.0093126

FILES IN THIS FOLDER:
  model_performance.csv: held-out and out-of-bag model evaluation
  test_set_predictions.csv: observed, predicted, residual, and sample date
  variable_importance.csv: importance of every predictor (including season)
  otu_importance_taxonomy.csv: OTU importance, taxonomy, and metabolic group
  random_forest_model.rds: fitted ranger model; readRDS() to reload
  parameters_reused_from_top50.csv: tuning values used from top-50 model

Figures are created separately by 03-figures-tables.R
