MODEL: npp_all_otus
Response: EpiNPP_mgC_L
Predictors: 30668
Training / test observations: 224 / 97
Tuned on this dataset: FALSE
Parameters from: npp_top50
mtry: 1
min.node.size: 9
sample.fraction: 0.632
num.trees: 500
Held-out test RMSE: 0.056668
Held-out test R2: 0.57569
OOB RMSE: 0.047414

FILES IN THIS FOLDER:
  model_performance.csv: held-out and out-of-bag model evaluation
  test_set_predictions.csv: observed, predicted, residual, and sample date
  variable_importance.csv: importance of every predictor (including season)
  otu_importance_taxonomy.csv: OTU importance, taxonomy, and metabolic group
  random_forest_model.rds: fitted ranger model; readRDS() to reload
  parameters_reused_from_top50.csv: tuning values used from top-50 model

Figures are created separately by 03-figures-tables.R
