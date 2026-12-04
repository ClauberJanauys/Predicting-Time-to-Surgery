# HOSPITAL-MES: ANALISE E MODELACAO

# Diretorio dos ficheiros de analise

pasta_analise <- "models/hospital_mes_analysis"

# Execucao sequencial da analise

source(file.path(pasta_analise, "01_data_preparation.R"),
       print.eval = TRUE)

source(file.path(pasta_analise, "02_exploratory_analysis.R"),
       print.eval = TRUE)

source(file.path(pasta_analise, "03_initial_regression_models.R"),
       print.eval = TRUE)

source(file.path(pasta_analise, "04_multicollinearity_selection.R"),
       print.eval = TRUE)

source(file.path(pasta_analise, "05_contextual_variables_interactions.R"),
       print.eval = TRUE)

source(file.path(pasta_analise, "06_model_assumptions.R"),
       print.eval = TRUE)

source(file.path(pasta_analise, "07_influential_observations.R"),
       print.eval = TRUE)

source(file.path(pasta_analise, "08_data_quality_sensitivity.R"),
       print.eval = TRUE)

source(file.path(pasta_analise, "09_response_transformation.R"),
       print.eval = TRUE)

source(file.path(pasta_analise, "10_predictive_validation.R"),
       print.eval = TRUE)

source(file.path(pasta_analise, "11_final_model.R"),
       print.eval = TRUE)