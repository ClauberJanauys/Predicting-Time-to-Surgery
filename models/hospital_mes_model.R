# HOSPITAL-MES - ANALISE E MODELACAO

# Executar a partir da raiz do projeto RStudio.
# Os ficheiros devem ser executados pela ordem apresentada,
# uma vez que existem dependencias entre as etapas da analise.


# Diretorio dos ficheiros de analise

pasta_analise <- "models/hospital_mes_analysis"


# 01. Preparacao dos dados

source(file.path(pasta_analise, "01_data_preparation.R"),
       print.eval = TRUE)


# 02. Analise exploratoria e correlacao

source(file.path(pasta_analise, "02_exploratory_analysis.R"),
       print.eval = TRUE)


# 03. Regressao linear simples e multipla inicial

source(file.path(pasta_analise, "03_initial_regression_models.R"),
       print.eval = TRUE)


# 04. Multicolinearidade e selecao de modelos

source(file.path(pasta_analise, "04_multicollinearity_selection.R"),
       print.eval = TRUE)


# 05. Variaveis contextuais e interacoes

source(file.path(pasta_analise, "05_contextual_variables_interactions.R"),
       print.eval = TRUE)


# 06. Analise dos residuos e pressupostos

source(file.path(pasta_analise, "06_model_assumptions.R"),
       print.eval = TRUE)


# 07. Outliers, leverage e observacoes influentes

source(file.path(pasta_analise, "07_influential_observations.R"),
       print.eval = TRUE)


# 08. Qualidade dos dados e analise de sensibilidade

source(file.path(pasta_analise, "08_data_quality_sensitivity.R"),
       print.eval = TRUE)


# 09. Transformacao da variavel resposta

source(file.path(pasta_analise, "09_response_transformation.R"),
       print.eval = TRUE)


# 10. Validacao preditiva

source(file.path(pasta_analise, "10_predictive_validation.R"),
       print.eval = TRUE)


# 11. Selecao e interpretacao do modelo final

source(file.path(pasta_analise, "11_final_model.R"),
       print.eval = TRUE)