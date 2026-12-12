# 11. VALIDACAO PREDITIVA

# Filtragem e smearing calculados dentro de cada treino. GLS marginal.

# Comparar AIC REML apenas entre GLS com mesmos efeitos fixos, resposta e amostra.

# 23 procedimentos, 119 previsoes; selecao retrospectiva.

library(nlme)

library(car)

library(lmtest)

library(ggplot2)

# 11.1. Preparacao e especificacoes

anos_validacao <- c(2022, 2023)

formula_original <- Y ~ regiao + tempo_num + mes_fator + covid + regiao * pos2021

formula_log <- update(formula_original, log(Y) ~ .)

formula_log1p <- update(formula_original, log1p(Y) ~ .)

base_validacao <- base[order(base$regiao, base$tempo_num), ]

stopifnot(all(is.finite(base_validacao$Y)), all(base_validacao$Y > 0),
  !anyDuplicated(base_validacao[, c("regiao", "tempo_num")]))

# 11.2. Filtragem (metricas definidas no modulo 03)

filtrar_outliers <- function(amostra) {
  m <- lm(formula_original, data = amostra, na.action = na.fail)

  stopifnot(m$rank == length(coef(m)))

  amostra[abs(rstandard(m)) < 3, , drop = FALSE]
}

# 11.3. Modelos de regressao linear

ajustar_modelos_lm <- function(amostra, amostra_filtrada = filtrar_outliers(amostra)) {
  modelos <- list(
    Modelo0 = lm(Y ~ regiao + tempo_num + mes_fator, data = amostra),
    Parcimonioso = lm(formula_original, data = amostra),
    Parcimonioso_sem_covid = lm(update(formula_original, . ~ . - covid), data = amostra),
    Log = lm(formula_log, data = amostra),
    Log1p = lm(formula_log1p, data = amostra),
    Log_sem_covid = lm(update(formula_log, . ~ . - covid), data = amostra),
    Original_filtrado = lm(formula_original, data = amostra_filtrada),
    Log_filtrado = lm(formula_log, data = amostra_filtrada),
    Log1p_filtrado = lm(formula_log1p, data = amostra_filtrada))

  stopifnot(all(sapply(modelos, function(m) m$rank == length(coef(m)))))

  modelos
}

# 11.4. Estruturas GLS (mesma resposta log e amostra completa)

especificacoes_gls <- c("GLS_varIdent", "GLS_AR1", "GLS_combinado")

ajustar_gls <- function(amostra, nome) {
  switch(nome,
    GLS_varIdent = gls(formula_log, data = amostra,
      weights = varIdent(form = ~ 1 | regiao), method = "REML", na.action = na.fail),
    GLS_AR1 = gls(formula_log, data = amostra,
      correlation = corAR1(form = ~ tempo_num | regiao), method = "REML", na.action = na.fail),
    GLS_combinado = gls(formula_log, data = amostra,
      correlation = corAR1(form = ~ tempo_num | regiao),
      weights = varIdent(form = ~ 1 | regiao), method = "REML", na.action = na.fail),
    stop("Estrutura GLS desconhecida"))
}

ajustar_modelos_gls <- function(amostra) {
  setNames(lapply(especificacoes_gls, function(nome) ajustar_gls(amostra, nome)),
    especificacoes_gls)
}

# 11.5. Previsoes na escala original da resposta

tipo_resposta <- function(modelo) {
  resposta <- paste(deparse(formula(modelo)[[2]]), collapse = "")

  if (resposta == "log(Y)") return("log")

  if (resposta == "log1p(Y)") return("log1p")

  "original"
}

prever_modelo <- function(modelo, amostra, novos_dados, correcao = "global") {
  previsto <- as.numeric(predict(modelo, newdata = novos_dados))

  tipo <- tipo_resposta(modelo)

  if (tipo == "original") return(previsto)

  if (inherits(modelo, "gls")) {
    residuos_m <- residuals(modelo, type = "response")

    regioes_m <- amostra$regiao

    stopifnot(nobs(modelo) == nrow(amostra))
  } else {
    residuos_m <- residuals(modelo)

    regioes_m <- model.frame(modelo)$regiao
  }

  stopifnot(length(residuos_m) == length(regioes_m))

  fator <- switch(correcao,
    nenhuma = 1,
    global = mean(exp(residuos_m)),
    regional = {
      fatores <- tapply(exp(residuos_m), regioes_m, mean)
      unname(fatores[as.character(novos_dados$regiao)])
    }, stop("Correcao desconhecida"))

  if (tipo == "log") exp(previsto) * fator else exp(previsto) * fator - 1
}

# 11.6. Modelos de referencia

prever_referencias <- function(amostra, validacao) {
  media_global <- rep(mean(amostra$Y), nrow(validacao))

  medias_regiao <- tapply(amostra$Y, amostra$regiao, mean)

  media_regional <- unname(medias_regiao[as.character(validacao$regiao)])

  indices <- match(paste(validacao$regiao, validacao$tempo_num - 12, sep = "|"),
    paste(amostra$regiao, amostra$tempo_num, sep = "|"))

  seasonal_naive <- amostra$Y[indices]

  omissos <- is.na(seasonal_naive)

  seasonal_naive[omissos] <- media_regional[omissos]

  cat("Seasonal naive - substituicoes por omissao:", sum(omissos), "\n")

  list(Media_global = media_global, Media_regional = media_regional,
    Seasonal_naive = seasonal_naive)
}

# 11.7. Validacao temporal com janela crescente

lista_previsoes <- resumo_amostras <- falhas_gls <- list()

for (ano_validacao in anos_validacao) {
  amostra <- base_validacao[base_validacao$ano_num < ano_validacao, , drop = FALSE]

  validacao <- base_validacao[base_validacao$ano_num == ano_validacao, , drop = FALSE]

  stopifnot(nrow(amostra) > 0, nrow(validacao) > 0,
    all(amostra$ano_num < ano_validacao), all(validacao$ano_num == ano_validacao),
    length(unique(amostra$regiao)) == 5, length(unique(amostra$mes_fator)) == 12,
    length(unique(amostra$covid)) == 2, length(unique(amostra$pos2021)) == 2)

  amostra_filtrada <- filtrar_outliers(amostra)

  resumo_amostras[[as.character(ano_validacao)]] <- data.frame(Ano = ano_validacao,
    N_treino = nrow(amostra), N_filtrado = nrow(amostra_filtrada),
    N_excluido = nrow(amostra) - nrow(amostra_filtrada), N_validacao = nrow(validacao))

  previsoes <- prever_referencias(amostra, validacao)

  modelos_lm <- ajustar_modelos_lm(amostra, amostra_filtrada)

  for (nome in names(modelos_lm)) {
    modelo <- modelos_lm[[nome]]

    previsoes[[nome]] <- prever_modelo(modelo, amostra, validacao, "global")

    if (tipo_resposta(modelo) != "original") {
      previsoes[[paste0(nome, "_smearing_regional")]] <-
        prever_modelo(modelo, amostra, validacao, "regional")
    }
  }

  for (nome in especificacoes_gls) {
    resultado_gls <- tryCatch({
      modelo <- ajustar_gls(amostra, nome)
      list(global = prever_modelo(modelo, amostra, validacao, "global"),
        regional = prever_modelo(modelo, amostra, validacao, "regional"))
    }, error = function(e) {
      falhas_gls[[paste(ano_validacao, nome)]] <<- conditionMessage(e)
      NULL
    })

    if (is.null(resultado_gls)) next

    previsoes[[nome]] <- resultado_gls$global

    previsoes[[paste0(nome, "_smearing_regional")]] <- resultado_gls$regional
  }

  stopifnot(all(sapply(previsoes, function(x) length(x) == nrow(validacao) && all(is.finite(x)))))

  lista_previsoes[[as.character(ano_validacao)]] <- do.call(rbind,
    lapply(names(previsoes), function(nome) data.frame(Modelo = nome, Ano = ano_validacao,
      id = validacao$id, Regiao = validacao$regiao, Mes = validacao$mes_num,
      Tempo = validacao$tempo_num, Real = validacao$Y, Previsto = as.numeric(previsoes[[nome]]))))
}

tabela_amostras <- do.call(rbind, resumo_amostras)

print(tabela_amostras)

print(falhas_gls)

# 11.8. Verificar comparabilidade

previsoes_validacao <- do.call(rbind, lista_previsoes)

previsoes_validacao$Erro <- previsoes_validacao$Real - previsoes_validacao$Previsto

cobertura_validacao <- table(previsoes_validacao$Modelo, previsoes_validacao$Ano)

print(cobertura_validacao)

n_esperado <- tabela_amostras$N_validacao[match(colnames(cobertura_validacao),
  as.character(tabela_amostras$Ano))]

modelos_completos <- rownames(cobertura_validacao)[apply(cobertura_validacao, 1,
  function(x) all(x == n_esperado))]

previsoes_completas <- subset(previsoes_validacao, Modelo %in% modelos_completos)

if (length(falhas_gls) || length(modelos_completos) != 23L)

  stop("Validacao incompleta: investigar falhas antes de selecionar o modelo.")

chaves_esperadas <- sort(as.character(base_validacao$id[base_validacao$ano_num %in% anos_validacao]))

stopifnot(length(modelos_completos) > 0, all(vapply(split(previsoes_completas, previsoes_completas$Modelo),
  function(d) identical(sort(as.character(d$id)), chaves_esperadas), logical(1))))

# 11.9. Resultados globais, anuais e regionais

resumir_erros <- function(dados, grupos) {
  aux <- split(dados, interaction(dados[, grupos, drop = FALSE], drop = TRUE))

  tabela <- do.call(rbind, lapply(aux, function(d) data.frame(d[1, grupos, drop = FALSE],
    N = nrow(d), as.list(avaliar_previsao(d$Real, d$Previsto)), row.names = NULL)))

  rownames(tabela) <- NULL

  tabela
}

resultados_por_ano <- resumir_erros(previsoes_completas, c("Ano", "Modelo"))

resultados_por_ano <- resultados_por_ano[order(resultados_por_ano$Ano, resultados_por_ano$RMSE), ]

resultados_globais <- resumir_erros(previsoes_completas, "Modelo")

resultados_globais <- resultados_globais[order(resultados_globais$RMSE), ]

rmse_referencia <- resultados_globais$RMSE[resultados_globais$Modelo == "Media_regional"]

resultados_globais$Melhoria_RMSE_pct <- 100 * (1 - resultados_globais$RMSE / rmse_referencia)

resultados_por_regiao <- resumir_erros(previsoes_completas, c("Modelo", "Regiao"))

melhores_modelos <- head(resultados_globais$Modelo, 5)

modelos_comparacao <- unique(c(melhores_modelos, "Parcimonioso", "Log", "Log_filtrado",
  "Media_regional", "Seasonal_naive"))

print(resultados_por_ano)

print(resultados_globais)

print(subset(resultados_por_regiao, Modelo %in% modelos_comparacao))

estabilidade_temporal <- reshape(resultados_por_ano[, c("Modelo", "Ano", "RMSE")],
  idvar = "Modelo", timevar = "Ano", direction = "wide")

estabilidade_temporal$RMSE_medio_anual <- rowMeans(estabilidade_temporal[, grep("^RMSE\\.",
  names(estabilidade_temporal)), drop = FALSE])

print(estabilidade_temporal)

# 11.10. Representacao grafica

print(ggplot(resultados_globais, aes(reorder(Modelo, RMSE), RMSE)) +
  geom_col(fill = "steelblue") + coord_flip() +
  labs(title = "RMSE global - validacao temporal", x = "Modelo", y = "RMSE (dias)") + theme_minimal())

print(ggplot(subset(resultados_por_ano, Modelo %in% modelos_comparacao),
  aes(Modelo, RMSE, fill = factor(Ano))) + geom_col(position = "dodge") + coord_flip() +
  labs(title = "Estabilidade preditiva por ano", x = "Modelo", y = "RMSE (dias)", fill = "Ano") + theme_minimal())

melhor_nome <- resultados_globais$Modelo[1]

dados_melhor <- subset(previsoes_completas, Modelo == melhor_nome)

calendario_validacao <- expand.grid(Tempo = seq(min(dados_melhor$Tempo), max(dados_melhor$Tempo)),
  Regiao = levels(base_validacao$regiao))

dados_melhor_grafico <- merge(calendario_validacao, dados_melhor, by = c("Tempo", "Regiao"), all.x = TRUE)

print(ggplot(dados_melhor_grafico, aes(Tempo)) + geom_line(aes(y = Real, colour = "Observado"), na.rm = TRUE) +
  geom_line(aes(y = Previsto, colour = "Previsto"), na.rm = TRUE) + facet_wrap(~ Regiao, scales = "free_y") +
  labs(title = paste("Previsoes regionais:", melhor_nome), x = "Tempo", y = "Demora media (dias)", colour = "") + theme_minimal())

print(ggplot(dados_melhor, aes(Regiao, Erro)) + geom_boxplot() + coord_flip() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Erros de previsao por regiao (2022-2023)", x = NULL, y = "Real - previsto (dias)") + theme_minimal())

# 11.11. Diagnostico GLS (treino 2015-2022)

modelos_gls_finais <- ajustar_modelos_gls(treino)

for (m in modelos_gls_finais) print(summary(m))

comparacao_gls <- do.call(rbind, lapply(names(modelos_gls_finais), function(nome) {
  m <- modelos_gls_finais[[nome]]
  data.frame(Modelo = nome, AIC = AIC(m), BIC = BIC(m), LogLik = as.numeric(logLik(m)))
}))

print(comparacao_gls)

diagnosticar_gls <- function(m) {
  r <- residuals(m, type = "normalized")

  shapiro <- shapiro.test(r)

  dp <- tapply(r, treino$regiao, sd)

  c(Shapiro_W = unname(shapiro$statistic), Shapiro_p = shapiro$p.value,
    Max_residuo = max(abs(r)), Razao_DP_regional = max(dp) / min(dp))
}

diagnosticos_gls <- t(sapply(modelos_gls_finais, diagnosticar_gls))

print(diagnosticos_gls)

calcular_acf_gls <- function(m) acf_lag1_regional(treino, residuals(m, type = "normalized"))

acf_gls <- sapply(modelos_gls_finais, calcular_acf_gls)

print(round(acf_gls, 4))

par(mfrow = c(1, 3))

for (nome in names(modelos_gls_finais)) {
  r <- residuals(modelos_gls_finais[[nome]], type = "normalized")

  qqnorm(r, main = nome)

  qqline(r, col = "red")
}

par(mfrow = c(1, 1))

m <- modelos_gls_finais[["GLS_combinado"]]

plot(fitted(m), residuals(m, type = "normalized"), main = "GLS combinado",
  xlab = "Valores ajustados", ylab = "Residuos normalizados", pch = 19, col = "steelblue")

abline(h = 0, col = "red")

par(mar = c(5, 10, 4, 2))

barplot(t(cbind(OLS_Log = calcular_acf_regional(modelo_log), GLS_combinado = acf_gls[, "GLS_combinado"])),
  beside = TRUE, horiz = TRUE, las = 1, col = c("grey70", "steelblue"),
  legend.text = c("OLS Log", "GLS combinado"), args.legend = list(x = "bottomright", bty = "n"),
  xlab = "ACF lag 1", main = "Dependencia residual por regiao", cex.names = 0.7)

par(mar = c(5.1, 4.1, 4.1, 2.1))

# 11.12. Selecao do procedimento preditivo

nome_modelo_selecionado <- "Log_smearing_regional"

stopifnot(nome_modelo_selecionado %in% modelos_completos)

print(subset(resultados_globais, Modelo == nome_modelo_selecionado))
