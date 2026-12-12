# 12. SELECAO E APRESENTACAO DO MODELO FINAL

# HAC assintotico (96 meses); nao altera coeficientes nem previsoes.

# Efeitos percentuais na media geometrica condicional; IC individuais.

# Intervalos empiricos exploratorios; sem garantia de 95% ou teste independente.

# Wald e sensibilidade HAC ainda por confirmar.

library(car)

library(lmtest)

library(ggplot2)

# 12.1. Selecao e estimacao (2015-2022)

nome_modelo_final <- nome_modelo_selecionado

stopifnot(identical(nome_modelo_final, "Log_smearing_regional"))

correcao_final <- "regional"

nome_estrutura <- "Log"

modelo_final <- lm(formula_log, data = treino, na.action = na.fail)

print(formula(modelo_final))

# 12.2. Qualidade do ajustamento na escala log

resumo_final <- summary(modelo_final)

print(resumo_final)

qualidade_final <- c(N = nobs(modelo_final), R2 = resumo_final$r.squared,
  R2_ajustado = resumo_final$adj.r.squared, QME = resumo_final$sigma^2,
  Erro_padrao_residual = resumo_final$sigma, AIC = AIC(modelo_final), BIC = BIC(modelo_final))

print(qualidade_final)

print(anova(modelo_final))

print(drop1(modelo_final, test = "F"))

print(vif(modelo_final, type = "predictor"))

# 12.3. Matriz de covariancias HAC para OLS

vcov_hac_painel <- function(modelo, dados_modelo, lag = 12) {
  X <- model.matrix(modelo)

  e <- residuals(modelo)

  indices <- match(rownames(model.frame(modelo)), rownames(dados_modelo))

  stopifnot(!anyNA(indices))

  tempo <- dados_modelo$tempo_num[indices]

  scores_mensais <- rowsum(X * as.numeric(e), group = tempo)

  calendario <- seq(min(tempo), max(tempo))

  G <- matrix(0, nrow = length(calendario), ncol = ncol(X))

  G[match(as.numeric(rownames(scores_mensais)), calendario), ] <- scores_mensais

  T_total <- nrow(G)

  lag <- min(lag, T_total - 1)

  S <- crossprod(G)

  for (k in seq_len(lag)) {
    peso <- 1 - k / (lag + 1)

    Ck <- crossprod(G[(k + 1):T_total, , drop = FALSE], G[1:(T_total - k), , drop = FALSE])

    S <- S + peso * (Ck + t(Ck))
  }

  B <- solve(crossprod(X))

  V <- B %*% S %*% B

  V <- (V + t(V)) / 2

  dimnames(V) <- list(colnames(X), colnames(X))

  V
}

# 12.4. Estimativas, significancia e intervalos de confianca

coeficientes_finais <- coef(modelo_final)

tabela_convencional <- resumo_final$coefficients

print(tabela_convencional)

V_final <- vcov_hac_painel(modelo_final, treino, lag = 12)

print(coeftest(modelo_final, vcov. = V_final, df = Inf))

critico <- qnorm(0.975)

gl_final <- Inf

erros_padrao <- sqrt(diag(V_final))

estatistica <- coeficientes_finais / erros_padrao

p_values <- 2 * pt(abs(estatistica), df = gl_final, lower.tail = FALSE)

tabela_coeficientes_final <- data.frame(Estimativa = coeficientes_finais,
  Erro_padrao = erros_padrao, Estatistica = estatistica, P_value = p_values,
  IC_inferior = coeficientes_finais - critico * erros_padrao,
  IC_superior = coeficientes_finais + critico * erros_padrao)

print(tabela_coeficientes_final)

# 12.5. Interpretacao na escala percentual

tipo_final <- tipo_resposta(modelo_final)

tabela_efeitos_percentuais <- data.frame(Coeficiente = names(coeficientes_finais),
  Alteracao_percentual = 100 * expm1(coeficientes_finais),
  IC_inferior_pct = 100 * expm1(tabela_coeficientes_final$IC_inferior),
  IC_superior_pct = 100 * expm1(tabela_coeficientes_final$IC_superior), P_value = p_values)

tabela_efeitos_percentuais <- subset(tabela_efeitos_percentuais, Coeficiente != "(Intercept)")

print(tabela_efeitos_percentuais)

# 12.6. Mudanca estrutural em 2021 por regiao (contrastes HAC)

testar_contraste_final <- function(L) {
  resultado <- testar_contraste(modelo_final, L, V = V_final, gl = Inf)

  resultado[, c("Estimativa", "Erro_padrao", "P_value", "IC_inferior", "IC_superior")]
}

regioes_final <- levels(treino$regiao)

contrastes_finais <- criar_contrastes(modelo_final, "pos2021")

efeitos_estruturais_final <- do.call(rbind, lapply(regioes_final, function(r)
  data.frame(Regiao = r, testar_contraste_final(contrastes_finais[[r]]))))

efeitos_estruturais_final$P_ajustado <- p.adjust(efeitos_estruturais_final$P_value, method = "holm")

efeitos_estruturais_final$Alteracao_pct <- 100 * expm1(efeitos_estruturais_final$Estimativa)

efeitos_estruturais_final$IC_inferior_pct <- 100 * expm1(efeitos_estruturais_final$IC_inferior)

efeitos_estruturais_final$IC_superior_pct <- 100 * expm1(efeitos_estruturais_final$IC_superior)

print(efeitos_estruturais_final)

print(ggplot(efeitos_estruturais_final, aes(Regiao, Alteracao_pct)) + geom_point(size = 3) +
  geom_errorbar(aes(ymin = IC_inferior_pct, ymax = IC_superior_pct), width = 0.15) +
  geom_hline(yintercept = 0, colour = "red", linetype = "dashed") + coord_flip() +
  labs(title = "Mudanca estrutural por regiao", x = "Regiao", y = "Alteracao estimada (%)") + theme_minimal())

# 12.7. Previsao de 2023 e comparacao com referencias

fatores_smearing_final <- tapply(exp(residuals(modelo_final)), model.frame(modelo_final)$regiao, mean)

print(fatores_smearing_final)

previsao_final_2023 <- prever_modelo(modelo_final, treino, teste, correcao = correcao_final)

metricas_finais_2023 <- avaliar_previsao(teste$Y, previsao_final_2023)

print(metricas_finais_2023)

ref_final <- resultados_por_ano[resultados_por_ano$Modelo == nome_modelo_final &
  resultados_por_ano$Ano == 2023, ]

stopifnot(nrow(ref_final) == 1,
  isTRUE(all.equal(unname(metricas_finais_2023),
    as.numeric(unlist(ref_final[1, names(metricas_finais_2023)])))))

dados_previsao_final <- data.frame(Regiao = teste$regiao, Ano = teste$ano_num,
  Mes = teste$mes_num, Tempo = teste$tempo_num, Real = teste$Y, Previsto = previsao_final_2023)

dados_previsao_final$Erro <- dados_previsao_final$Real - dados_previsao_final$Previsto

metricas_regiao_final <- resumir_erros(dados_previsao_final, "Regiao")

print(metricas_regiao_final)

referencias_2023 <- prever_referencias(treino, teste)

comparacao_final_benchmarks <- t(sapply(c(referencias_2023, list(Modelo_final = previsao_final_2023)),
  function(p) avaliar_previsao(teste$Y, p)))

print(comparacao_final_benchmarks)

rmse_final <- metricas_finais_2023["RMSE"]

melhoria_final <- 100 * (1 - rmse_final / comparacao_final_benchmarks[, "RMSE"])

print(melhoria_final)

print(subset(resultados_globais, Modelo == nome_modelo_final))

print(subset(resultados_por_ano, Modelo == nome_modelo_final))

# 12.8. Graficos de previsao

print(ggplot(dados_previsao_final, aes(Real, Previsto, colour = Regiao)) + geom_point(size = 2) +
  geom_abline(intercept = 0, slope = 1, colour = "black") + coord_equal() +
  labs(title = "Observado vs previsto", x = "Observado", y = "Previsto") + theme_minimal())

# 12.9. Reestimacao com todos os dados (2015-2023)

base_final <- base_validacao

modelo_final_reestimado <- lm(formula_log, data = base_final, na.action = na.fail)

print(summary(modelo_final_reestimado))

fatores_smearing_reestimado <- tapply(exp(residuals(modelo_final_reestimado)),
  model.frame(modelo_final_reestimado)$regiao, mean)

print(fatores_smearing_reestimado)

# 12.10. Previsoes ilustrativas para o ano seguinte ao ultimo da base (2024)

ano_previsao <- max(base_final$ano_num) + 1

dados_futuros <- expand.grid(regiao = levels(base_final$regiao), mes_num = 1:12,
  ano_num = ano_previsao, KEEP.OUT.ATTRS = FALSE)

dados_futuros$regiao <- factor(dados_futuros$regiao, levels = levels(base_final$regiao))

dados_futuros$mes_fator <- factor(dados_futuros$mes_num, levels = levels(base_final$mes_fator))

dados_futuros$tempo_num <- (dados_futuros$ano_num - 2015) * 12 + dados_futuros$mes_num - 1

dados_futuros$covid <- as.integer(dados_futuros$ano_num %in% c(2020, 2021))

dados_futuros$pos2021 <- as.integer(dados_futuros$ano_num >= 2021)

dados_futuros <- dados_futuros[order(dados_futuros$regiao, dados_futuros$tempo_num), ]

dados_futuros$Previsao <- prever_modelo(modelo_final_reestimado, base_final, dados_futuros,
  correcao = correcao_final)

# 12.11. Intervalos empiricos exploratorios (erros da validacao temporal)

erros_historicos <- subset(previsoes_completas, Modelo == nome_modelo_final)

stopifnot(nrow(erros_historicos) > 0)

quantis_erros <- quantile(erros_historicos$Erro, probs = c(0.025, 0.975), names = FALSE)

dados_futuros$Limite_inferior <- pmax(0, dados_futuros$Previsao + quantis_erros[1])

dados_futuros$Limite_superior <- dados_futuros$Previsao + quantis_erros[2]

print(dados_futuros)

print(ggplot(dados_futuros, aes(mes_num, Previsao)) +
  geom_ribbon(aes(ymin = Limite_inferior, ymax = Limite_superior), fill = "steelblue", alpha = 0.2) +
  geom_line(colour = "steelblue", linewidth = 1) + geom_point(colour = "steelblue") +
  facet_wrap(~ regiao, scales = "free_y") + scale_x_continuous(breaks = 1:12) +
  labs(title = paste("Previsoes ilustrativas -", ano_previsao),
    subtitle = "Intervalos empiricos exploratorios", x = "Mes", y = "Demora media (dias)") + theme_minimal())

write.csv(dados_futuros, paste0("previsoes_regiao_", ano_previsao, ".csv"), row.names = FALSE)

# 12.12. Testes conjuntos robustos e sensibilidade ao lag HAC

X_final <- model.matrix(modelo_final)

termos_final <- attr(terms(modelo_final), "term.labels")

atribuicao <- attr(X_final, "assign")

grupos_wald <- list(
  Regiao_total = c("regiao", "regiao:pos2021"),
  Mes = "mes_fator",
  Tempo = "tempo_num",
  COVID = "covid",
  Pos2021_total = c("pos2021", "regiao:pos2021"),
  Interacao_regiao_pos2021 = "regiao:pos2021")

wald_hac <- function(termos_grupo, V) {
  j <- which(atribuicao %in% match(termos_grupo, termos_final))

  stopifnot(length(j) > 0, all(termos_grupo %in% termos_final))

  b <- coeficientes_finais[j]

  C <- V[j, j, drop = FALSE]

  if (qr(C)$rank < length(j)) return(c(GL = length(j), Wald = NA, P_value = NA))

  W <- as.numeric(crossprod(b, solve(C, b)))

  c(GL = length(j), Wald = W, P_value = pchisq(W, length(j), lower.tail = FALSE))
}

testes_conjuntos_HAC <- t(sapply(grupos_wald, wald_hac, V = V_final))

print(testes_conjuntos_HAC)

lags_hac <- c(3, 6, 12)

matrizes_HAC <- setNames(lapply(lags_hac, function(k) if (k == 12) V_final else vcov_hac_painel(modelo_final, treino, lag = k)), lags_hac)

sensibilidade_HAC <- do.call(rbind, lapply(lags_hac, function(k) {
  V <- matrizes_HAC[[as.character(k)]]
  ep <- sqrt(diag(V))
  data.frame(Lag = k, Termo = names(coeficientes_finais), EP = ep,
    P_value = 2 * pnorm(abs(coeficientes_finais / ep), lower.tail = FALSE),
    row.names = NULL)
}))

print(sensibilidade_HAC)

sensibilidade_Wald_HAC <- do.call(rbind, lapply(lags_hac, function(k) {
  V <- matrizes_HAC[[as.character(k)]]
  tab <- t(sapply(grupos_wald, wald_hac, V = V))
  data.frame(Lag = k, Grupo = rownames(tab), tab, row.names = NULL)
}))

print(sensibilidade_Wald_HAC)

print(ggplot(sensibilidade_Wald_HAC, aes(Lag, P_value, colour = Grupo)) +
  geom_line() + geom_point() + geom_hline(yintercept = 0.05, linetype = "dashed") +
  scale_x_continuous(breaks = lags_hac) +
  labs(title = "Sensibilidade dos testes de Wald", subtitle = "Linha tracejada: nivel de 5%", y = "p-value") + theme_minimal())

cat("\n===== ETAPA 11 CONCLUIDA =====\n")
