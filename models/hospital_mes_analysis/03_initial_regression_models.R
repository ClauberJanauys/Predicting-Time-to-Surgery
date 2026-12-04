# 4. REGRESSAO LINEAR SIMPLES E MULTIPLA INICIAL

# 4.1. Regressao linear simples

# 4.1.1. Estimacao dos modelos simples

# Atividade cirurgica

m_convencionais <- lm(demora_media ~ cirurgias_convencionais,
                      data = dados_modelo)

m_ambulatorio <- lm(demora_media ~ cirurgias_ambulatorio,
                    data = dados_modelo)

m_urgentes <- lm(demora_media ~ cirurgias_urgentes,
                 data = dados_modelo)


# Recursos humanos

m_medicos <- lm(demora_media ~ medicos,
                data = dados_modelo)

m_medicos_internos <- lm(demora_media ~ medicos_internos,
                         data = dados_modelo)

m_enfermeiros <- lm(demora_media ~ enfermeiros,
                    data = dados_modelo)

m_tss <- lm(demora_media ~ tss,
            data = dados_modelo)

m_tdt <- lm(demora_media ~ tdt,
            data = dados_modelo)

m_at <- lm(demora_media ~ at,
           data = dados_modelo)

m_ao <- lm(demora_media ~ ao,
           data = dados_modelo)

m_outros <- lm(demora_media ~ outros,
               data = dados_modelo)

m_total_geral <- lm(demora_media ~ total_geral,
                    data = dados_modelo)


# Capacidade hospitalar

m_camas_cirurgicas <- lm(demora_media ~ camas_cirurgicas,
                         data = dados_modelo)

m_camas_medicas <- lm(demora_media ~ camas_medicas,
                      data = dados_modelo)

m_outras_camas <- lm(demora_media ~ outras_camas,
                     data = dados_modelo)


# Atividade de internamento

m_saidos_cirurgica <- lm(
  demora_media ~ doentes_saidos_cirurgica,
  data = dados_modelo
)

m_saidos_medica <- lm(
  demora_media ~ doentes_saidos_medica,
  data = dados_modelo
)

m_saidos_outras <- lm(
  demora_media ~ doentes_saidos_outras,
  data = dados_modelo
)

m_internamento_cirurgica <- lm(
  demora_media ~ dias_internamento_cirurgica,
  data = dados_modelo
)

m_internamento_medica <- lm(
  demora_media ~ dias_internamento_medica,
  data = dados_modelo
)

m_internamento_outras <- lm(
  demora_media ~ dias_internamento_outras,
  data = dados_modelo
)

# 4.1.2. Comparacao dos modelos simples

# Reunir os modelos numa lista

modelos_simples <- list(
  cirurgias_convencionais = m_convencionais,
  cirurgias_ambulatorio = m_ambulatorio,
  cirurgias_urgentes = m_urgentes,
  medicos = m_medicos,
  medicos_internos = m_medicos_internos,
  enfermeiros = m_enfermeiros,
  tss = m_tss,
  tdt = m_tdt,
  at = m_at,
  ao = m_ao,
  outros = m_outros,
  total_geral = m_total_geral,
  camas_cirurgicas = m_camas_cirurgicas,
  camas_medicas = m_camas_medicas,
  outras_camas = m_outras_camas,
  doentes_saidos_cirurgica = m_saidos_cirurgica,
  doentes_saidos_medica = m_saidos_medica,
  doentes_saidos_outras = m_saidos_outras,
  dias_internamento_cirurgica = m_internamento_cirurgica,
  dias_internamento_medica = m_internamento_medica,
  dias_internamento_outras = m_internamento_outras
)

# Obter o summary de cada modelo

resumos_simples <- lapply(modelos_simples, summary)

# Extrair as tabelas dos coeficientes

coeficientes_simples <- lapply(resumos_simples, "[[", "coefficients")

# Construir tabela comparativa

comparacao_simples <- data.frame(
  Variavel = names(modelos_simples),
  
  Beta_0 = sapply(coeficientes_simples, "[", 1, 1),
  
  Beta_1 = sapply(coeficientes_simples, "[", 2, 1),
  
  Erro_padrao = sapply(coeficientes_simples, "[", 2, 2),
  
  Estatistica_t = sapply(coeficientes_simples, "[", 2, 3),
  
  Valor_p = sapply(coeficientes_simples, "[", 2, 4),
  
  R2 = sapply(resumos_simples, "[[", "r.squared"),
  
  R2_ajustado = sapply(
    resumos_simples, "[[", "adj.r.squared"
  ),
  
  QME = sapply(resumos_simples, "[[", "sigma")^2,
  
  AIC = sapply(modelos_simples, AIC),
  
  BIC = sapply(modelos_simples, BIC),
  
  N = sapply(modelos_simples, nobs)
)

# Ordenar pelo R2 ajustado

comparacao_simples <- comparacao_simples[
  order(comparacao_simples$R2_ajustado,
        decreasing = TRUE), ]

print(comparacao_simples, row.names = FALSE)

View(comparacao_simples)

# 4.1.3. Representacao grafica

# Identificar a variavel com maior R2 ajustado

melhor_variavel <- comparacao_simples$Variavel[1]

melhor_variavel

# Selecionar o respetivo modelo

modelo_simples <- modelos_simples[[melhor_variavel]]

# Resumo do modelo selecionado

summary(modelo_simples)

# Intervalos de confianca dos coeficientes

confint(modelo_simples, level = 0.95)

# Tabela ANOVA

anova(modelo_simples)

# Diagrama de dispersao com reta de regressao

plot(
  dados_modelo[[melhor_variavel]],
  dados_modelo$demora_media,
  main = paste("Regressao linear simples -", melhor_variavel),
  xlab = melhor_variavel,
  ylab = "Demora media (dias)",
  pch = 19,
  cex = 0.5,
  col = cor_pontos
)

abline(modelo_simples, col = "red", lwd = 2)

# Grafico comparativo dos modelos simples

r2_simples <- comparacao_simples$R2_ajustado

names(r2_simples) <- comparacao_simples$Variavel

par(mar = c(5, 10, 4, 2))

barplot(
  sort(r2_simples),
  horiz = TRUE,
  las = 1,
  col = "steelblue",
  main = "Comparacao das regressoes lineares simples",
  xlab = "R2 ajustado",
  cex.names = 0.8
)

abline(v = 0, col = "black")

par(mar = c(5.1, 4.1, 4.1, 2.1))

# 4.2. Regressao linear multipla inicial

# 4.2.1. Estimacao do modelo completo

modelo_completo <- lm(
  demora_media ~
    cirurgias_convencionais +
    cirurgias_ambulatorio +
    cirurgias_urgentes +
    medicos +
    medicos_internos +
    enfermeiros +
    tss +
    tdt +
    at +
    ao +
    outros +
    total_geral +
    camas_cirurgicas +
    camas_medicas +
    outras_camas +
    doentes_saidos_cirurgica +
    doentes_saidos_medica +
    doentes_saidos_outras +
    dias_internamento_cirurgica +
    dias_internamento_medica +
    dias_internamento_outras,
  data = dados_modelo
)

# 4.2.2. Significancia individual e global

# Resumo do modelo
summary(modelo_completo)

# Intervalos de confianca dos coeficientes
confint(modelo_completo, level = 0.95)

# Tabela ANOVA
anova(modelo_completo)

# 4.2.3. Qualidade do ajustamento

# Coeficiente de determinacao
summary(modelo_completo)$r.squared

# Coeficiente de determinacao ajustado
summary(modelo_completo)$adj.r.squared

# Quadrado medio dos erros
sum(residuals(modelo_completo)^2) /
  df.residual(modelo_completo)

# AIC
AIC(modelo_completo)

# BIC
BIC(modelo_completo)

# Numero de observacoes
nobs(modelo_completo)

# 4.3. Comparacao dos modelos

# 4.3.1. Comparacao entre regressao simples e multipla

# Teste F parcial
anova(modelo_simples, modelo_completo)

# Comparacao do AIC
AIC(modelo_simples, modelo_completo)

# Comparacao do BIC
BIC(modelo_simples, modelo_completo)

# Extrair coeficientes do modelo multiplo
coef_mult <- summary(modelo_completo)$coefficients

# Comparar coeficientes simples e multiplos
comparacao_coef <- data.frame(
  Beta_simples = comparacao_simples$Beta_1,
  
  Beta_multiplo = coef_mult[
    comparacao_simples$Variavel, 1
  ],
  
  P_simples = comparacao_simples$Valor_p,
  
  P_multiplo = coef_mult[
    comparacao_simples$Variavel, 4
  ]
)

# Identificar alteracoes de sinal
comparacao_coef$Alteracao_sinal <-
  sign(comparacao_coef$Beta_simples) !=
  sign(comparacao_coef$Beta_multiplo)

# Identificar alteracoes de significancia
comparacao_coef$Alteracao_significancia <-
  (comparacao_coef$P_simples < 0.05) !=
  (comparacao_coef$P_multiplo < 0.05)

comparacao_coef