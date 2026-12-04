# 11. IDENTIFICACAO DE OUTLIERS

# 11.1. Representacao grafica

par(mfrow = c(1, 2))

# Familia VIF6

plot(residuos_padronizados,
     main = "Outliers - VIF6",
     xlab = "Observacoes",
     ylab = "Residuos padronizados",
     pch = 19, col = cor_pontos)

abline(h = 0)
abline(h = c(-3, 3), col = "red", lty = 2)

# Familia VIF10

plot(residuos_padronizados_alt,
     main = "Outliers - VIF10",
     xlab = "Observacoes",
     ylab = "Residuos padronizados",
     pch = 19, col = cor_pontos)

abline(h = 0)
abline(h = c(-3, 3), col = "red", lty = 2)

par(mfrow = c(1, 1))

# 11.2. Identificacao dos outliers

# Familia VIF6

outliers <- which(abs(residuos_padronizados) >= 3)

outliers

length(outliers)

length(outliers) / nobs(modelo_contextual) * 100

# Familia VIF10

outliers_alt <- which(abs(residuos_padronizados_alt) >= 3)

outliers_alt

length(outliers_alt)

length(outliers_alt) /
  nobs(modelo_contextual_alternativo) * 100

# 11.3. Comparacao dos outliers entre modelos

# Outliers comuns aos dois modelos

outliers_comuns <- intersect(outliers, outliers_alt)

outliers_comuns
length(outliers_comuns)

# Outliers exclusivos do VIF6

setdiff(outliers, outliers_alt)

# Outliers exclusivos do VIF10

setdiff(outliers_alt, outliers)

# Total de observacoes distintas sinalizadas

outliers_total <- union(outliers, outliers_alt)

length(outliers_total)

# 11.4. Caracterizacao dos outliers

# 11.4.1. Identificacao das observacoes

tabela_outliers <- data.frame(
  ID = dados_modelo$id[outliers_total],
  
  Hospital = dados_modelo$instituicao[outliers_total],
  
  Ano = dados_modelo$ano[outliers_total],
  
  Mes = dados_modelo$mes[outliers_total],
  
  Demora_observada =
    dados_modelo$demora_media[outliers_total],
  
  Demora_ajustada_VIF6 =
    fitted(modelo_contextual)[outliers_total],
  
  Demora_ajustada_VIF10 =
    fitted(modelo_contextual_alternativo)[outliers_total],
  
  Residuo_VIF6 =
    residuos_padronizados[outliers_total],
  
  Residuo_VIF10 =
    residuos_padronizados_alt[outliers_total]
)

View(tabela_outliers)

# 11.4.2. Distribuicao dos outliers

# Distribuicao por hospital

sort(table(tabela_outliers$Hospital),
     decreasing = TRUE)

# Distribuicao por ano

table(tabela_outliers$Ano)

# 11.5. Criacao da variavel periodo_pandemico

dados_modelo$periodo_pandemico <- ifelse(
  (dados_modelo$ano == 2020 &
     as.numeric(as.character(dados_modelo$mes)) >= 3) |
    dados_modelo$ano == 2021 |
    (dados_modelo$ano == 2022 &
       as.numeric(as.character(dados_modelo$mes)) <= 7),
  1, 0
)

table(dados_modelo$periodo_pandemico)

table(dados_modelo$ano,
      dados_modelo$periodo_pandemico)

# Centralizacao do ano

dados_modelo$ano_c <- dados_modelo$ano - 2021

# 11.5.1. Modelos aditivos

# Familia VIF6

modelo_pandemia <- update(
  modelo_contextual,
  . ~ . - ano + ano_c + periodo_pandemico
)

summary(modelo_pandemia)

# Familia VIF10

modelo_alt_pandemia <- update(
  modelo_contextual_alternativo,
  . ~ . - ano + ano_c + periodo_pandemico
)

summary(modelo_alt_pandemia)

# 11.5.2. Modelos com interacao

# Familia VIF6

modelo_pandemia_interacao <- update(
  modelo_pandemia,
  . ~ . + ano_c:periodo_pandemico
)

summary(modelo_pandemia_interacao)

# Familia VIF10

modelo_alt_pandemia_interacao <- update(
  modelo_alt_pandemia,
  . ~ . + ano_c:periodo_pandemico
)

summary(modelo_alt_pandemia_interacao)

# 11.5.3. Testes F parciais

# Familia VIF6

# Contributo da variavel pandemica
anova(modelo_contextual, modelo_pandemia)

# Contributo da interacao
anova(modelo_pandemia, modelo_pandemia_interacao)

# Contributo conjunto
anova(modelo_contextual, modelo_pandemia_interacao)


# Familia VIF10

# Contributo da variavel pandemica
anova(modelo_contextual_alternativo,
      modelo_alt_pandemia)

# Contributo da interacao
anova(modelo_alt_pandemia,
      modelo_alt_pandemia_interacao)

# Contributo conjunto
anova(modelo_contextual_alternativo,
      modelo_alt_pandemia_interacao)

# 11.5.4. Comparacao global

modelos_pandemia <- list(
  VIF6_Contextual = modelo_contextual,
  VIF6_Pandemia = modelo_pandemia,
  VIF6_Interacao = modelo_pandemia_interacao,
  
  VIF10_Contextual = modelo_contextual_alternativo,
  VIF10_Pandemia = modelo_alt_pandemia,
  VIF10_Interacao = modelo_alt_pandemia_interacao
)

resumos_pandemia <- lapply(modelos_pandemia, summary)

comparacao_pandemia <- data.frame(
  Coeficientes_preditores = c(16, 17, 18, 12, 13, 14),
  
  R2 = sapply(resumos_pandemia, "[[", "r.squared"),
  
  R2_ajustado = sapply(
    resumos_pandemia, "[[", "adj.r.squared"
  ),
  
  QME = sapply(resumos_pandemia, "[[", "sigma")^2,
  
  AIC = sapply(modelos_pandemia, AIC),
  
  BIC = sapply(modelos_pandemia, BIC),
  
  N = sapply(modelos_pandemia, nobs)
)

round(comparacao_pandemia, 4)

# 11.5.5. Multicolinearidade

# Familia VIF6

vif_pandemia <- vif(modelo_pandemia)

vif_pandemia_interacao <- vif(
  modelo_pandemia_interacao
)

sort(vif_pandemia, decreasing = TRUE)

sort(vif_pandemia_interacao, decreasing = TRUE)


# Familia VIF10

vif_alt_pandemia <- vif(modelo_alt_pandemia)

vif_alt_pandemia_interacao <- vif(
  modelo_alt_pandemia_interacao
)

sort(vif_alt_pandemia, decreasing = TRUE)

sort(vif_alt_pandemia_interacao, decreasing = TRUE)

# 11.5.6. Comparacao dos declives temporais

# Familia VIF6

coef(modelo_pandemia_interacao)["ano_c"]

coef(modelo_pandemia_interacao)["ano_c"] +
  coef(modelo_pandemia_interacao)["ano_c:periodo_pandemico"]


# Familia VIF10

coef(modelo_alt_pandemia_interacao)["ano_c"]

coef(modelo_alt_pandemia_interacao)["ano_c"] +
  coef(modelo_alt_pandemia_interacao)["ano_c:periodo_pandemico"]

# 11.5.8. Conclusao da analise do periodo pandemico

# A inclusao isolada da variavel periodo_pandemico
# nao apresenta significancia estatistica
# em nenhuma das familias de modelos.

# A interacao entre o ano e o periodo pandemico
# apresenta significancia estatistica em ambas
# as familias, sugerindo uma alteracao da
# tendencia temporal durante esse periodo.

# Contudo, os ganhos no R2 ajustado e QME
# sao reduzidos e o BIC favorece os modelos
# contextuais originais.

# A inclusao da interacao nao provoca um
# agravamento relevante da multicolinearidade.

# Privilegiando a parcimonia e considerando
# o reduzido contributo explicativo adicional,
# optou-se por manter os modelos contextuais
# sem a variavel pandemica e a sua interacao.

# A analise tem natureza exploratoria e os
# resultados nao permitem estabelecer causalidade.


# 12. IDENTIFICACAO DE PONTOS DE ALAVANCA (LEVERAGE)

# 12.1. Calculo do leverage e dos limites

# Familia VIF6

n <- nobs(modelo_contextual)
p <- modelo_contextual$rank - 1

leverage <- hatvalues(modelo_contextual)

limite_leverage <- 2*(p + 1)/n

limite_leverage

summary(leverage)


# Familia VIF10

n_alt <- nobs(modelo_contextual_alternativo)
p_alt <- modelo_contextual_alternativo$rank - 1

leverage_alt <- hatvalues(modelo_contextual_alternativo)

limite_leverage_alt <- 2*(p_alt + 1)/n_alt

limite_leverage_alt

summary(leverage_alt)

# 12.2. Representacao grafica do leverage

par(mfrow = c(1, 2))

# Familia VIF6

plot(leverage,
     main = "Leverage - VIF6",
     xlab = "Observacoes",
     ylab = "Leverage",
     pch = 19, col = cor_pontos)

abline(h = limite_leverage, col = "red", lty = 2)


# Familia VIF10

plot(leverage_alt,
     main = "Leverage - VIF10",
     xlab = "Observacoes",
     ylab = "Leverage",
     pch = 19, col = cor_pontos)

abline(h = limite_leverage_alt, col = "red", lty = 2)

par(mfrow = c(1, 1))

# 12.3. Identificacao dos pontos de leverage elevado

# Familia VIF6

alavanca <- which(leverage > limite_leverage)

alavanca

length(alavanca)

length(alavanca)/n * 100


# Familia VIF10

alavanca_alt <- which(leverage_alt > limite_leverage_alt)

alavanca_alt

length(alavanca_alt)

length(alavanca_alt)/n_alt * 100

comparacao_leverage <- data.frame(
  Modelo = c("VIF6", "VIF10"),
  
  N = c(n, n_alt),
  
  Limite = c(
    limite_leverage,
    limite_leverage_alt
  ),
  
  Leverage_maximo = c(
    max(leverage),
    max(leverage_alt)
  ),
  
  Sinalizados = c(
    length(alavanca),
    length(alavanca_alt)
  ),
  
  Percentagem = c(
    length(alavanca)/n * 100,
    length(alavanca_alt)/n_alt * 100
  )
)

comparacao_leverage

# 12.4. Comparacao entre modelos

# Pontos comuns

alavanca_comuns <- intersect(alavanca, alavanca_alt)

length(alavanca_comuns)

# Pontos exclusivos do VIF6

length(setdiff(alavanca, alavanca_alt))

# Pontos exclusivos do VIF10

length(setdiff(alavanca_alt, alavanca))

# Total de observacoes distintas sinalizadas

alavanca_total <- union(alavanca, alavanca_alt)

length(alavanca_total)

# 12.5. Caracterizacao das observacoes

tabela_leverage <- data.frame(
  ID = dados_modelo$id[alavanca_total],
  
  Hospital = dados_modelo$instituicao[alavanca_total],
  
  Ano = dados_modelo$ano[alavanca_total],
  
  Mes = dados_modelo$mes[alavanca_total],
  
  Leverage_VIF6 = leverage[alavanca_total],
  
  Leverage_VIF10 = leverage_alt[alavanca_total]
)

View(tabela_leverage)

# Distribuicao por hospital

sort(table(tabela_leverage$Hospital),
     decreasing = TRUE)

# Distribuicao por ano

table(tabela_leverage$Ano)

# Dez maiores valores de leverage em cada modelo

head(sort(leverage, decreasing = TRUE), 10)

head(sort(leverage_alt, decreasing = TRUE), 10)

# 12.6. Relacao entre outliers e leverage

# Familia VIF6

outliers_alavanca <- intersect(outliers, alavanca)

length(outliers_alavanca)

dados_modelo[outliers_alavanca,
             c("id", "instituicao", "ano", "mes")]


# Familia VIF10

outliers_alavanca_alt <- intersect(
  outliers_alt, alavanca_alt
)

length(outliers_alavanca_alt)

dados_modelo[outliers_alavanca_alt,
             c("id", "instituicao", "ano", "mes")]

comparacao_outliers_leverage <- data.frame(
  Modelo = c("VIF6", "VIF10"),
  
  Apenas_outliers = c(
    length(setdiff(outliers, alavanca)),
    length(setdiff(outliers_alt, alavanca_alt))
  ),
  
  Apenas_leverage = c(
    length(setdiff(alavanca, outliers)),
    length(setdiff(alavanca_alt, outliers_alt))
  ),
  
  Ambos = c(
    length(outliers_alavanca),
    length(outliers_alavanca_alt)
  )
)

comparacao_outliers_leverage

# 12.7. Conclusao da analise de leverage

# Foram identificadas 273 observacoes com leverage
# elevado no VIF6 (8.12%) e 277 no VIF10 (8.24%).

# Das 332 observacoes distintas sinalizadas,
# 218 sao comuns aos dois modelos.

# Verifica-se uma concentracao de observacoes
# com leverage elevado nos centros hospitalares
# universitarios, possivelmente associada
# a dimensao e atividade dessas instituicoes.

# Destacam-se as observacoes com ID 3360,
# 2229 e 3354 pelos elevados valores de leverage
# em ambas as familias de modelos.

# Foram identificadas 7 observacoes no VIF6
# e 5 no VIF10 que apresentam simultaneamente
# residuos padronizados elevados e leverage elevado.

# Cinco dessas observacoes sao comuns aos
# dois modelos.

# Um leverage elevado nao implica necessariamente
# que a observacao seja incorreta ou influente.

# Optou-se por manter todas as observacoes
# e avaliar posteriormente a sua influencia
# nos modelos estimados.


# 13. IDENTIFICACAO DE OBSERVACOES INFLUENTES

# 13.1. Distancia de Cook

# 13.1.1. Calculo e limites

# Familia VIF6

cook <- cooks.distance(modelo_contextual)

limite_cook <- qf(0.5, p+1, n-p-1)

limite_cook
summary(cook)

# Familia VIF10

cook_alt <- cooks.distance(modelo_contextual_alternativo)

limite_cook_alt <- qf(0.5, p_alt+1, n_alt-p_alt-1)

limite_cook_alt
summary(cook_alt)

# 13.1.2. Representacao grafica

par(mfrow = c(1, 2))

plot(cook,
     main = "Distancia de Cook - VIF6",
     xlab = "Observacoes",
     ylab = "Distancia de Cook",
     type = "h",
     ylim = c(0, 1.1))

abline(h = 1, col = "red", lty = 2)
abline(h = limite_cook, col = "blue", lty = 2)

plot(cook_alt,
     main = "Distancia de Cook - VIF10",
     xlab = "Observacoes",
     ylab = "Distancia de Cook",
     type = "h",
     ylim = c(0, 1.1))

abline(h = 1, col = "red", lty = 2)
abline(h = limite_cook_alt, col = "blue", lty = 2)

par(mfrow = c(1, 1))

# 13.1.3. Identificacao das observacoes influentes

# Familia VIF6

influentes_cook <- which(cook > 1)

influentes_f <- which(cook > limite_cook)

influentes_cook
influentes_f

# Familia VIF10

influentes_cook_alt <- which(cook_alt > 1)

influentes_f_alt <- which(cook_alt > limite_cook_alt)

influentes_cook_alt
influentes_f_alt

# Comparacao entre modelos

comparacao_cook <- data.frame(
  Modelo = c("VIF6", "VIF10"),
  
  Cook_maximo = c(max(cook), max(cook_alt)),
  
  Limite_F = c(limite_cook, limite_cook_alt),
  
  Cook_1 = c(
    length(influentes_cook),
    length(influentes_cook_alt)
  ),
  
  Cook_F = c(
    length(influentes_f),
    length(influentes_f_alt)
  )
)

comparacao_cook

# 13.1.4. Dez maiores distancias de Cook

head(sort(cook, decreasing = TRUE), 10)

head(sort(cook_alt, decreasing = TRUE), 10)

# 13.2. DFFITS

# 13.2.1. Calculo e limites

# Familia VIF6

dff <- dffits(modelo_contextual)

limite_dff <- 2*sqrt((p+1)/(n-p-1))

limite_dff
summary(dff)

# Familia VIF10

dff_alt <- dffits(modelo_contextual_alternativo)

limite_dff_alt <- 2*sqrt(
  (p_alt+1)/(n_alt-p_alt-1)
)

limite_dff_alt
summary(dff_alt)

# 13.2.2. Representacao grafica

par(mfrow = c(1, 2))

plot(dff,
     main = "DFFITS - VIF6",
     xlab = "Observacoes",
     ylab = "DFFITS",
     type = "h")

abline(h = 0)
abline(h = c(-limite_dff, limite_dff),
       col = "red", lty = 2)

plot(dff_alt,
     main = "DFFITS - VIF10",
     xlab = "Observacoes",
     ylab = "DFFITS",
     type = "h")

abline(h = 0)
abline(h = c(-limite_dff_alt, limite_dff_alt),
       col = "red", lty = 2)

par(mfrow = c(1, 1))

# 13.2.3. Identificacao das observacoes influentes

# Familia VIF6

influentes_dff <- which(abs(dff) > limite_dff)

length(influentes_dff)

length(influentes_dff)/n * 100

# Familia VIF10

influentes_dff_alt <- which(
  abs(dff_alt) > limite_dff_alt
)

length(influentes_dff_alt)

length(influentes_dff_alt)/n_alt * 100

# Observacoes comuns

length(intersect(influentes_dff,
                 influentes_dff_alt))

# Dez maiores valores absolutos

head(sort(abs(dff), decreasing = TRUE), 10)

head(sort(abs(dff_alt), decreasing = TRUE), 10)

# 13.3. Grafico integrado de influencia

par(mfrow = c(1, 1),
    mar = c(5, 5, 7, 2))

# Familia VIF6

influencePlot(
  modelo_contextual,
  scale = 5,
  xlim = c(-0.02, 0.75),
  ylim = c(-9, 15),
  xlab = "Leverage",
  ylab = "Residuos studentizados"
)

title("Influencia - VIF6", line = 5)


# Familia VIF10

influencePlot(
  modelo_contextual_alternativo,
  scale = 5,
  xlim = c(-0.02, 0.75),
  ylim = c(-9, 15),
  xlab = "Leverage",
  ylab = "Residuos studentizados"
)

title("Influencia - VIF10", line = 5)

par(mar = c(5.1, 4.1, 4.1, 2.1))

# 13.4. Comparacao global

comparacao_diagnostico <- data.frame(
  Modelo = c("VIF6", "VIF10"),
  
  Outliers = c(
    length(outliers),
    length(outliers_alt)
  ),
  
  Leverage = c(
    length(alavanca),
    length(alavanca_alt)
  ),
  
  Cook_1 = c(
    length(influentes_cook),
    length(influentes_cook_alt)
  ),
  
  Cook_F = c(
    length(influentes_f),
    length(influentes_f_alt)
  ),
  
  DFFITS = c(
    length(influentes_dff),
    length(influentes_dff_alt)
  )
)

comparacao_diagnostico

# 13.5. Identificacao das observacoes prioritarias

prioritarios <- sort(unique(c(
  influentes_cook,
  influentes_cook_alt,
  influentes_f,
  influentes_f_alt,
  head(order(cook, decreasing = TRUE), 10),
  head(order(cook_alt, decreasing = TRUE), 10),
  head(order(abs(dff), decreasing = TRUE), 10),
  head(order(abs(dff_alt), decreasing = TRUE), 10)
)))

length(prioritarios)

# Tabela integrada de diagnostico

tabela_influentes <- data.frame(
  ID = dados_modelo$id[prioritarios],
  
  Hospital = dados_modelo$instituicao[prioritarios],
  
  Ano = dados_modelo$ano[prioritarios],
  
  Mes = dados_modelo$mes[prioritarios],
  
  Demora_observada =
    dados_modelo$demora_media[prioritarios],
  
  Residuo_VIF6 =
    residuos_padronizados[prioritarios],
  
  Residuo_VIF10 =
    residuos_padronizados_alt[prioritarios],
  
  Leverage_VIF6 = leverage[prioritarios],
  
  Leverage_VIF10 = leverage_alt[prioritarios],
  
  Cook_VIF6 = cook[prioritarios],
  
  Cook_VIF10 = cook_alt[prioritarios],
  
  DFFITS_VIF6 = dff[prioritarios],
  
  DFFITS_VIF10 = dff_alt[prioritarios]
)

tabela_influentes

View(tabela_influentes)

# 13.7. Conclusao da analise de influencia

# Nenhuma observacao ultrapassa os limites
# estabelecidos para a distancia de Cook.

# Contudo, existem observacoes que apresentam
# valores consideravelmente superiores aos restantes.

# O DFFITS permitiu identificar 133 observacoes
# no VIF6 (3.95%) e 128 no VIF10 (3.81%).

# Das 157 observacoes distintas sinalizadas
# pelo DFFITS, 104 sao comuns aos dois modelos.

# Destacam-se as observacoes com ID 2229 e 1904,
# que apresentam os maiores valores de Cook
# e DFFITS em ambas as familias de modelos.

# A observacao 3360 apresenta leverage muito
# elevado, mas uma influencia relativamente
# reduzida devido ao seu pequeno residuo.

# A analise conjunta das medidas de diagnostico
# permitiu identificar observacoes prioritarias
# para a analise de sensibilidade.

# A identificacao de observacoes influentes
# nao implica necessariamente a sua exclusao.

# Optou-se por manter todas as observacoes
# nesta etapa e avaliar posteriormente o impacto
# da sua exclusao nos modelos estimados.