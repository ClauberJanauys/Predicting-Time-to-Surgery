# 7. INCLUSAO DE VARIAVEIS QUALITATIVAS E TEMPORAIS

# 7.1. Inclusao da variavel qualitativa regiao

# 7.1.1. Verificacao da variavel qualitativa

table(dados_modelo$regiao)

# 7.1.2. Estimacao do modelo com a regiao

modelo_regiao <- update(modelo_quantitativo, . ~ . + regiao)

summary(modelo_regiao)

# 7.1.3. Teste F parcial para avaliar a significancia global da regiao

anova(modelo_quantitativo, modelo_regiao)

# 7.1.4. Comparacao da qualidade do ajustamento

# R2
summary(modelo_quantitativo)$r.squared
summary(modelo_regiao)$r.squared

# R2 ajustado
summary(modelo_quantitativo)$adj.r.squared
summary(modelo_regiao)$adj.r.squared

# Quadrado medio dos erros
summary(modelo_quantitativo)$sigma^2
summary(modelo_regiao)$sigma^2

# AIC
AIC(modelo_quantitativo, modelo_regiao)

# BIC
BIC(modelo_quantitativo, modelo_regiao)

# Confirmar a utilizacao da mesma amostra
nobs(modelo_quantitativo)
nobs(modelo_regiao)

# 7.1.5. Reavaliacao da multicolinearidade

vif_regiao <- vif(modelo_regiao)

vif_regiao

# 7.1.6. Conclusao da inclusao da regiao

# A inclusao da regiao nao apresenta significancia
# estatistica global a 5% (p = 0.0848).

# A melhoria do R2 ajustado, QME e AIC e residual,
# enquanto o BIC aumenta consideravelmente.

# A inclusao da regiao tambem agrava a
# multicolinearidade dos preditores quantitativos.

# Assim, a regiao nao sera incluida provisoriamente
# no modelo de referencia.

# O modelo_regiao sera preservado para posterior
# avaliacao de variaveis temporais e interacoes.

# 7.2. Inclusao da variavel temporal ano

# 7.2.1. Verificacao da variavel

table(dados_modelo$ano)

# 7.2.2. Estimacao do modelo com o ano

modelo_ano <- update(modelo_quantitativo, . ~ . + ano)

summary(modelo_ano)

# 7.2.3. Teste F parcial

anova(modelo_quantitativo, modelo_ano)

# 7.2.4. Comparacao da qualidade do ajustamento

# R2
summary(modelo_quantitativo)$r.squared
summary(modelo_ano)$r.squared

# R2 ajustado
summary(modelo_quantitativo)$adj.r.squared
summary(modelo_ano)$adj.r.squared

# Quadrado medio dos erros
summary(modelo_quantitativo)$sigma^2
summary(modelo_ano)$sigma^2

# AIC
AIC(modelo_quantitativo, modelo_ano)

# BIC
BIC(modelo_quantitativo, modelo_ano)

# Confirmar a utilizacao da mesma amostra
nobs(modelo_quantitativo)
nobs(modelo_ano)

# 7.2.5. Reavaliacao da multicolinearidade

vif_ano <- vif(modelo_ano)

sort(vif_ano, decreasing = TRUE)

# Comparar o VIF dos preditores antes e depois

comparacao_vif_ano <- data.frame(
  VIF_antes = vif6,
  VIF_depois = vif_ano[names(vif6)]
)

comparacao_vif_ano$Variacao_percentual <-
  (comparacao_vif_ano$VIF_depois /
     comparacao_vif_ano$VIF_antes - 1)*100

round(comparacao_vif_ano, 2)

# 7.2.6. Conclusao da inclusao do ano

# A variavel ano apresenta significancia estatistica
# e uma associacao negativa com a demora media.

# A sua inclusao melhora o R2 ajustado, QME,
# AIC e BIC.

# O VIF do ano e aceitavel e o impacto sobre
# a multicolinearidade dos restantes preditores
# e relativamente reduzido.

# A variavel outros apresenta uma mudanca de sinal
# apos a inclusao do ano.

# Manter provisoriamente a variavel ano no modelo.

# 7.3. Avaliacao conjunta da regiao e do ano

# 7.3.1. Estimacao do modelo

modelo_regiao_ano <- update(modelo_ano, . ~ . + regiao)

summary(modelo_regiao_ano)

# 7.3.2. Testes F parciais

# Avaliar a significancia global da regiao
# na presenca do ano

anova(modelo_ano, modelo_regiao_ano)

# Avaliar a significancia do ano
# na presenca da regiao

anova(modelo_regiao, modelo_regiao_ano)

# Avaliar a significancia conjunta
# da regiao e do ano

anova(modelo_quantitativo, modelo_regiao_ano)

# 7.3.3. Comparacao dos modelos contextuais

modelos_contextuais <- list(
  Quantitativo = modelo_quantitativo,
  Regiao = modelo_regiao,
  Ano = modelo_ano,
  Regiao_Ano = modelo_regiao_ano
)

resumos_contextuais <- lapply(
  modelos_contextuais, summary
)

comparacao_contextuais <- data.frame(
  Coeficientes_preditores = c(15, 19, 16, 20),
  
  R2 = sapply(
    resumos_contextuais, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_contextuais, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_contextuais, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_contextuais, AIC),
  
  BIC = sapply(modelos_contextuais, BIC),
  
  N = sapply(modelos_contextuais, nobs)
)

round(comparacao_contextuais, 4)

# 7.3.4. Reavaliacao da multicolinearidade

vif_regiao_ano <- vif(modelo_regiao_ano)

vif_regiao_ano

# 7.3.5. Conclusao da avaliacao conjunta da regiao e do ano

# Embora a regiao apresente significancia estatistica
# global na presenca do ano (p = 0.00851), a sua
# inclusao proporciona uma melhoria reduzida
# da capacidade explicativa do modelo.

# A inclusao da regiao acrescenta quatro coeficientes,
# aumenta o BIC e agrava a multicolinearidade
# de varios preditores quantitativos.

# Privilegiando a parcimonia e a interpretabilidade,
# optou-se por nao incluir a regiao provisoriamente.

# Manter o modelo_ano como modelo de referencia
# para a avaliacao da sazonalidade.

# 7.4. Inclusao da variavel qualitativa mes

# 7.4.1. Verificacao da variavel

table(dados_modelo$mes)

# 7.4.2. Estimacao do modelo com o mes

modelo_mes <- update(modelo_ano, . ~ . + mes)

summary(modelo_mes)

# 7.4.3. Teste F parcial para avaliar
# a significancia global do mes

anova(modelo_ano, modelo_mes)

# 7.4.4. Comparacao da qualidade do ajustamento

# R2

summary(modelo_ano)$r.squared
summary(modelo_mes)$r.squared

# R2 ajustado

summary(modelo_ano)$adj.r.squared
summary(modelo_mes)$adj.r.squared

# Quadrado medio dos erros

summary(modelo_ano)$sigma^2
summary(modelo_mes)$sigma^2

# AIC

AIC(modelo_ano, modelo_mes)

# BIC

BIC(modelo_ano, modelo_mes)

# Confirmar a utilizacao da mesma amostra

nobs(modelo_ano)
nobs(modelo_mes)

# 7.4.5. Reavaliacao da multicolinearidade

vif_mes <- vif(modelo_mes)

vif_mes

# Comparar o VIF dos preditores antes e depois
# da inclusao do mes

comparacao_vif_mes <- data.frame(
  VIF_antes = vif_ano,
  
  VIF_depois = vif_mes[names(vif_ano), 1]
)

comparacao_vif_mes$Variacao_percentual <-
  (comparacao_vif_mes$VIF_depois /
     comparacao_vif_mes$VIF_antes - 1)*100

round(comparacao_vif_mes, 2)

# 7.4.6. Conclusao da inclusao do mes

# O mes apresenta significancia estatistica global
# e melhora o R2 ajustado, QME e AIC.

# Contudo, a melhoria da capacidade explicativa
# e relativamente reduzida e o BIC aumenta.

# A inclusao do mes acrescenta onze coeficientes
# e aumenta ligeiramente a multicolinearidade.

# A variavel doentes_saidos_medica deixa de
# apresentar significancia estatistica a 5%.

# Adiar a decisao sobre a inclusao do mes ate
# avaliar a representacao trimestral da sazonalidade.

# 7.5. Inclusao da variavel qualitativa trimestre

# 7.5.1. Verificacao da variavel

table(dados_modelo$trimestre)

# 7.5.2. Estimacao do modelo com o trimestre

modelo_trimestre <- update(modelo_ano, . ~ . + trimestre)

summary(modelo_trimestre)

# 7.5.3. Teste F parcial

anova(modelo_ano, modelo_trimestre)

# 7.5.4. Comparacao da qualidade do ajustamento

# R2

summary(modelo_ano)$r.squared
summary(modelo_trimestre)$r.squared

# R2 ajustado

summary(modelo_ano)$adj.r.squared
summary(modelo_trimestre)$adj.r.squared

# Quadrado medio dos erros

summary(modelo_ano)$sigma^2
summary(modelo_trimestre)$sigma^2

# AIC

AIC(modelo_ano, modelo_trimestre)

# BIC

BIC(modelo_ano, modelo_trimestre)

# Confirmar a utilizacao da mesma amostra

nobs(modelo_ano)
nobs(modelo_trimestre)

# 7.5.5. Reavaliacao da multicolinearidade

vif_trimestre <- vif(modelo_trimestre)

vif_trimestre

# Comparar o VIF dos preditores antes e depois
# da inclusao do trimestre

comparacao_vif_trimestre <- data.frame(
  VIF_antes = vif_ano,
  
  VIF_depois = vif_trimestre[names(vif_ano), 1]
)

comparacao_vif_trimestre$Variacao_percentual <-
  (comparacao_vif_trimestre$VIF_depois /
     comparacao_vif_trimestre$VIF_antes - 1)*100

round(comparacao_vif_trimestre, 2)


# 7.6. COMPARACAO DOS MODELOS CONTEXTUAIS

# 7.6.2. Comparacao global dos modelos

modelos_contextuais <- list(
  Quantitativo = modelo_quantitativo,
  Regiao = modelo_regiao,
  Ano = modelo_ano,
  Regiao_Ano = modelo_regiao_ano,
  Ano_Mes = modelo_mes,
  Ano_Trimestre = modelo_trimestre
)

resumos_contextuais <- lapply(
  modelos_contextuais, summary
)

comparacao_contextuais <- data.frame(
  Coeficientes_preditores = c(15, 19, 16, 20, 27, 19),
  
  R2 = sapply(
    resumos_contextuais, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_contextuais, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_contextuais, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_contextuais, AIC),
  
  BIC = sapply(modelos_contextuais, BIC),
  
  VIF_maximo_quantitativo = c(
    max(vif6),
    max(vif_regiao[names(vif6), 1]),
    max(vif_ano),
    max(vif_regiao_ano[names(vif_ano), 1]),
    max(vif_mes[names(vif_ano), 1]),
    max(vif_trimestre[names(vif_ano), 1])
  ),
  
  N = sapply(modelos_contextuais, nobs)
)

round(comparacao_contextuais, 4)

# Teste F parcial entre os modelos sazonais

anova(modelo_trimestre, modelo_mes)

# 7.6.3. Avaliacao dos modelos contextuais VIF10

# 7.6.4. Estimacao dos modelos

# Modelo quantitativo alternativo
summary(modelo_quantitativo_alternativo)

# Modelo alternativo com regiao
modelo_alt_regiao <- update(
  modelo_quantitativo_alternativo, . ~ . + regiao
)

# Modelo alternativo com ano
modelo_alt_ano <- update(
  modelo_quantitativo_alternativo, . ~ . + ano
)

# Modelo alternativo com regiao e ano
modelo_alt_regiao_ano <- update(
  modelo_alt_ano, . ~ . + regiao
)

# Modelo alternativo com ano e mes
modelo_alt_mes <- update(
  modelo_alt_ano, . ~ . + mes
)

# Modelo alternativo com ano e trimestre
modelo_alt_trimestre <- update(
  modelo_alt_ano, . ~ . + trimestre
)

# 7.6.5. Analise dos modelos estimados

summary(modelo_alt_regiao)

summary(modelo_alt_ano)

summary(modelo_alt_regiao_ano)

summary(modelo_alt_mes)

summary(modelo_alt_trimestre)

# 7.6.6. Testes F parciais

# Contributo da regiao
anova(modelo_quantitativo_alternativo,
      modelo_alt_regiao)

# Contributo do ano
anova(modelo_quantitativo_alternativo,
      modelo_alt_ano)

# Contributo da regiao na presenca do ano
anova(modelo_alt_ano,
      modelo_alt_regiao_ano)

# Contributo do ano na presenca da regiao
anova(modelo_alt_regiao,
      modelo_alt_regiao_ano)

# Contributo conjunto da regiao e do ano
anova(modelo_quantitativo_alternativo,
      modelo_alt_regiao_ano)

# Contributo do mes
anova(modelo_alt_ano,
      modelo_alt_mes)

# Contributo do trimestre
anova(modelo_alt_ano,
      modelo_alt_trimestre)

# Comparacao entre mes e trimestre
# Apos confirmar o encaixe e a mesma amostra

anova(modelo_alt_trimestre,
      modelo_alt_mes)

# 7.6.7. Avaliacao da multicolinearidade

vif_alt_regiao <- vif(modelo_alt_regiao)

vif_alt_ano <- vif(modelo_alt_ano)

vif_alt_regiao_ano <- vif(modelo_alt_regiao_ano)

vif_alt_mes <- vif(modelo_alt_mes)

vif_alt_trimestre <- vif(modelo_alt_trimestre)

# Visualizar os resultados

vif_alt_regiao

sort(vif_alt_ano, decreasing = TRUE)

vif_alt_regiao_ano

vif_alt_mes

vif_alt_trimestre

# 7.6.8. Comparacao dos modelos alternativos

modelos_contextuais_alt <- list(
  Quantitativo = modelo_quantitativo_alternativo,
  Regiao = modelo_alt_regiao,
  Ano = modelo_alt_ano,
  Regiao_Ano = modelo_alt_regiao_ano,
  Ano_Mes = modelo_alt_mes,
  Ano_Trimestre = modelo_alt_trimestre
)

resumos_contextuais_alt <- lapply(
  modelos_contextuais_alt, summary
)

comparacao_contextuais_alt <- data.frame(
  Coeficientes_preditores = c(11, 15, 12, 16, 23, 15),
  
  R2 = sapply(
    resumos_contextuais_alt, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_contextuais_alt, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_contextuais_alt, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_contextuais_alt, AIC),
  
  BIC = sapply(modelos_contextuais_alt, BIC),
  
  VIF_maximo_quantitativo = c(
    max(vif10),
    max(vif_alt_regiao[names(vif10), 1]),
    max(vif_alt_ano),
    max(vif_alt_regiao_ano[names(vif_alt_ano), 1]),
    max(vif_alt_mes[names(vif_alt_ano), 1]),
    max(vif_alt_trimestre[names(vif_alt_ano), 1])
  ),
  
  VIF_elevados = c(
    sum(vif10 >= 10),
    sum(vif_alt_regiao[names(vif10), 1] >= 10),
    sum(vif_alt_ano >= 10),
    sum(vif_alt_regiao_ano[names(vif_alt_ano), 1] >= 10),
    sum(vif_alt_mes[names(vif_alt_ano), 1] >= 10),
    sum(vif_alt_trimestre[names(vif_alt_ano), 1] >= 10)
  ),
  
  N = sapply(modelos_contextuais_alt, nobs)
)

round(comparacao_contextuais_alt, 4)


# 7.6.9. COMPARACAO GLOBAL DAS DUAS FAMILIAS DE MODELOS

# Acrescentar o numero de preditores com VIF elevado
# a tabela da familia VIF6

comparacao_contextuais$VIF_elevados <- c(
  sum(vif6 >= 10),
  sum(vif_regiao[names(vif6), 1] >= 10),
  sum(vif_ano >= 10),
  sum(vif_regiao_ano[names(vif_ano), 1] >= 10),
  sum(vif_mes[names(vif_ano), 1] >= 10),
  sum(vif_trimestre[names(vif_ano), 1] >= 10)
)

# Juntar as duas tabelas

comparacao_contextuais_global <- rbind(
  comparacao_contextuais,
  comparacao_contextuais_alt
)

# Identificar a familia e a especificacao de cada modelo

rownames(comparacao_contextuais_global) <- c(
  "VIF6_Quantitativo",
  "VIF6_Regiao",
  "VIF6_Ano",
  "VIF6_Regiao_Ano",
  "VIF6_Ano_Mes",
  "VIF6_Ano_Trimestre",
  "VIF10_Quantitativo",
  "VIF10_Regiao",
  "VIF10_Ano",
  "VIF10_Regiao_Ano",
  "VIF10_Ano_Mes",
  "VIF10_Ano_Trimestre"
)

round(comparacao_contextuais_global, 4)

# 7.6.10. Testes F parciais entre as duas familias

anova(modelo_quantitativo_alternativo, modelo_quantitativo)
anova(modelo_alt_regiao, modelo_regiao)
anova(modelo_alt_ano, modelo_ano)
anova(modelo_alt_regiao_ano, modelo_regiao_ano)
anova(modelo_alt_mes, modelo_mes)
anova(modelo_alt_trimestre, modelo_trimestre)


# 7.6.11. SELECAO DO MODELO CONTEXTUAL DE REFERENCIA

# A inclusao do ano melhora o ajustamento
# em ambas as familias de modelos.

# A regiao, o mes e o trimestre apresentam
# contributos explicativos adicionais reduzidos
# relativamente ao aumento da complexidade.

# A familia VIF6 apresenta melhor ajustamento,
# menor AIC e menor BIC para especificacoes
# contextuais equivalentes.

# A familia VIF10 apresenta menor complexidade
# e menores problemas de multicolinearidade.

# Selecionar provisoriamente os dois modelos

modelo_contextual <- modelo_ano

modelo_contextual_alternativo <- modelo_alt_ano

# Visualizar os modelos selecionados

summary(modelo_contextual)

summary(modelo_contextual_alternativo)

# Comparar as formulas

formula(modelo_contextual)

formula(modelo_contextual_alternativo)

# Comparar a multicolinearidade

sort(vif(modelo_contextual), decreasing = TRUE)

sort(vif(modelo_contextual_alternativo), decreasing = TRUE)

# Comparar os criterios de informacao

AIC(modelo_contextual, modelo_contextual_alternativo)

BIC(modelo_contextual, modelo_contextual_alternativo)


# 8. INTERACOES QUANTITATIVAS X QUALITATIVAS

# 8.1. Interacao entre cirurgias de ambulatorio e trimestre

# 8.1.1. Modelos aditivos de referencia

modelo_aditivo_trimestre <- modelo_trimestre

modelo_alt_aditivo_trimestre <- modelo_alt_trimestre

# 8.1.2. Estimacao dos modelos com interacao

# Familia VIF6

modelo_interacao1 <- update(
  modelo_aditivo_trimestre,
  . ~ . + cirurgias_ambulatorio:trimestre
)

summary(modelo_interacao1)

# Familia VIF10

modelo_alt_interacao1 <- update(
  modelo_alt_aditivo_trimestre,
  . ~ . + cirurgias_ambulatorio:trimestre
)

summary(modelo_alt_interacao1)

# 8.1.3. Testes F parciais

# Avaliar exclusivamente o contributo da interacao

# Familia VIF6

anova(modelo_aditivo_trimestre, modelo_interacao1)

# Familia VIF10

anova(modelo_alt_aditivo_trimestre, modelo_alt_interacao1)

# Avaliar o contributo conjunto do trimestre e da interacao

# Familia VIF6

anova(modelo_contextual, modelo_interacao1)

# Familia VIF10

anova(modelo_contextual_alternativo, modelo_alt_interacao1)

# 8.1.4. Comparacao da qualidade do ajustamento

modelos_interacao1 <- list(
  VIF6_Contextual = modelo_contextual,
  VIF6_Aditivo = modelo_aditivo_trimestre,
  VIF6_Interacao = modelo_interacao1,
  
  VIF10_Contextual = modelo_contextual_alternativo,
  VIF10_Aditivo = modelo_alt_aditivo_trimestre,
  VIF10_Interacao = modelo_alt_interacao1
)

resumos_interacao1 <- lapply(
  modelos_interacao1, summary
)

comparacao_interacao1 <- data.frame(
  Coeficientes_preditores = c(16, 19, 22, 12, 15, 18),
  
  R2 = sapply(
    resumos_interacao1, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_interacao1, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_interacao1, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_interacao1, AIC),
  
  BIC = sapply(modelos_interacao1, BIC),
  
  N = sapply(modelos_interacao1, nobs)
)

round(comparacao_interacao1, 4)

# 8.1.5. Reavaliacao da multicolinearidade

# Familia VIF6

vif_interacao1 <- vif(modelo_interacao1)

vif_interacao1

# Familia VIF10

vif_alt_interacao1 <- vif(modelo_alt_interacao1)

vif_alt_interacao1

# 8.1.6. Estimacao dos declives por trimestre

# Familia VIF6

coef_interacao1 <- coef(modelo_interacao1)

declives_interacao1 <- c(
  coef_interacao1["cirurgias_ambulatorio"],
  
  coef_interacao1["cirurgias_ambulatorio"] +
    coef_interacao1["cirurgias_ambulatorio:trimestre2"],
  
  coef_interacao1["cirurgias_ambulatorio"] +
    coef_interacao1["cirurgias_ambulatorio:trimestre3"],
  
  coef_interacao1["cirurgias_ambulatorio"] +
    coef_interacao1["cirurgias_ambulatorio:trimestre4"]
)

names(declives_interacao1) <- c("T1", "T2", "T3", "T4")

declives_interacao1


# Familia VIF10

coef_alt_interacao1 <- coef(modelo_alt_interacao1)

declives_alt_interacao1 <- c(
  coef_alt_interacao1["cirurgias_ambulatorio"],
  
  coef_alt_interacao1["cirurgias_ambulatorio"] +
    coef_alt_interacao1["cirurgias_ambulatorio:trimestre2"],
  
  coef_alt_interacao1["cirurgias_ambulatorio"] +
    coef_alt_interacao1["cirurgias_ambulatorio:trimestre3"],
  
  coef_alt_interacao1["cirurgias_ambulatorio"] +
    coef_alt_interacao1["cirurgias_ambulatorio:trimestre4"]
)

names(declives_alt_interacao1) <- c("T1", "T2", "T3", "T4")

declives_alt_interacao1


# Comparacao dos declives entre as duas familias

comparacao_declives1 <- data.frame(
  VIF6 = declives_interacao1,
  VIF10 = declives_alt_interacao1
)

comparacao_declives1

# 8.1.7. Conclusao da primeira interacao

# A interacao entre cirurgias de ambulatorio
# e trimestre nao apresenta significancia global
# em nenhuma das familias de modelos.

# O seu contributo explicativo adicional
# e inferior a 0.1% em ambas as familias.

# A inclusao da interacao reduz o R2 ajustado,
# aumenta o AIC e o BIC e agrava a
# multicolinearidade de alguns termos.

# Optou-se por nao incluir esta interacao.

# Manter os modelos contextuais de referencia.

# 8.2. Interacao entre camas cirurgicas e trimestre

# 8.2.1. Modelos aditivos de referencia

# Reutilizar:
# modelo_aditivo_trimestre
# modelo_alt_aditivo_trimestre

# 8.2.2. Estimacao dos modelos com interacao

# Familia VIF6

modelo_interacao2 <- update(
  modelo_aditivo_trimestre,
  . ~ . + camas_cirurgicas:trimestre
)

summary(modelo_interacao2)

# Familia VIF10

modelo_alt_interacao2 <- update(
  modelo_alt_aditivo_trimestre,
  . ~ . + camas_cirurgicas:trimestre
)

summary(modelo_alt_interacao2)

# 8.2.3. Testes F parciais

# Avaliar exclusivamente o contributo da interacao

# Familia VIF6

anova(modelo_aditivo_trimestre, modelo_interacao2)

# Familia VIF10

anova(modelo_alt_aditivo_trimestre, modelo_alt_interacao2)


# Avaliar o contributo conjunto do trimestre
# e da interacao

# Familia VIF6

anova(modelo_contextual, modelo_interacao2)

# Familia VIF10

anova(modelo_contextual_alternativo, modelo_alt_interacao2)

# 8.2.4. Comparacao da qualidade do ajustamento

modelos_interacao2 <- list(
  VIF6_Contextual = modelo_contextual,
  VIF6_Aditivo = modelo_aditivo_trimestre,
  VIF6_Interacao = modelo_interacao2,
  
  VIF10_Contextual = modelo_contextual_alternativo,
  VIF10_Aditivo = modelo_alt_aditivo_trimestre,
  VIF10_Interacao = modelo_alt_interacao2
)

resumos_interacao2 <- lapply(
  modelos_interacao2, summary
)

comparacao_interacao2 <- data.frame(
  Coeficientes_preditores = c(16, 19, 22, 12, 15, 18),
  
  R2 = sapply(
    resumos_interacao2, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_interacao2, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_interacao2, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_interacao2, AIC),
  
  BIC = sapply(modelos_interacao2, BIC),
  
  N = sapply(modelos_interacao2, nobs)
)

round(comparacao_interacao2, 4)

# 8.2.5. Reavaliacao da multicolinearidade

# Familia VIF6

vif_interacao2 <- vif(modelo_interacao2)

vif_interacao2

# Familia VIF10

vif_alt_interacao2 <- vif(modelo_alt_interacao2)

vif_alt_interacao2

# 8.2.6. Estimacao dos declives por trimestre

# Familia VIF6

coef_interacao2 <- coef(modelo_interacao2)

declives_interacao2 <- c(
  coef_interacao2["camas_cirurgicas"],
  
  coef_interacao2["camas_cirurgicas"] +
    coef_interacao2["camas_cirurgicas:trimestre2"],
  
  coef_interacao2["camas_cirurgicas"] +
    coef_interacao2["camas_cirurgicas:trimestre3"],
  
  coef_interacao2["camas_cirurgicas"] +
    coef_interacao2["camas_cirurgicas:trimestre4"]
)

names(declives_interacao2) <- c("T1", "T2", "T3", "T4")

declives_interacao2


# Familia VIF10

coef_alt_interacao2 <- coef(modelo_alt_interacao2)

declives_alt_interacao2 <- c(
  coef_alt_interacao2["camas_cirurgicas"],
  
  coef_alt_interacao2["camas_cirurgicas"] +
    coef_alt_interacao2["camas_cirurgicas:trimestre2"],
  
  coef_alt_interacao2["camas_cirurgicas"] +
    coef_alt_interacao2["camas_cirurgicas:trimestre3"],
  
  coef_alt_interacao2["camas_cirurgicas"] +
    coef_alt_interacao2["camas_cirurgicas:trimestre4"]
)

names(declives_alt_interacao2) <- c("T1", "T2", "T3", "T4")

declives_alt_interacao2


# Comparacao dos declives entre as duas familias

comparacao_declives2 <- data.frame(
  VIF6 = declives_interacao2,
  VIF10 = declives_alt_interacao2
)

comparacao_declives2

# 8.2.7. Conclusao da segunda interacao

# A interacao entre camas cirurgicas e trimestre
# nao apresenta significancia estatistica global
# em nenhuma das familias de modelos.

# Os declives estimados sao muito semelhantes
# entre os quatro trimestres.

# A inclusao da interacao reduz o R2 ajustado,
# aumenta o AIC e o BIC e agrava a multicolinearidade.

# Optou-se por nao incluir esta interacao.

# Manter os modelos contextuais de referencia.

# 8.3. Interacao entre camas cirurgicas e regiao

# 8.3.1. Modelos aditivos de referencia

modelo_aditivo_regiao <- modelo_regiao_ano

modelo_alt_aditivo_regiao <- modelo_alt_regiao_ano

# 8.3.2. Estimacao dos modelos com interacao

# Familia VIF6

modelo_interacao3 <- update(
  modelo_aditivo_regiao,
  . ~ . + camas_cirurgicas:regiao
)

summary(modelo_interacao3)

# Familia VIF10

modelo_alt_interacao3 <- update(
  modelo_alt_aditivo_regiao,
  . ~ . + camas_cirurgicas:regiao
)

summary(modelo_alt_interacao3)

# 8.3.3. Testes F parciais

# Avaliar exclusivamente o contributo da interacao

# Familia VIF6

anova(modelo_aditivo_regiao, modelo_interacao3)

# Familia VIF10

anova(modelo_alt_aditivo_regiao, modelo_alt_interacao3)


# Avaliar o contributo conjunto da regiao
# e da interacao

# Familia VIF6

anova(modelo_contextual, modelo_interacao3)

# Familia VIF10

anova(modelo_contextual_alternativo, modelo_alt_interacao3)

# 8.3.4. Comparacao da qualidade do ajustamento

modelos_interacao3 <- list(
  VIF6_Contextual = modelo_contextual,
  VIF6_Aditivo = modelo_aditivo_regiao,
  VIF6_Interacao = modelo_interacao3,
  
  VIF10_Contextual = modelo_contextual_alternativo,
  VIF10_Aditivo = modelo_alt_aditivo_regiao,
  VIF10_Interacao = modelo_alt_interacao3
)

resumos_interacao3 <- lapply(
  modelos_interacao3, summary
)

comparacao_interacao3 <- data.frame(
  Coeficientes_preditores = c(16, 20, 24, 12, 16, 20),
  
  R2 = sapply(
    resumos_interacao3, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_interacao3, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_interacao3, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_interacao3, AIC),
  
  BIC = sapply(modelos_interacao3, BIC),
  
  N = sapply(modelos_interacao3, nobs)
)

round(comparacao_interacao3, 4)

# 8.3.5. Reavaliacao da multicolinearidade

# Familia VIF6

vif_interacao3 <- vif(modelo_interacao3)

vif_interacao3

# Familia VIF10

vif_alt_interacao3 <- vif(modelo_alt_interacao3)

vif_alt_interacao3

# 8.3.6. Estimacao dos declives por regiao

# Familia VIF6

coef_interacao3 <- coef(modelo_interacao3)

declives_interacao3 <- c(
  coef_interacao3["camas_cirurgicas"],
  
  coef_interacao3["camas_cirurgicas"] +
    coef_interacao3["camas_cirurgicas:regiaoRegião de Saúde do Algarve"],
  
  coef_interacao3["camas_cirurgicas"] +
    coef_interacao3["camas_cirurgicas:regiaoRegião de Saúde do Centro"],
  
  coef_interacao3["camas_cirurgicas"] +
    coef_interacao3["camas_cirurgicas:regiaoRegião de Saúde LVT"],
  
  coef_interacao3["camas_cirurgicas"] +
    coef_interacao3["camas_cirurgicas:regiaoRegião de Saúde Norte"]
)

names(declives_interacao3) <- c(
  "Alentejo", "Algarve", "Centro", "LVT", "Norte"
)

declives_interacao3


# Familia VIF10

coef_alt_interacao3 <- coef(modelo_alt_interacao3)

declives_alt_interacao3 <- c(
  coef_alt_interacao3["camas_cirurgicas"],
  
  coef_alt_interacao3["camas_cirurgicas"] +
    coef_alt_interacao3["camas_cirurgicas:regiaoRegião de Saúde do Algarve"],
  
  coef_alt_interacao3["camas_cirurgicas"] +
    coef_alt_interacao3["camas_cirurgicas:regiaoRegião de Saúde do Centro"],
  
  coef_alt_interacao3["camas_cirurgicas"] +
    coef_alt_interacao3["camas_cirurgicas:regiaoRegião de Saúde LVT"],
  
  coef_alt_interacao3["camas_cirurgicas"] +
    coef_alt_interacao3["camas_cirurgicas:regiaoRegião de Saúde Norte"]
)

names(declives_alt_interacao3) <- c(
  "Alentejo", "Algarve", "Centro", "LVT", "Norte"
)

declives_alt_interacao3


# Comparacao dos declives entre as duas familias

comparacao_declives3 <- data.frame(
  VIF6 = declives_interacao3,
  VIF10 = declives_alt_interacao3
)

comparacao_declives3

# 8.3.8. Analise da distribuicao das camas
# cirurgicas por regiao

# Numero de observacoes por regiao

table(dados_modelo$regiao)

# Numero de hospitais por regiao

table(
  unique(dados_modelo[, c("regiao", "hospital")])$regiao
)

# Estatisticas descritivas por regiao

tapply(
  dados_modelo$camas_cirurgicas,
  dados_modelo$regiao,
  summary
)

# Desvio-padrao por regiao

tapply(
  dados_modelo$camas_cirurgicas,
  dados_modelo$regiao,
  sd
)

# Amplitude dos valores por regiao

tapply(
  dados_modelo$camas_cirurgicas,
  dados_modelo$regiao,
  range
)

# Distribuicao das camas cirurgicas por regiao

boxplot(
  camas_cirurgicas ~ regiao,
  data = dados_modelo,
  names = c("Alentejo", "Algarve", "Centro", "LVT", "Norte"),
  xlab = "Regiao",
  ylab = "Numero de camas cirurgicas",
  main = "Distribuicao das camas cirurgicas por regiao",
  col = "steelblue"
)

# 8.3.9. Conclusao da terceira interacao

# A interacao entre camas cirurgicas e regiao
# apresenta significancia estatistica global
# e melhora a qualidade do ajustamento
# em ambas as familias de modelos.

# Contudo, a sua inclusao agrava substancialmente
# os indicadores de multicolinearidade por termo.

# A analise exploratoria evidencia:
# - Representatividade hospitalar desigual entre regioes;
# - Apenas uma instituicao hospitalar no Algarve;
# - Reduzida variabilidade das camas no Algarve;
# - Ausencia de sobreposicao entre alguns intervalos;
# - Distribuicoes heterogeneas entre regioes.

# Estas caracteristicas dificultam a interpretacao
# e a generalizacao dos declives regionais.

# Optou-se por nao incluir provisoriamente a interacao,
# privilegiando a parcimonia e a interpretabilidade.

# Preservar os modelos estimados para eventual
# analise de sensibilidade.

# Manter os modelos contextuais de referencia.

# 8.4. Interacao entre medicos internos e regiao

# 8.4.1. Analise exploratoria da variavel por regiao

# Estatisticas descritivas

tapply(
  dados_modelo$medicos_internos,
  dados_modelo$regiao,
  summary
)

# Desvio-padrao por regiao

tapply(
  dados_modelo$medicos_internos,
  dados_modelo$regiao,
  sd
)

# Distribuicao dos medicos internos por regiao

boxplot(
  medicos_internos ~ regiao,
  data = dados_modelo,
  names = c("Alentejo", "Algarve", "Centro", "LVT", "Norte"),
  xlab = "Regiao",
  ylab = "Numero de medicos internos",
  main = "Distribuicao dos medicos internos por regiao",
  col = "steelblue"
)

# 8.4.2. Estimacao dos modelos com interacao

# Familia VIF6

modelo_interacao4 <- update(
  modelo_aditivo_regiao,
  . ~ . + medicos_internos:regiao
)

summary(modelo_interacao4)

# Familia VIF10

modelo_alt_interacao4 <- update(
  modelo_alt_aditivo_regiao,
  . ~ . + medicos_internos:regiao
)

summary(modelo_alt_interacao4)

# 8.4.3. Testes F parciais

# Avaliar exclusivamente o contributo da interacao

# Familia VIF6

anova(modelo_aditivo_regiao, modelo_interacao4)

# Familia VIF10

anova(modelo_alt_aditivo_regiao, modelo_alt_interacao4)

# Avaliar o contributo conjunto da regiao e da interacao

# Familia VIF6

anova(modelo_contextual, modelo_interacao4)

# Familia VIF10

anova(modelo_contextual_alternativo, modelo_alt_interacao4)

# 8.4.4. Comparacao da qualidade do ajustamento

modelos_interacao4 <- list(
  VIF6_Contextual = modelo_contextual,
  VIF6_Aditivo = modelo_aditivo_regiao,
  VIF6_Interacao = modelo_interacao4,
  
  VIF10_Contextual = modelo_contextual_alternativo,
  VIF10_Aditivo = modelo_alt_aditivo_regiao,
  VIF10_Interacao = modelo_alt_interacao4
)

resumos_interacao4 <- lapply(
  modelos_interacao4, summary
)

comparacao_interacao4 <- data.frame(
  Coeficientes_preditores = c(16, 20, 24, 12, 16, 20),
  
  R2 = sapply(
    resumos_interacao4, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_interacao4, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_interacao4, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_interacao4, AIC),
  
  BIC = sapply(modelos_interacao4, BIC),
  
  N = sapply(modelos_interacao4, nobs)
)

round(comparacao_interacao4, 4)

# 8.4.5. Reavaliacao da multicolinearidade

# Familia VIF6

vif_interacao4 <- vif(modelo_interacao4)

vif_interacao4

# Familia VIF10

vif_alt_interacao4 <- vif(modelo_alt_interacao4)

vif_alt_interacao4

# 8.4.6. Estimacao dos declives por regiao

# Familia VIF6

coef_interacao4 <- coef(modelo_interacao4)

declives_interacao4 <- c(
  coef_interacao4["medicos_internos"],
  
  coef_interacao4["medicos_internos"] +
    coef_interacao4["medicos_internos:regiaoRegião de Saúde do Algarve"],
  
  coef_interacao4["medicos_internos"] +
    coef_interacao4["medicos_internos:regiaoRegião de Saúde do Centro"],
  
  coef_interacao4["medicos_internos"] +
    coef_interacao4["medicos_internos:regiaoRegião de Saúde LVT"],
  
  coef_interacao4["medicos_internos"] +
    coef_interacao4["medicos_internos:regiaoRegião de Saúde Norte"]
)

names(declives_interacao4) <- c(
  "Alentejo", "Algarve", "Centro", "LVT", "Norte"
)

declives_interacao4


# Familia VIF10

coef_alt_interacao4 <- coef(modelo_alt_interacao4)

declives_alt_interacao4 <- c(
  coef_alt_interacao4["medicos_internos"],
  
  coef_alt_interacao4["medicos_internos"] +
    coef_alt_interacao4["medicos_internos:regiaoRegião de Saúde do Algarve"],
  
  coef_alt_interacao4["medicos_internos"] +
    coef_alt_interacao4["medicos_internos:regiaoRegião de Saúde do Centro"],
  
  coef_alt_interacao4["medicos_internos"] +
    coef_alt_interacao4["medicos_internos:regiaoRegião de Saúde LVT"],
  
  coef_alt_interacao4["medicos_internos"] +
    coef_alt_interacao4["medicos_internos:regiaoRegião de Saúde Norte"]
)

names(declives_alt_interacao4) <- c(
  "Alentejo", "Algarve", "Centro", "LVT", "Norte"
)

declives_alt_interacao4


# Comparacao dos declives entre as duas familias

comparacao_declives4 <- data.frame(
  VIF6 = declives_interacao4,
  VIF10 = declives_alt_interacao4
)

comparacao_declives4

# 8.4.7. Conclusao da quarta interacao

# A interacao entre medicos internos e regiao
# apresenta significancia estatistica global
# em ambas as familias de modelos.

# A sua inclusao melhora o R2 ajustado,
# QME, AIC e BIC.

# Contudo, verifica-se um agravamento expressivo
# dos indicadores de multicolinearidade por termo,
# particularmente nos medicos internos.

# Existem ainda limitacoes na representatividade
# hospitalar e na sobreposicao dos intervalos
# de valores observados entre algumas regioes.

# Considerou-se que a melhoria do ajustamento
# nao compensa o agravamento da multicolinearidade,
# o aumento da complexidade e as dificuldades
# de interpretacao dos coeficientes.

# Optou-se por nao incluir a interacao em nenhuma
# das familias de modelos, privilegiando a
# parcimonia e a interpretabilidade.

# Manter os modelos contextuais de referencia.

# 8.5. Interacao entre cirurgias de ambulatorio
# e regiao

# 8.5.1. Analise exploratoria da variavel por regiao

tapply(
  dados_modelo$cirurgias_ambulatorio,
  dados_modelo$regiao,
  summary
)

tapply(
  dados_modelo$cirurgias_ambulatorio,
  dados_modelo$regiao,
  sd
)

boxplot(
  cirurgias_ambulatorio ~ regiao,
  data = dados_modelo,
  names = c("Alentejo", "Algarve", "Centro", "LVT", "Norte"),
  xlab = "Regiao",
  ylab = "Numero de cirurgias de ambulatorio",
  main = "Distribuicao das cirurgias de ambulatorio por regiao",
  col = "steelblue"
)

# 8.5.2. Estimacao dos modelos com interacao

# Familia VIF6

modelo_interacao5 <- update(
  modelo_aditivo_regiao,
  . ~ . + cirurgias_ambulatorio:regiao
)

summary(modelo_interacao5)

# Familia VIF10

modelo_alt_interacao5 <- update(
  modelo_alt_aditivo_regiao,
  . ~ . + cirurgias_ambulatorio:regiao
)

summary(modelo_alt_interacao5)

# 8.5.3. Testes F parciais

# Avaliar exclusivamente o contributo da interacao

anova(modelo_aditivo_regiao, modelo_interacao5)

anova(modelo_alt_aditivo_regiao, modelo_alt_interacao5)

# Avaliar o contributo conjunto da regiao e da interacao

anova(modelo_contextual, modelo_interacao5)

anova(modelo_contextual_alternativo, modelo_alt_interacao5)

# 8.5.4. Comparacao da qualidade do ajustamento

modelos_interacao5 <- list(
  VIF6_Contextual = modelo_contextual,
  VIF6_Aditivo = modelo_aditivo_regiao,
  VIF6_Interacao = modelo_interacao5,
  
  VIF10_Contextual = modelo_contextual_alternativo,
  VIF10_Aditivo = modelo_alt_aditivo_regiao,
  VIF10_Interacao = modelo_alt_interacao5
)

resumos_interacao5 <- lapply(
  modelos_interacao5, summary
)

comparacao_interacao5 <- data.frame(
  Coeficientes_preditores = c(16, 20, 24, 12, 16, 20),
  
  R2 = sapply(
    resumos_interacao5, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_interacao5, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_interacao5, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_interacao5, AIC),
  
  BIC = sapply(modelos_interacao5, BIC),
  
  N = sapply(modelos_interacao5, nobs)
)

round(comparacao_interacao5, 4)

# 8.5.5. Reavaliacao da multicolinearidade

# Familia VIF6

vif_interacao5 <- vif(modelo_interacao5)

vif_interacao5

# Familia VIF10

vif_alt_interacao5 <- vif(modelo_alt_interacao5)

vif_alt_interacao5

# 8.5.6. Estimacao dos declives por regiao

# Familia VIF6

coef_interacao5 <- coef(modelo_interacao5)

declives_interacao5 <- c(
  coef_interacao5["cirurgias_ambulatorio"],
  
  coef_interacao5["cirurgias_ambulatorio"] +
    coef_interacao5["cirurgias_ambulatorio:regiaoRegião de Saúde do Algarve"],
  
  coef_interacao5["cirurgias_ambulatorio"] +
    coef_interacao5["cirurgias_ambulatorio:regiaoRegião de Saúde do Centro"],
  
  coef_interacao5["cirurgias_ambulatorio"] +
    coef_interacao5["cirurgias_ambulatorio:regiaoRegião de Saúde LVT"],
  
  coef_interacao5["cirurgias_ambulatorio"] +
    coef_interacao5["cirurgias_ambulatorio:regiaoRegião de Saúde Norte"]
)

names(declives_interacao5) <- c(
  "Alentejo", "Algarve", "Centro", "LVT", "Norte"
)

declives_interacao5


# Familia VIF10

coef_alt_interacao5 <- coef(modelo_alt_interacao5)

declives_alt_interacao5 <- c(
  coef_alt_interacao5["cirurgias_ambulatorio"],
  
  coef_alt_interacao5["cirurgias_ambulatorio"] +
    coef_alt_interacao5["cirurgias_ambulatorio:regiaoRegião de Saúde do Algarve"],
  
  coef_alt_interacao5["cirurgias_ambulatorio"] +
    coef_alt_interacao5["cirurgias_ambulatorio:regiaoRegião de Saúde do Centro"],
  
  coef_alt_interacao5["cirurgias_ambulatorio"] +
    coef_alt_interacao5["cirurgias_ambulatorio:regiaoRegião de Saúde LVT"],
  
  coef_alt_interacao5["cirurgias_ambulatorio"] +
    coef_alt_interacao5["cirurgias_ambulatorio:regiaoRegião de Saúde Norte"]
)

names(declives_alt_interacao5) <- c(
  "Alentejo", "Algarve", "Centro", "LVT", "Norte"
)

declives_alt_interacao5


# Comparacao dos declives entre as duas familias

comparacao_declives5 <- data.frame(
  VIF6 = declives_interacao5,
  VIF10 = declives_alt_interacao5
)

comparacao_declives5

# 8.5.7. Conclusao da quinta interacao

# A interacao entre cirurgias de ambulatorio
# e regiao apresenta significancia estatistica
# global em ambas as familias de modelos.

# A sua inclusao melhora o R2 ajustado,
# QME, AIC e BIC.

# Apesar da maior sobreposicao dos intervalos
# observados entre regioes e dos indicadores
# de multicolinearidade mais favoraveis
# relativamente as restantes interacoes regionais,
# continua a verificar-se um agravamento
# substancial da multicolinearidade por termo.

# Considerou-se que a melhoria do ajustamento
# nao compensa o aumento da complexidade
# e da multicolinearidade dos modelos.

# Optou-se por nao incluir a interacao em nenhuma
# das familias de modelos, privilegiando a
# parcimonia e a interpretabilidade.

# Manter os modelos contextuais de referencia.


# 8.6. COMPARACAO GLOBAL DAS INTERACOES

# 8.6.1. Comparacao global dos modelos

comparacao_interacoes_global <- rbind(
  comparacao_interacao1[c(1, 4), ],
  comparacao_interacao1[c(3, 6), ],
  comparacao_interacao2[c(3, 6), ],
  comparacao_interacao3[c(3, 6), ],
  comparacao_interacao4[c(3, 6), ],
  comparacao_interacao5[c(3, 6), ]
)

rownames(comparacao_interacoes_global) <- c(
  "VIF6_Contextual",
  "VIF10_Contextual",
  "VIF6_Interacao1",
  "VIF10_Interacao1",
  "VIF6_Interacao2",
  "VIF10_Interacao2",
  "VIF6_Interacao3",
  "VIF10_Interacao3",
  "VIF6_Interacao4",
  "VIF10_Interacao4",
  "VIF6_Interacao5",
  "VIF10_Interacao5"
)

round(comparacao_interacoes_global, 4)

# 8.6.3. Conclusao das interacoes
# quantitativas x qualitativas

# As interacoes com o trimestre nao apresentam
# significancia estatistica global.

# As interacoes com a regiao apresentam
# significancia estatistica global e melhoram
# a qualidade do ajustamento.

# Contudo, considerou-se que os ganhos obtidos
# nao compensam o agravamento da multicolinearidade,
# o aumento da complexidade e as limitacoes
# na representatividade hospitalar das regioes.

# Optou-se por nao incluir nenhuma das
# interacoes quantitativas x qualitativas testadas.


# 9. INTERACAO ENTRE VARIAVEIS QUANTITATIVAS

# 9.1. Fundamentacao da interacao

# As cirurgias de ambulatorio e os doentes saidos
# da especialidade cirurgica representam duas
# dimensoes distintas da atividade hospitalar.

# Pretende-se avaliar se a associacao entre
# a atividade cirurgica de ambulatorio e a
# demora media antes da cirurgia depende
# do volume de atividade do internamento cirurgico.

# A potencial utilizacao de recursos hospitalares
# comuns fundamenta a avaliacao desta interacao.

# A interacao sera avaliada nas duas familias
# de modelos, mantendo os restantes preditores.

# 9.2. Estimacao dos modelos com interacao

# Familia VIF6

modelo_interacao_q <- update(
  modelo_contextual,
  . ~ . + cirurgias_ambulatorio:doentes_saidos_cirurgica
)

summary(modelo_interacao_q)


# Familia VIF10

modelo_alt_interacao_q <- update(
  modelo_contextual_alternativo,
  . ~ . + cirurgias_ambulatorio:doentes_saidos_cirurgica
)

summary(modelo_alt_interacao_q)

# 9.3. Testes F parciais

# Familia VIF6

anova(modelo_contextual, modelo_interacao_q)

# Familia VIF10

anova(modelo_contextual_alternativo, modelo_alt_interacao_q)

# 9.4. Comparacao da qualidade do ajustamento

modelos_interacao_q <- list(
  VIF6_Contextual = modelo_contextual,
  VIF6_Interacao = modelo_interacao_q,
  VIF10_Contextual = modelo_contextual_alternativo,
  VIF10_Interacao = modelo_alt_interacao_q
)

resumos_interacao_q <- lapply(
  modelos_interacao_q, summary
)

comparacao_interacao_q <- data.frame(
  Coeficientes_preditores = c(16, 17, 12, 13),
  
  R2 = sapply(
    resumos_interacao_q, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_interacao_q, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_interacao_q, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_interacao_q, AIC),
  
  BIC = sapply(modelos_interacao_q, BIC),
  
  N = sapply(modelos_interacao_q, nobs)
)

round(comparacao_interacao_q, 4)

# 9.5. Reavaliacao da multicolinearidade

# Familia VIF6

vif_interacao_q <- vif(modelo_interacao_q)

sort(vif_ano, decreasing = TRUE)

sort(vif_interacao_q, decreasing = TRUE)


# Familia VIF10

vif_alt_interacao_q <- vif(modelo_alt_interacao_q)

sort(vif_alt_ano, decreasing = TRUE)

sort(vif_alt_interacao_q, decreasing = TRUE)

comparacao_vif_interacao_q <- data.frame(
  VIF_maximo = c(
    max(vif_ano),
    max(vif_interacao_q),
    max(vif_alt_ano),
    max(vif_alt_interacao_q)
  ),
  
  VIF_elevados = c(
    sum(vif_ano >= 10),
    sum(vif_interacao_q >= 10),
    sum(vif_alt_ano >= 10),
    sum(vif_alt_interacao_q >= 10)
  )
)

rownames(comparacao_vif_interacao_q) <- c(
  "VIF6_Contextual",
  "VIF6_Interacao",
  "VIF10_Contextual",
  "VIF10_Interacao"
)

round(comparacao_vif_interacao_q, 4)

# 9.7. Conclusao da interacao quantitativa

# A interacao entre cirurgias de ambulatorio
# e doentes saidos da especialidade cirurgica
# apresenta significancia estatistica
# em ambas as familias de modelos.

# Apesar da melhoria do AIC e BIC,
# os ganhos no R2 ajustado e QME sao reduzidos,
# assim como o contributo explicativo exclusivo
# da interacao, avaliado pelo R2 parcial.

# Verifica-se ainda um agravamento dos indicadores
# de multicolinearidade por termo, particularmente
# nos preditores envolvidos na interacao.

# Considerou-se que os ganhos obtidos nao
# justificam o aumento da complexidade
# e da multicolinearidade dos modelos.

# Optou-se por nao incluir a interacao em nenhuma
# das familias de modelos, privilegiando a
# parcimonia e a interpretabilidade.

# Manter os modelos contextuais de referencia.