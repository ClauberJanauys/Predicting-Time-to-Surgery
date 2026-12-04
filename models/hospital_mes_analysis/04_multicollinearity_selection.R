# 5. ANALISE DA MULTICOLINEARIDADE

# 5.1. Dependencias lineares exatas

alias(modelo_completo)

# 5.2. Calculo do VIF

# Calcular VIF
valores_vif <- vif(modelo_completo)

# Ordenar por ordem decrescente
sort(valores_vif, decreasing = TRUE)

# Representacao grafica do VIF

vif_ordenado <- sort(valores_vif)

par(mar = c(5, 10, 4, 2))

barplot(
  vif_ordenado,
  horiz = TRUE,
  las = 1,
  col = ifelse(vif_ordenado >= 10, "tomato",
               ifelse(vif_ordenado > 3,
                      "orange", "steelblue")),
  main = "Variance Inflation Factor (VIF)",
  xlab = "VIF",
  cex.names = 0.8
)

par(mar = c(5.1, 4.1, 4.1, 2.1))

# 5.3. Tratamento da multicolinearidade

# 5.3.1. Remocao do total geral de recursos humanos

modelo_vif1 <- update(modelo_completo, . ~ . - total_geral)

summary(modelo_vif1)

# Recalcular o VIF apos a remocao

vif1 <- vif(modelo_vif1)

sort(vif1, decreasing = TRUE)

# Comparar os modelos antes e depois da remocao

# R2 ajustado
summary(modelo_completo)$adj.r.squared
summary(modelo_vif1)$adj.r.squared

# Quadrado medio dos erros
summary(modelo_completo)$sigma^2
summary(modelo_vif1)$sigma^2

# AIC e BIC
AIC(modelo_completo, modelo_vif1)
BIC(modelo_completo, modelo_vif1)

# Teste F parcial
anova(modelo_vif1, modelo_completo)

# Comparar os valores de VIF

comparacao_vif1 <- data.frame(
  VIF_antes = valores_vif[names(vif1)],
  VIF_depois = vif1
)

comparacao_vif1$Reducao_percentual <-
  (1 - comparacao_vif1$VIF_depois /
     comparacao_vif1$VIF_antes)*100

round(comparacao_vif1, 2)

# 5.3.2. Remocao da variavel enfermeiros

modelo_vif2 <- update(modelo_vif1, . ~ . - enfermeiros)

summary(modelo_vif2)

vif2 <- vif(modelo_vif2)

sort(vif2, decreasing = TRUE)

# R2 ajustado
summary(modelo_vif1)$adj.r.squared
summary(modelo_vif2)$adj.r.squared

# Quadrado medio dos erros
summary(modelo_vif1)$sigma^2
summary(modelo_vif2)$sigma^2

# AIC e BIC
AIC(modelo_vif1, modelo_vif2)
BIC(modelo_vif1, modelo_vif2)

# Teste F parcial
anova(modelo_vif2, modelo_vif1)

comparacao_vif2 <- data.frame(
  VIF_antes = vif1[names(vif2)],
  VIF_depois = vif2
)

comparacao_vif2$Reducao_percentual <-
  (1 - comparacao_vif2$VIF_depois /
     comparacao_vif2$VIF_antes)*100

round(comparacao_vif2, 2)

# 5.3.3. Remocao da variavel medicos

modelo_vif3 <- update(modelo_vif2, . ~ . - medicos)

summary(modelo_vif3)

vif3 <- vif(modelo_vif3)

sort(vif3, decreasing = TRUE)

# R2 ajustado
summary(modelo_vif2)$adj.r.squared
summary(modelo_vif3)$adj.r.squared

# Quadrado medio dos erros
summary(modelo_vif2)$sigma^2
summary(modelo_vif3)$sigma^2

# AIC e BIC
AIC(modelo_vif2, modelo_vif3)
BIC(modelo_vif2, modelo_vif3)

# Teste F parcial
anova(modelo_vif3, modelo_vif2)

comparacao_vif3 <- data.frame(
  VIF_antes = vif2[names(vif3)],
  VIF_depois = vif3
)

comparacao_vif3$Reducao_percentual <-
  (1 - comparacao_vif3$VIF_depois /
     comparacao_vif3$VIF_antes)*100

round(comparacao_vif3, 2)

# 5.3.4. Remocao da variavel ao

modelo_vif4 <- update(modelo_vif3, . ~ . - ao)

summary(modelo_vif4)

vif4 <- vif(modelo_vif4)

sort(vif4, decreasing = TRUE)

# R2 ajustado
summary(modelo_vif3)$adj.r.squared
summary(modelo_vif4)$adj.r.squared

# Quadrado medio dos erros
summary(modelo_vif3)$sigma^2
summary(modelo_vif4)$sigma^2

# AIC e BIC
AIC(modelo_vif3, modelo_vif4)
BIC(modelo_vif3, modelo_vif4)

# Teste F parcial
anova(modelo_vif4, modelo_vif3)

comparacao_vif4 <- data.frame(
  VIF_antes = vif3[names(vif4)],
  VIF_depois = vif4
)

comparacao_vif4$Reducao_percentual <-
  (1 - comparacao_vif4$VIF_depois /
     comparacao_vif4$VIF_antes)*100

round(comparacao_vif4, 2)

# 5.3.5. Remocao da variavel cirurgias_convencionais

modelo_vif5 <- update(modelo_vif4, . ~ . - cirurgias_convencionais)

summary(modelo_vif5)

vif5 <- vif(modelo_vif5)

sort(vif5, decreasing = TRUE)

# R2 ajustado
summary(modelo_vif4)$adj.r.squared
summary(modelo_vif5)$adj.r.squared

# Quadrado medio dos erros
summary(modelo_vif4)$sigma^2
summary(modelo_vif5)$sigma^2

# AIC e BIC
AIC(modelo_vif4, modelo_vif5)
BIC(modelo_vif4, modelo_vif5)

# Teste F parcial
anova(modelo_vif5, modelo_vif4)

comparacao_vif5 <- data.frame(
  VIF_antes = vif4[names(vif5)],
  VIF_depois = vif5
)

comparacao_vif5$Reducao_percentual <-
  (1 - comparacao_vif5$VIF_depois /
     comparacao_vif5$VIF_antes)*100

round(comparacao_vif5, 2)

# 5.3.6. Remocao da variavel cirurgias_urgentes

modelo_vif6 <- update(
  modelo_vif5, . ~ . - cirurgias_urgentes
)

summary(modelo_vif6)

vif6 <- vif(modelo_vif6)

sort(vif6, decreasing = TRUE)

# R2 ajustado
summary(modelo_vif5)$adj.r.squared
summary(modelo_vif6)$adj.r.squared

# Quadrado medio dos erros
summary(modelo_vif5)$sigma^2
summary(modelo_vif6)$sigma^2

# AIC e BIC
AIC(modelo_vif5, modelo_vif6)
BIC(modelo_vif5, modelo_vif6)

# Teste F parcial
anova(modelo_vif6, modelo_vif5)

comparacao_vif6 <- data.frame(
  VIF_antes = vif5[names(vif6)],
  VIF_depois = vif6
)

comparacao_vif6$Reducao_percentual <-
  (1 - comparacao_vif6$VIF_depois /
     comparacao_vif6$VIF_antes)*100

round(comparacao_vif6, 2)

# 5.3.7. Tratamento da multicolinearidade
# entre preditores significativos

# Alternativa A - Retirar dias de internamento

modelo_vif7a <- update(
  modelo_vif6, . ~ . - dias_internamento_cirurgica
)

# Alternativa B - Retirar camas cirurgicas

modelo_vif7b <- update(
  modelo_vif6, . ~ . - camas_cirurgicas
)

# Alternativa C - Retirar doentes saidos

modelo_vif7c <- update(
  modelo_vif6, . ~ . - doentes_saidos_cirurgica
)

# Calcular VIF dos modelos alternativos

vif7a <- vif(modelo_vif7a)
vif7b <- vif(modelo_vif7b)
vif7c <- vif(modelo_vif7c)

# Visualizar os valores de VIF

sort(vif7a, decreasing = TRUE)
sort(vif7b, decreasing = TRUE)
sort(vif7c, decreasing = TRUE)

# Reunir os modelos

modelos_alternativos <- list(
  Original = modelo_vif6,
  Sem_dias_internamento = modelo_vif7a,
  Sem_camas = modelo_vif7b,
  Sem_doentes_saidos = modelo_vif7c
)

# Obter os summaries

resumos_alternativos <- lapply(
  modelos_alternativos, summary
)

# Tabela comparativa

comparacao_vif7 <- data.frame(
  R2 = sapply(
    resumos_alternativos, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_alternativos, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_alternativos, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_alternativos, AIC),
  
  BIC = sapply(modelos_alternativos, BIC),
  
  VIF_maximo = c(
    max(vif6),
    max(vif7a),
    max(vif7b),
    max(vif7c)
  ),
  
  VIF_elevados = c(
    sum(vif6 >= 10),
    sum(vif7a >= 10),
    sum(vif7b >= 10),
    sum(vif7c >= 10)
  )
)

round(comparacao_vif7, 4)

# Comparar cada alternativa com o modelo original

anova(modelo_vif7a, modelo_vif6)

anova(modelo_vif7b, modelo_vif6)

anova(modelo_vif7c, modelo_vif6)

# Selecionar provisoriamente a alternativa A

modelo_vif7 <- modelo_vif7a

vif7 <- vif7a

# 5.3.8. Reavaliacao dos preditores restantes

summary(modelo_vif7)

# 5.3.9. Remocao da variavel doentes_saidos_medica (não era mais significativo)

modelo_vif8 <- update(modelo_vif7, . ~ . - doentes_saidos_medica)

summary(modelo_vif8)

vif8 <- vif(modelo_vif8)

sort(vif8, decreasing = TRUE)

# R2 ajustado
summary(modelo_vif7)$adj.r.squared
summary(modelo_vif8)$adj.r.squared

# Quadrado medio dos erros
summary(modelo_vif7)$sigma^2
summary(modelo_vif8)$sigma^2

# AIC e BIC
AIC(modelo_vif7, modelo_vif8)
BIC(modelo_vif7, modelo_vif8)

# Teste F parcial
anova(modelo_vif8, modelo_vif7)

comparacao_vif8 <- data.frame(
  VIF_antes = vif7[names(vif8)],
  VIF_depois = vif8
)

comparacao_vif8$Reducao_percentual <-
  (1 - comparacao_vif8$VIF_depois /
     comparacao_vif8$VIF_antes)*100

round(comparacao_vif8, 2)

# 5.3.10. Comparacao de novas alternativas (remover os que tem menor |t|)

# Alternativa A - Retirar outras camas

modelo_vif9a <- update(modelo_vif8, . ~ . - outras_camas)

# Alternativa B - Retirar AT

modelo_vif9b <- update(modelo_vif8, . ~ . - at)

# Alternativa C - Retirar TDT

modelo_vif9c <- update(modelo_vif8, . ~ . - tdt)

# Calcular VIF dos modelos alternativos

vif9a <- vif(modelo_vif9a)
vif9b <- vif(modelo_vif9b)
vif9c <- vif(modelo_vif9c)

# Visualizar os valores de VIF

sort(vif9a, decreasing = TRUE)
sort(vif9b, decreasing = TRUE)
sort(vif9c, decreasing = TRUE)

# Reunir os modelos alternativos

modelos_alternativos9 <- list(
  Original = modelo_vif8,
  Sem_outras_camas = modelo_vif9a,
  Sem_at = modelo_vif9b,
  Sem_tdt = modelo_vif9c
)

# Obter os summaries

resumos_alternativos9 <- lapply(
  modelos_alternativos9, summary
)

# Tabela comparativa

comparacao_vif9 <- data.frame(
  R2 = sapply(
    resumos_alternativos9, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_alternativos9, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_alternativos9, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_alternativos9, AIC),
  
  BIC = sapply(modelos_alternativos9, BIC),
  
  VIF_maximo = c(
    max(vif8),
    max(vif9a),
    max(vif9b),
    max(vif9c)
  ),
  
  VIF_elevados = c(
    sum(vif8 >= 10),
    sum(vif9a >= 10),
    sum(vif9b >= 10),
    sum(vif9c >= 10)
  )
)

round(comparacao_vif9, 4)

# Comparar cada alternativa com o modelo original

anova(modelo_vif9a, modelo_vif8)

anova(modelo_vif9b, modelo_vif8)

anova(modelo_vif9c, modelo_vif8)

# Selecionar provisoriamente a alternativa A

modelo_vif9 <- modelo_vif9a

vif9 <- vif9a

# 5.3.11. Reavaliacao dos preditores restantes

summary(modelo_vif9)

# 5.3.12. Comparacao de novas alternativas

# Comparar a remocao dos preditores com VIF elevado
# e menor estatistica t em valor absoluto

# Alternativa A - Retirar TDT

modelo_vif10a <- update(modelo_vif9, . ~ . - tdt)

# Alternativa B - Retirar AT

modelo_vif10b <- update(modelo_vif9, . ~ . - at)

# Alternativa C - Retirar camas medicas

modelo_vif10c <- update(modelo_vif9, . ~ . - camas_medicas)

# Calcular VIF dos modelos alternativos

vif10a <- vif(modelo_vif10a)
vif10b <- vif(modelo_vif10b)
vif10c <- vif(modelo_vif10c)

# Visualizar os valores de VIF

sort(vif10a, decreasing = TRUE)
sort(vif10b, decreasing = TRUE)
sort(vif10c, decreasing = TRUE)

# Reunir os modelos alternativos

modelos_alternativos10 <- list(
  Original = modelo_vif9,
  Sem_tdt = modelo_vif10a,
  Sem_at = modelo_vif10b,
  Sem_camas_medicas = modelo_vif10c
)

# Obter os summaries

resumos_alternativos10 <- lapply(
  modelos_alternativos10, summary
)

# Tabela comparativa

comparacao_vif10 <- data.frame(
  R2 = sapply(
    resumos_alternativos10, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_alternativos10, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_alternativos10, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_alternativos10, AIC),
  
  BIC = sapply(modelos_alternativos10, BIC),
  
  VIF_maximo = c(
    max(vif9),
    max(vif10a),
    max(vif10b),
    max(vif10c)
  ),
  
  VIF_elevados = c(
    sum(vif9 >= 10),
    sum(vif10a >= 10),
    sum(vif10b >= 10),
    sum(vif10c >= 10)
  )
)

round(comparacao_vif10, 4)

# Comparar cada alternativa com o modelo original

anova(modelo_vif10a, modelo_vif9)

anova(modelo_vif10b, modelo_vif9)

anova(modelo_vif10c, modelo_vif9)

# Selecionar provisoriamente a alternativa A

modelo_vif10 <- modelo_vif10a

vif10 <- vif10a

# 5.3.13. Reavaliacao dos preditores restantes

summary(modelo_vif10)

# 5.3.14. Comparacao de novas alternativas

# Comparar a remocao dos preditores com VIF elevado
# e menor estatistica t em valor absoluto

# Alternativa A - Retirar camas medicas

modelo_vif11a <- update(modelo_vif10, . ~ . - camas_medicas)

# Alternativa B - Retirar medicos internos

modelo_vif11b <- update(modelo_vif10, . ~ . - medicos_internos)

# Alternativa C - Retirar doentes saidos da cirurgia

modelo_vif11c <- update(modelo_vif10, . ~ . - doentes_saidos_cirurgica)

# Alternativa D - Retirar camas cirurgicas

modelo_vif11d <- update(
  modelo_vif10, . ~ . - camas_cirurgicas
)

# Calcular VIF dos modelos alternativos

vif11a <- vif(modelo_vif11a)
vif11b <- vif(modelo_vif11b)
vif11c <- vif(modelo_vif11c)
vif11d <- vif(modelo_vif11d)

# Visualizar os valores de VIF

sort(vif11a, decreasing = TRUE)
sort(vif11b, decreasing = TRUE)
sort(vif11c, decreasing = TRUE)
sort(vif11d, decreasing = TRUE)

# Reunir os modelos alternativos

modelos_alternativos11 <- list(
  Original = modelo_vif10,
  Sem_camas_medicas = modelo_vif11a,
  Sem_medicos_internos = modelo_vif11b,
  Sem_doentes_saidos_cirurgica = modelo_vif11c,
  Sem_camas_cirurgicas = modelo_vif11d
)

# Obter os summaries

resumos_alternativos11 <- lapply(
  modelos_alternativos11, summary
)

# Tabela comparativa

comparacao_vif11 <- data.frame(
  R2 = sapply(
    resumos_alternativos11, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_alternativos11, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_alternativos11, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_alternativos11, AIC),
  
  BIC = sapply(modelos_alternativos11, BIC),
  
  VIF_maximo = c(
    max(vif10),
    max(vif11a),
    max(vif11b),
    max(vif11c),
    max(vif11d)
  ),
  
  VIF_elevados = c(
    sum(vif10 >= 10),
    sum(vif11a >= 10),
    sum(vif11b >= 10),
    sum(vif11c >= 10),
    sum(vif11d >= 10)
  )
)

round(comparacao_vif11, 4)

# Comparar cada alternativa com o modelo original

anova(modelo_vif11a, modelo_vif10)
anova(modelo_vif11b, modelo_vif10)
anova(modelo_vif11c, modelo_vif10)
anova(modelo_vif11d, modelo_vif10)

# Conclusao do tratamento da multicolinearidade:
# Foram testadas as remocoes individuais dos quatro
# preditores que ainda apresentam VIF superior a 10:
# - camas_medicas
# - medicos_internos
# - doentes_saidos_cirurgica
# - camas_cirurgicas
# Nenhuma das alternativas apresentou uma reducao
# da multicolinearidade que justificasse a perda
# de qualidade do ajustamento.
#
# Assim, mantem-se o modelo_vif10 como o ultimo modelo
#


# 5.4. AVALIACAO DOS MODELOS APOS O TRATAMENTO DA MULTICOLINEARIDADE

# 5.4.2. Comparacao dos principais modelos candidatos

modelos_candidatos <- list(
  Completo = modelo_completo,
  VIF6 = modelo_vif6,
  VIF8 = modelo_vif8,
  VIF9 = modelo_vif9,
  VIF10 = modelo_vif10
)

resumos_candidatos <- lapply(
  modelos_candidatos, summary
)

comparacao_final_vif <- data.frame(
  Preditores = c(21, 15, 13, 12, 11),
  
  R2 = sapply(
    resumos_candidatos, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_candidatos, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_candidatos, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_candidatos, AIC),
  
  BIC = sapply(modelos_candidatos, BIC),
  
  VIF_maximo = c(
    max(valores_vif),
    max(vif6),
    max(vif8),
    max(vif9),
    max(vif10)
  ),
  
  VIF_elevados = c(
    sum(valores_vif >= 10),
    sum(vif6 >= 10),
    sum(vif8 >= 10),
    sum(vif9 >= 10),
    sum(vif10 >= 10)
  ),
  
  N = sapply(modelos_candidatos, nobs)
)

round(comparacao_final_vif, 4)

# 5.4.3. Testes F parciais acumulados

# Impacto das primeiras seis remocoes

anova(modelo_vif6, modelo_completo)

# Impacto das quatro remocoes seguintes

anova(modelo_vif10, modelo_vif6)

# Impacto das dez remocoes

anova(modelo_vif10, modelo_completo)

# 5.4.4. Conclusao do tratamento da multicolinearidade

# As primeiras seis remocoes permitiram reduzir
# substancialmente a multicolinearidade, sem perda
# estatisticamente significativa de ajustamento a 5%.

# As quatro remocoes seguintes reduziram adicionalmente
# a multicolinearidade, mas provocaram uma perda
# estatisticamente significativa de ajustamento.

# O modelo_vif6 apresenta o menor BIC entre os modelos
# comparados e um AIC proximo do modelo completo.

# O modelo_vif10 apresenta menor multicolinearidade,
# embora ainda mantenha quatro preditores com VIF >= 10.

# Ambos os modelos serao mantidos como candidatos
# para comparacao com os metodos de selecao de variaveis.

modelo_vif_ajustamento <- modelo_vif6

modelo_vif_parcimonioso <- modelo_vif10


# 6. SELECAO E COMPARACAO DE MODELOS

# 6.1. Definicao do universo de selecao

# Modelo completo - ja estimado anteriormente
formula(modelo_completo)

# Modelo nulo - apenas com a constante
modelo_nulo <- lm(demora_media ~ 1, data = dados_modelo)

summary(modelo_nulo)

# 6.2. Metodo Backward

modelo_backward <- step(modelo_completo, direction = "backward", k = 2)

summary(modelo_backward)

formula(modelo_backward)

# 6.3. Metodo Forward

modelo_forward <- step(
  modelo_nulo,
  scope = list(
    lower = formula(modelo_nulo),
    upper = formula(modelo_completo)
  ),
  direction = "forward",
  k = 2)

summary(modelo_forward)

formula(modelo_forward)

# 6.4. Metodo Stepwise

modelo_stepwise <- step(
  modelo_nulo,
  scope = list(
    lower = formula(modelo_nulo),
    upper = formula(modelo_completo)
  ),
  direction = "both",
  k = 2
)

summary(modelo_stepwise)

formula(modelo_stepwise)

# 6.5. Comparacao dos modelos selecionados

# 6.5.1. Avaliacao da multicolinearidade

vif_backward <- vif(modelo_backward)

vif_forward <- vif(modelo_forward)

vif_stepwise <- vif(modelo_stepwise)

# Visualizar os valores de VIF

sort(vif_backward, decreasing = TRUE)

sort(vif_forward, decreasing = TRUE)

sort(vif_stepwise, decreasing = TRUE)

# 6.5.2. Comparacao global dos modelos

modelos_selecao <- list(
  Completo = modelo_completo,
  Backward = modelo_backward,
  Forward = modelo_forward,
  Stepwise = modelo_stepwise,
  VIF6 = modelo_vif6,
  VIF8 = modelo_vif8,
  VIF9 = modelo_vif9,
  VIF10 = modelo_vif10
)

resumos_selecao <- lapply(
  modelos_selecao, summary
)

comparacao_selecao <- data.frame(
  Preditores = c(21, 18, 15, 15, 15, 13, 12, 11),
  
  R2 = sapply(
    resumos_selecao, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_selecao, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_selecao, "[[", "sigma"
  )^2,
  
  AIC = sapply(modelos_selecao, AIC),
  
  BIC = sapply(modelos_selecao, BIC),
  
  VIF_maximo = c(
    max(valores_vif),
    max(vif_backward),
    max(vif_forward),
    max(vif_stepwise),
    max(vif6),
    max(vif8),
    max(vif9),
    max(vif10)
  ),
  
  VIF_elevados = c(
    sum(valores_vif >= 10),
    sum(vif_backward >= 10),
    sum(vif_forward >= 10),
    sum(vif_stepwise >= 10),
    sum(vif6 >= 10),
    sum(vif8 >= 10),
    sum(vif9 >= 10),
    sum(vif10 >= 10)
  ),
  
  N = sapply(modelos_selecao, nobs)
)

round(comparacao_selecao, 4)

# 6.5.3. Testes F parciais

# Backward vs. modelo completo

anova(modelo_backward, modelo_completo)

# Forward vs. modelo completo

anova(modelo_forward, modelo_completo)

# Stepwise vs. modelo completo

anova(modelo_stepwise, modelo_completo)

# 6.6. Selecao do modelo quantitativo de referencia

# O modelo_vif6 coincide com os modelos obtidos
# pelos metodos Forward e Stepwise.

# Apresenta o menor BIC entre os modelos comparados
# e um compromisso entre qualidade do ajustamento,
# parcimonia e reducao da multicolinearidade.

modelo_quantitativo <- modelo_vif6

# Manter um modelo alternativo com menor
# multicolinearidade para analise de sensibilidade

modelo_quantitativo_alternativo <- modelo_vif10