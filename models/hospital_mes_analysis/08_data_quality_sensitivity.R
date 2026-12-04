# 14. ANALISE DE SENSIBILIDADE E CORRECAO DOS MODELOS

# 14.1. Investigacao das observacoes prioritarias

ids_investigar <- c(2229, 1904, 3354, 3360, 1622, 182)

dados_investigar <- dados_modelo[
  dados_modelo$id %in% ids_investigar, 
]

View(dados_investigar)

# Valores associados a variavel resposta

dados_investigar[, c(
  "id", "instituicao", "ano", "mes",
  "dias_ate_cirurgia", "episodios", "demora_media"
)]

# Comparar São João
dados_sao_joao <- subset(
  dados_treino,
  as.character(hospital) ==
    as.character(dados_modelo$hospital[dados_modelo$id == 2229]) &
    ano == 2020
)

View(dados_sao_joao)

# Comparar Lisboal Central
dados_lisboa_central <- subset(
  dados_treino,
  as.character(hospital) ==
    as.character(dados_modelo$hospital[dados_modelo$id == 1904]) &
    ano == 2020
)

View(dados_lisboa_central)

# Comparar Loures
dados_loures <- subset(
  dados_treino,
  as.character(hospital) ==
    as.character(dados_modelo$hospital[dados_modelo$id == 3354]) &
    ano == 2022
)

View(dados_loures)

# 14.2. Analise de sensibilidade individual

# 14.2.1. Exclusao temporaria da observacao 2229

dados_sem_2229 <- dados_modelo[
  dados_modelo$id != 2229,
]

# Familia VIF6

modelo_sem_2229 <- update(
  modelo_contextual,
  data = dados_sem_2229
)

summary(modelo_sem_2229)

# Familia VIF10

modelo_alt_sem_2229 <- update(
  modelo_contextual_alternativo,
  data = dados_sem_2229
)

summary(modelo_alt_sem_2229)

# 14.2.2. Exclusao temporaria da observacao 1904

dados_sem_1904 <- dados_modelo[
  dados_modelo$id != 1904,
]

# Familia VIF6

modelo_sem_1904 <- update(
  modelo_contextual,
  data = dados_sem_1904
)

summary(modelo_sem_1904)

# Familia VIF10

modelo_alt_sem_1904 <- update(
  modelo_contextual_alternativo,
  data = dados_sem_1904
)

summary(modelo_alt_sem_1904)

# 14.2.3. Comparacao dos coeficientes

# Familia VIF6

comparacao_coef_sensibilidade <- cbind(
  Original = coef(modelo_contextual),
  Sem_2229 = coef(modelo_sem_2229),
  Sem_1904 = coef(modelo_sem_1904)
)

comparacao_coef_sensibilidade


# Familia VIF10

comparacao_coef_sensibilidade_alt <- cbind(
  Original = coef(modelo_contextual_alternativo),
  Sem_2229 = coef(modelo_alt_sem_2229),
  Sem_1904 = coef(modelo_alt_sem_1904)
)

comparacao_coef_sensibilidade_alt

# 14.2.4. Comparacao do ajustamento

modelos_sensibilidade <- list(
  VIF6_Original = modelo_contextual,
  VIF6_Sem_2229 = modelo_sem_2229,
  VIF6_Sem_1904 = modelo_sem_1904,
  
  VIF10_Original = modelo_contextual_alternativo,
  VIF10_Sem_2229 = modelo_alt_sem_2229,
  VIF10_Sem_1904 = modelo_alt_sem_1904
)

resumos_sensibilidade <- lapply(
  modelos_sensibilidade, summary
)

comparacao_sensibilidade <- data.frame(
  N = sapply(modelos_sensibilidade, nobs),
  
  R2 = sapply(
    resumos_sensibilidade, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_sensibilidade, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_sensibilidade, "[[", "sigma"
  )^2
)

round(comparacao_sensibilidade, 6)

# 14.2.4. Conclusao da analise de sensibilidade individual

# A exclusao individual das observacoes 2229
# e 1904 nao altera os sinais dos coeficientes
# em nenhuma das familias de modelos.

# Contudo, verificam-se alteracoes relevantes
# na magnitude de alguns coeficientes,
# particularmente apos a exclusao do ID 2229.

# A exclusao do ID 1904 provoca a perda de
# significancia estatistica da variavel
# doentes_saidos_medica na familia VIF6.

# A investigacao dos dados revelou valores
# invulgares nos dias de internamento do ID 2229
# e nos doentes saidos do ID 1904.

# Estas anomalias poderao contribuir para
# a influencia das respetivas observacoes.

# Identificaram-se ainda possiveis inconsistencias
# nos dias de internamento do Hospital de Loures
# durante varios meses de 2022.

# Os modelos apresentam estabilidade quanto
# a direcao das associacoes, mas sensibilidade
# quanto a magnitude de alguns coeficientes
# e a significancia estatistica.

# Justifica-se, assim, uma analise de sensibilidade
# conjunta das observacoes identificadas.

# 14.3. Analise de sensibilidade conjunta

# 14.3.1. Exclusao dos IDs 2229 e 1904

dados_sem_ambos <- dados_modelo[
  !dados_modelo$id %in% c(2229, 1904),
]

# Familia VIF6

modelo_sem_ambos <- update(
  modelo_contextual,
  data = dados_sem_ambos
)

summary(modelo_sem_ambos)

# Familia VIF10

modelo_alt_sem_ambos <- update(
  modelo_contextual_alternativo,
  data = dados_sem_ambos
)

summary(modelo_alt_sem_ambos)

# 14.3.2. Exclusao das observacoes de Loures

ids_loures <- c(
  3352, 3353, 3354, 3356,
  3357, 3358, 3359, 3360
)

dados_sem_loures <- dados_modelo[
  !dados_modelo$id %in% ids_loures,
]

# Familia VIF6

modelo_sem_loures <- update(
  modelo_contextual,
  data = dados_sem_loures
)

summary(modelo_sem_loures)

# Familia VIF10

modelo_alt_sem_loures <- update(
  modelo_contextual_alternativo,
  data = dados_sem_loures
)

summary(modelo_alt_sem_loures)

# 14.3.3. Exclusao conjunta das observacoes

ids_excluir <- c(2229, 1904, ids_loures)

dados_sem_todos <- dados_modelo[
  !dados_modelo$id %in% ids_excluir,
]

# Familia VIF6

modelo_sem_todos <- update(
  modelo_contextual,
  data = dados_sem_todos
)

summary(modelo_sem_todos)

# Familia VIF10

modelo_alt_sem_todos <- update(
  modelo_contextual_alternativo,
  data = dados_sem_todos
)

summary(modelo_alt_sem_todos)

# 14.3.4. Comparacao dos coeficientes

# Familia VIF6

comparacao_coef_sensibilidade <- cbind(
  Original = coef(modelo_contextual),
  Sem_2229 = coef(modelo_sem_2229),
  Sem_1904 = coef(modelo_sem_1904),
  Sem_ambos = coef(modelo_sem_ambos),
  Sem_loures = coef(modelo_sem_loures),
  Sem_todos = coef(modelo_sem_todos)
)

comparacao_coef_sensibilidade


# Familia VIF10

comparacao_coef_sensibilidade_alt <- cbind(
  Original = coef(modelo_contextual_alternativo),
  Sem_2229 = coef(modelo_alt_sem_2229),
  Sem_1904 = coef(modelo_alt_sem_1904),
  Sem_ambos = coef(modelo_alt_sem_ambos),
  Sem_loures = coef(modelo_alt_sem_loures),
  Sem_todos = coef(modelo_alt_sem_todos)
)

comparacao_coef_sensibilidade_alt

# 14.3.5. Comparacao global do ajustamento

modelos_sensibilidade <- list(
  VIF6_Original = modelo_contextual,
  VIF6_Sem_2229 = modelo_sem_2229,
  VIF6_Sem_1904 = modelo_sem_1904,
  VIF6_Sem_ambos = modelo_sem_ambos,
  VIF6_Sem_loures = modelo_sem_loures,
  VIF6_Sem_todos = modelo_sem_todos,
  
  VIF10_Original = modelo_contextual_alternativo,
  VIF10_Sem_2229 = modelo_alt_sem_2229,
  VIF10_Sem_1904 = modelo_alt_sem_1904,
  VIF10_Sem_ambos = modelo_alt_sem_ambos,
  VIF10_Sem_loures = modelo_alt_sem_loures,
  VIF10_Sem_todos = modelo_alt_sem_todos
)

resumos_sensibilidade <- lapply(
  modelos_sensibilidade, summary
)

comparacao_sensibilidade <- data.frame(
  N = sapply(modelos_sensibilidade, nobs),
  
  R2 = sapply(
    resumos_sensibilidade, "[[", "r.squared"
  ),
  
  R2_ajustado = sapply(
    resumos_sensibilidade, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_sensibilidade, "[[", "sigma"
  )^2
)

round(comparacao_sensibilidade, 6)

# 14.3.6. Multicolinearidade

# Familia VIF6

vif_sensibilidade <- cbind(
  Original = vif(modelo_contextual),
  Sem_ambos = vif(modelo_sem_ambos),
  Sem_loures = vif(modelo_sem_loures),
  Sem_todos = vif(modelo_sem_todos)
)

round(vif_sensibilidade, 4)


# Familia VIF10

vif_sensibilidade_alt <- cbind(
  Original = vif(modelo_contextual_alternativo),
  Sem_ambos = vif(modelo_alt_sem_ambos),
  Sem_loures = vif(modelo_alt_sem_loures),
  Sem_todos = vif(modelo_alt_sem_todos)
)

round(vif_sensibilidade_alt, 4)

# 14.3.8. Conclusao da sensibilidade conjunta

# A exclusao das observacoes nao provoca
# alteracoes nos sinais dos coeficientes.

# Contudo, verificam-se alteracoes relevantes
# na magnitude de alguns coeficientes e na
# significancia da variavel doentes_saidos_medica.

# Os ganhos na qualidade do ajustamento sao
# relativamente reduzidos.

# A exclusao das observacoes nao resolve
# os problemas de multicolinearidade,
# agravando alguns dos valores de VIF.

# A decisao de exclusao deve considerar
# principalmente a qualidade dos dados,
# e nao apenas os indicadores estatisticos.

# Torna-se necessario reavaliar os pressupostos
# antes de decidir sobre as alteracoes definitivas.

# 14.4. Reavaliacao dos pressupostos

# 14.4.1. Modelos a avaliar

modelos_diagnostico <- modelos_sensibilidade[c(
  "VIF6_Original",
  "VIF6_Sem_ambos",
  "VIF6_Sem_loures",
  "VIF6_Sem_todos",
  "VIF10_Original",
  "VIF10_Sem_ambos",
  "VIF10_Sem_loures",
  "VIF10_Sem_todos"
)]

# Extracao dos residuos

residuos_sensibilidade <- lapply(
  modelos_diagnostico, residuals
)

residuos_pad_sensibilidade <- lapply(
  modelos_diagnostico, rstandard
)

# Homocedasticidade

testes_ncv <- lapply(
  modelos_diagnostico, ncvTest
)

# Normalidade

testes_shapiro <- lapply(
  residuos_pad_sensibilidade, shapiro.test
)

# Tabela comparativa

comparacao_pressupostos <- data.frame(
  Media_residuos = sapply(
    residuos_sensibilidade, mean
  ),
  
  NCV_estatistica = sapply(
    testes_ncv, "[[", "ChiSquare"
  ),
  
  NCV_p = sapply(
    testes_ncv, "[[", "p"
  ),
  
  Shapiro_W = sapply(
    testes_shapiro, "[[", "statistic"
  ),
  
  Shapiro_p = sapply(
    testes_shapiro, "[[", "p.value"
  )
)

signif(comparacao_pressupostos, 5)

# 14.4.2. Residuos vs. valores ajustados

par(mfrow = c(1, 2))

plot(fitted(modelo_sem_todos),
     residuals(modelo_sem_todos),
     main = "VIF6 - Sem todos",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")

plot(fitted(modelo_alt_sem_todos),
     residuals(modelo_alt_sem_todos),
     main = "VIF10 - Sem todos",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")

par(mfrow = c(1, 1))

# 14.4.3. Normalidade

par(mfrow = c(1, 2))

qqnorm(rstandard(modelo_sem_todos),
       main = "QQplot - VIF6 Sem todos",
       pch = 19, col = cor_pontos)

qqline(rstandard(modelo_sem_todos),
       col = "red")

qqnorm(rstandard(modelo_alt_sem_todos),
       main = "QQplot - VIF10 Sem todos",
       pch = 19, col = cor_pontos)

qqline(rstandard(modelo_alt_sem_todos),
       col = "red")

par(mfrow = c(1, 1))

# 14.4.4. Independencia

ordem_sem_todos <- order(
  dados_sem_todos$hospital,
  dados_sem_todos$ano,
  as.numeric(as.character(dados_sem_todos$mes))
)

limites_sem_todos <- cumsum(
  table(dados_sem_todos$hospital)
)

par(mfrow = c(1, 2))

plot(rstandard(modelo_sem_todos)[ordem_sem_todos],
     main = "VIF6 - Sem todos",
     xlab = "Ordem das observacoes",
     ylab = "Residuos padronizados",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")
abline(v = limites_sem_todos + 0.5,
       col = "grey", lty = 3)

plot(rstandard(modelo_alt_sem_todos)[ordem_sem_todos],
     main = "VIF10 - Sem todos",
     xlab = "Ordem das observacoes",
     ylab = "Residuos padronizados",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")
abline(v = limites_sem_todos + 0.5,
       col = "grey", lty = 3)

par(mfrow = c(1, 1))

# 14.4.6. Conclusao da reavaliacao dos pressupostos

# A exclusao das observacoes investigadas
# nao resolve os problemas identificados
# na analise inicial dos residuos.

# A heterocedasticidade e os desvios da
# normalidade persistem em todos os cenarios.

# A media condicional nula continua questionavel
# e a avaliacao da independencia e inconclusiva.

# Os problemas identificados nao parecem resultar
# exclusivamente das observacoes investigadas.

# Justifica-se, assim, testar uma reformulacao
# dos modelos, em vez de continuar a excluir
# observacoes com base em criterios estatisticos.