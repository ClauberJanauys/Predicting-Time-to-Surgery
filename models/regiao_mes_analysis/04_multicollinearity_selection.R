# 5. ANALISE DA MULTICOLINEARIDADE

# Para Df=1, GVIF ajustado = sqrt(VIF); nao aplicar limites 5/10 diretamente.

# Cobertura de urgentes: VIF 590; farmaceuticos: VIF 2.58.

library(car)

# 5.1. Modelos candidatos

modelo1 <- lm(Y ~ regiao * tempo_num + mes_fator, data = treino, na.action = na.fail)

modelo2 <- update(modelo1, . ~ . + covid)

modelo3 <- update(modelo2, . ~ . + regiao:mes_fator)

modelo4 <- update(modelo2, . ~ . + I(tempo_num^2))

modelo2_urgentes <- update(modelo2, . ~ . + n_hospitais_no_intervencoes_cirurgicas_urgentes)

modelo2_farmaceuticos <- update(modelo2, . ~ . + n_hospitais_farmaceuticos)

modelo2_ambos <- update(modelo2_farmaceuticos, . ~ . + n_hospitais_no_intervencoes_cirurgicas_urgentes)

modelo_estrutural <- update(modelo2, . ~ . + pos2021)

modelo_estrutural_regiao <- update(modelo_estrutural, . ~ . + regiao:pos2021)

modelo_candidato <- modelo_estrutural_regiao

# 5.2. Indicadores de cobertura

correlacao_cobertura <- cor(treino$n_hospitais_no_intervencoes_cirurgicas_urgentes,
                            treino$n_hospitais_farmaceuticos)

print(correlacao_cobertura)

modelos_cobertura <- list(Base = modelo2, Urgentes = modelo2_urgentes,
  Farmaceuticos = modelo2_farmaceuticos, Ambos = modelo2_ambos)

stopifnot(mesma_amostra(modelos_cobertura))

print(comparar_modelos(modelos_cobertura))

# 5.3. Dependencias lineares exatas

print(alias(modelo_candidato))

print(c(Posto = modelo_candidato$rank, Coeficientes = length(coef(modelo_candidato))))

stopifnot(modelo_candidato$rank == length(coef(modelo_candidato)))

# 5.4. Centralizacao temporal

dados$tempo_c <- dados$tempo_num - 72

base$tempo_c <- base$tempo_num - 72

treino$tempo_c <- treino$tempo_num - 72

teste$tempo_c <- teste$tempo_num - 72

modelo_centrado <- lm(Y ~ regiao * tempo_c + mes_fator + covid + regiao * pos2021,
                     data = treino, na.action = na.fail)

print(summary(modelo_centrado))

# 5.5. VIF e GVIF

modelos_vif <- c(modelos_cobertura, list(Estrutural = modelo_estrutural,
  Estrutural_regional = modelo_candidato, Centrado = modelo_centrado))

resultados_vif <- lapply(modelos_vif, function(m) car::vif(m, type = "predictor"))

print(resultados_vif)

vif_original_termos <- car::vif(modelo_candidato, type = "terms")

vif_centrado_termos <- car::vif(modelo_centrado, type = "terms")

print(vif_original_termos)

print(vif_centrado_termos)

# 1.002 e 1.708. Por termos, tempo e pos2021 apresentam 3.458 e 3.379.

# 2.341), mas nao elimina a colinearidade entre tempo e pos2021.

# 5.6. Equivalencia das parametrizacoes

stopifnot(isTRUE(all.equal(fitted(modelo_candidato), fitted(modelo_centrado))),
  isTRUE(all.equal(residuals(modelo_candidato), residuals(modelo_centrado))),
  isTRUE(all.equal(predict(modelo_candidato, newdata = teste), predict(modelo_centrado, newdata = teste))))

print(comparar_modelos(list(Original = modelo_candidato, Centrado = modelo_centrado)))
