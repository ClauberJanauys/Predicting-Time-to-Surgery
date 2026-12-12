# 6. VARIAVEIS CONTEXTUAIS E INTERACOES

# Cobertura futura pode ser desconhecida; contrastes condicionais, IC individuais.

# Parcimonioso: RMSE 2023 = 0.073222; escolha exploratoria.

# 6.1. Comparacao global dos modelos

modelos_contextuais <- list(Modelo0 = modelo0, Modelo1 = modelo1,
  Modelo2 = modelo2, Modelo3 = modelo3, Modelo4 = modelo4,
  Urgentes = modelo2_urgentes, Farmaceuticos = modelo2_farmaceuticos,
  Ambos = modelo2_ambos, Estrutural = modelo_estrutural,
  Estrutural_regional = modelo_estrutural_regiao)

stopifnot(mesma_amostra(modelos_contextuais))

comparar_previsoes <- function(modelos) {
  t(sapply(modelos, function(m) avaliar(teste$Y, predict(m, newdata = teste))))
}

comparacao_contextuais <- comparar_modelos(modelos_contextuais)

comparacao_previsao_contextuais <- comparar_previsoes(modelos_contextuais)

print(round(comparacao_contextuais, 5))

print(round(comparacao_previsao_contextuais, 6))

contexto_plot <- data.frame(Modelo = rownames(comparacao_contextuais),
  R2_ajustado = comparacao_contextuais$R2_ajustado,
  RMSE = comparacao_previsao_contextuais[rownames(comparacao_contextuais), "RMSE"])

print(ggplot(contexto_plot, aes(R2_ajustado, RMSE)) + geom_point(colour = "steelblue", size = 2) +
  geom_text(aes(label = Modelo), check_overlap = TRUE, vjust = -0.7, size = 3) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  labs(title = "Ajustamento versus previsao de 2023", x = "R2 ajustado", y = "RMSE (dias)") + theme_minimal())

# 6.2. Testes F parciais

print(anova(modelo0, modelo1))

print(anova(modelo1, modelo2))

print(anova(modelo2, modelo3))

print(anova(modelo2, modelo4))

print(anova(modelo2, modelo2_urgentes))

print(anova(modelo2, modelo2_farmaceuticos))

print(anova(modelo2, modelo2_ambos))

print(anova(modelo2_urgentes, modelo2_ambos))

print(anova(modelo2_farmaceuticos, modelo2_ambos))

print(anova(modelo2, modelo_estrutural))

print(anova(modelo_estrutural, modelo_estrutural_regiao))

# 6.3. Significancia e simplificacao do candidato completo

modelo_candidato <- modelo_estrutural_regiao

print(summary(modelo_candidato))

print(confint(modelo_candidato))

print(drop1(modelo_candidato, test = "F"))

modelo_sem_mes <- update(modelo_candidato, . ~ . - mes_fator)

modelo_final_trimestre <- update(modelo_candidato, . ~ . - mes_fator + trimestre_fator)

modelo_final_sem_covid <- update(modelo_candidato, . ~ . - covid)

modelo_sem_interacao_tempo <- update(modelo_candidato, . ~ . - regiao:tempo_num)

modelo_sem_regiao <- lm(Y ~ tempo_num + mes_fator + covid + pos2021,
  data = treino, na.action = na.fail)

modelos_simplificados <- list(Completo = modelo_candidato, Sem_mes = modelo_sem_mes,
  Trimestral = modelo_final_trimestre, Sem_covid = modelo_final_sem_covid,
  Sem_interacao_tempo = modelo_sem_interacao_tempo,
  Estrutural_simples = modelo_estrutural, Sem_regiao = modelo_sem_regiao)

stopifnot(mesma_amostra(modelos_simplificados))

for (nome in names(modelos_simplificados)[-1]) {
  cat("\nModelo reduzido:", nome, "\n")

  print(anova(modelos_simplificados[[nome]], modelo_candidato))
}

comparacao_ajustamento_simplificados <- comparar_modelos(modelos_simplificados)

comparacao_simplificados <- comparar_previsoes(modelos_simplificados)

print(round(comparacao_ajustamento_simplificados, 5))

print(round(comparacao_simplificados, 6))

# 6.4. Contrastes regionais no modelo completo

testar_contraste <- function(modelo, L, V = vcov(modelo), gl = df.residual(modelo)) {
  L <- matrix(as.numeric(L), nrow = 1)

  estimativa <- as.numeric(L %*% coef(modelo))

  ep <- sqrt(as.numeric(L %*% V %*% t(L)))

  estatistica <- estimativa / ep

  critico <- qt(0.975, gl)

  data.frame(Estimativa = estimativa, Erro_padrao = ep,
    IC_inferior = estimativa - critico * ep,
    IC_superior = estimativa + critico * ep, Estatistica_t = estatistica,
    P_value = 2 * pt(abs(estatistica), gl, lower.tail = FALSE))
}

criar_contrastes <- function(modelo, variavel) {
  regioes <- modelo$xlevels$regiao

  contrastes <- lapply(regioes, function(r) {
    novo0 <- treino[1, , drop = FALSE]
    novo0$regiao <- factor(r, levels = regioes)
    novo0[[variavel]] <- 0
    novo1 <- novo0
    novo1[[variavel]] <- 1
    matriz <- function(d) model.matrix(delete.response(terms(modelo)),
      data = d, contrasts.arg = modelo$contrasts, xlev = modelo$xlevels)
    L <- matriz(novo1) - matriz(novo0)
    L[, names(coef(modelo)), drop = FALSE]
  })

  setNames(contrastes, regioes)
}

calcular_efeitos <- function(modelo, contrastes) {
  tabela <- do.call(rbind, lapply(contrastes, function(L) testar_contraste(modelo, L)))

  tabela$P_ajustado <- p.adjust(tabela$P_value, method = "holm")

  tabela
}

comparar_contrastes <- function(modelo, contrastes) {
  pares <- combn(names(contrastes), 2, simplify = FALSE)

  tabela <- do.call(rbind, lapply(pares, function(p) {
    L <- contrastes[[p[1]]] - contrastes[[p[2]]]
    data.frame(Regiao1 = p[1], Regiao2 = p[2], testar_contraste(modelo, L))
  }))

  tabela$P_ajustado <- p.adjust(tabela$P_value, method = "holm")

  tabela
}

# 6.4.1. Declives temporais

contrastes_tempo <- criar_contrastes(modelo_candidato, "tempo_num")

declives_regionais <- calcular_efeitos(modelo_candidato, contrastes_tempo)

comparacao_declives <- comparar_contrastes(modelo_candidato, contrastes_tempo)

print(declives_regionais)

print(comparacao_declives)

# 6.4.2. Alteracao de nivel a partir de 2021

contrastes_2021 <- criar_contrastes(modelo_candidato, "pos2021")

efeitos_2021 <- calcular_efeitos(modelo_candidato, contrastes_2021)

comparacao_efeitos_2021 <- comparar_contrastes(modelo_candidato, contrastes_2021)

print(efeitos_2021)

print(comparacao_efeitos_2021)

for (nome in c("Declives", "Mudanca de nivel em 2021")) {
  v <- if (nome == "Declives") declives_regionais else efeitos_2021

  v$Regiao <- rownames(v)

  print(ggplot(v, aes(Regiao, Estimativa)) + geom_point(size = 2) +
    geom_errorbar(aes(ymin = IC_inferior, ymax = IC_superior), width = 0.15) +
    geom_hline(yintercept = 0, linetype = "dashed") + coord_flip() +
    labs(title = nome, subtitle = "IC convencionais individuais de 95%", x = NULL, y = if (nome == "Declives") "Efeito (dias/mes)" else "Efeito (dias)") + theme_minimal())
}

# 6.5. Candidato parcimonioso para as etapas seguintes

modelo_parcimonioso <- modelo_sem_interacao_tempo

print(formula(modelo_parcimonioso))

print(summary(modelo_parcimonioso))
