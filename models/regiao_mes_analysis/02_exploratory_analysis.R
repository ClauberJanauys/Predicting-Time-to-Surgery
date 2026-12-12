# 3. ANALISE EXPLORATORIA E CORRELACAO

# Analise apenas do treino; atipicos nao implicam erros. Cobertura nao mede recursos.

# Medias anuais nao ponderadas; 2021 foi identificado exploratoriamente.

stopifnot(exists("treino"))

library(ggplot2)

# 3.1. Analise descritiva da variavel resposta

print(summary(treino$Y))

print(c(Media = mean(treino$Y),
  Mediana = median(treino$Y),
  Variancia = var(treino$Y),
  DP = sd(treino$Y),
  AIQ = IQR(treino$Y),
  CV_percentual = sd(treino$Y)/mean(treino$Y)*100))

print(quantile(treino$Y))

hist(treino$Y,
  breaks = 30,
  main = "Distribuicao da demora media",
  xlab = "Demora media (dias)",
  col = "lightblue",
  border = "white")

abline(v = mean(treino$Y), col = "red", lwd = 2)

abline(v = median(treino$Y), col = "blue", lwd = 2)

legend("topright", c("Media", "Mediana"), col = c("red", "blue"), lwd = 2)

# 3.2. Valores atipicos da resposta (criterio de Tukey)

Q1 <- quantile(treino$Y, 0.25)

Q3 <- quantile(treino$Y, 0.75)

AIQ <- IQR(treino$Y)

limite_inferior <- Q1 - 1.5*AIQ

limite_superior <- Q3 + 1.5*AIQ

print(c(Inferior = unname(limite_inferior), Superior = unname(limite_superior)))

atipicos_y <- subset(treino, Y < limite_inferior | Y > limite_superior)

print(nrow(atipicos_y))

print(nrow(atipicos_y)/nrow(treino)*100)

print(atipicos_y[, c("id", "regiao", "ano_num", "mes_num", "Y")])

print(table(atipicos_y$regiao))

print(table(atipicos_y$ano_num))

print(head(treino[order(treino$Y, decreasing = TRUE), c("id", "regiao", "ano_num", "mes_num", "Y")], 10))

# 3.3. Analise regional

resumo_regiao <- aggregate(Y ~ regiao,
  data = treino,
  FUN = function(x) c(N = length(x), Media = mean(x), Mediana = median(x), DP = sd(x), Minimo = min(x), Maximo = max(x)))

print(resumo_regiao)

print(ggplot(treino,
  aes(regiao, Y, fill = regiao)) + geom_boxplot() + coord_flip() + labs(title = "Demora media por regiao",
  x = "Regiao",
  y = "Demora media (dias)") + theme_minimal() + theme(legend.position = "none"))

# 3.4. Evolucao temporal

media_ano <- aggregate(Y ~ ano_num, data = treino, FUN = mean)

print(media_ano)

print(aggregate(Y ~ ano_num + regiao, data = treino, FUN = mean))

print(ggplot(media_ano,
  aes(ano_num, Y)) + geom_line(colour = "steelblue") + geom_point() + scale_x_continuous(breaks = 2015:2022) + labs(title = "Evolucao anual",
  x = "Ano",
  y = "Media das demoras Regiao-Mes (dias)") + theme_minimal())

dados_eda_tempo <- dados[dados$ano_num <= 2022, , drop = FALSE]

print(ggplot(dados_eda_tempo,
  aes(data_ref, Y, colour = regiao)) + geom_line(na.rm = TRUE) + geom_point(size = 0.8, na.rm = TRUE) + geom_vline(xintercept = as.Date("2021-01-01"),
  linetype = "dashed") + facet_wrap(~ regiao) + labs(title = "Evolucao temporal por regiao",
  x = "Ano",
  y = "Demora media (dias)") + theme_minimal() + theme(legend.position = "none"))

# 3.5. Sazonalidade mensal e trimestral

media_mes <- aggregate(Y ~ mes_num, data = treino, FUN = mean)

media_mes_regiao <- aggregate(Y ~ mes_num + regiao, data = treino, FUN = mean)

media_trimestre <- aggregate(Y ~ trimestre_fator, data = treino, FUN = mean)

print(media_mes)

print(media_mes_regiao)

print(media_trimestre)

print(ggplot(media_mes,
  aes(mes_num, Y)) + geom_line(colour = "steelblue") + geom_point(size = 3) + scale_x_continuous(breaks = 1:12,
  labels = c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun", "Jul", "Ago", "Set", "Out", "Nov", "Dez")) + labs(title = "Sazonalidade mensal",
  x = "Mes",
  y = "Demora media (dias)") + theme_minimal())

print(ggplot(media_mes_regiao,
  aes(mes_num, Y, colour = regiao)) + geom_line() + geom_point() + scale_x_continuous(breaks = 1:12) + labs(title = "Sazonalidade por regiao",
  x = "Mes",
  y = "Demora media (dias)") + theme_minimal())

# 3.6. Indicadores de cobertura hospitalar

if (length(variaveis_cobertura) > 0) {
  resumo_cobertura <- data.frame(Variavel = variaveis_cobertura,
    Minimo = sapply(treino[, variaveis_cobertura, drop = FALSE], min, na.rm = TRUE),
    Maximo = sapply(treino[, variaveis_cobertura, drop = FALSE], max, na.rm = TRUE),
    Media = sapply(treino[, variaveis_cobertura, drop = FALSE], mean, na.rm = TRUE),
    DP = sapply(treino[, variaveis_cobertura, drop = FALSE], sd, na.rm = TRUE))

  print(resumo_cobertura)

  cor_segura <- function(x, y) {
    ok <- is.finite(x) & is.finite(y)

    if (sum(ok) < 2 || sd(x[ok]) == 0 || sd(y[ok]) == 0) return(NA_real_)

    cor(x[ok], y[ok])
  }

  correlacoes <- sapply(variaveis_cobertura, function(v) cor_segura(treino[[v]], treino$Y))

  print(correlacoes[order(abs(correlacoes), decreasing = TRUE)])

  cor_plot <- head(correlacoes[order(abs(correlacoes), decreasing = TRUE, na.last = NA)], 10)

  if (length(cor_plot)) {
    print(ggplot(data.frame(Indicador = sub("^n_hospitais_", "", names(cor_plot)), Cor = unname(cor_plot)),
      aes(reorder(Indicador, Cor), Cor)) + geom_col(fill = "steelblue") + coord_flip() +
      labs(title = "Dez maiores correlacoes absolutas com Y", x = NULL, y = "Pearson") + theme_minimal())
  }

  vars_variaveis <- resumo_cobertura$Variavel[is.finite(resumo_cobertura$DP) & resumo_cobertura$DP > 0]

  if (length(vars_variaveis) > 0) {
    matriz_cor <- cor(treino[, c("Y", vars_variaveis), drop = FALSE], use = "pairwise.complete.obs")
  }

  variacao_regional <- sapply(variaveis_cobertura,
    function(v) sum(tapply(treino[[v]], treino$regiao, function(x) length(unique(na.omit(x))) > 1), na.rm = TRUE))

  print(sort(variacao_regional, decreasing = TRUE))
}

if ("n_hospitais_farmaceuticos" %in% names(treino)) {
  print(aggregate(n_hospitais_farmaceuticos ~ ano_num + regiao, data = treino, FUN = mean))

  print(ggplot(dados_eda_tempo,
    aes(data_ref, n_hospitais_farmaceuticos, colour = regiao)) + geom_line() + geom_point(size = 0.8) + facet_wrap(~ regiao) + labs(title = "Cobertura do indicador de farmaceuticos",
    x = "Ano",
    y = "Hospitais que reportam") + theme_minimal())
}
