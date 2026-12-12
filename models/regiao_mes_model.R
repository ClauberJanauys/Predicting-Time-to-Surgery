# Executar a partir da pasta que contem este ficheiro e o CSV.

# Abrir uma sessao R limpa antes de executar.

pacotes <- c("car", "lmtest", "ggplot2", "nlme")

faltam <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]

if (length(faltam)) stop("Instalar packages: ", paste(faltam, collapse = ", "))

if (!dir.exists("regiao_mes_analysis")) stop("Pasta dos modulos nao encontrada. Working directory: ", getwd())

modulos <- sort(list.files("regiao_mes_analysis", pattern = "^[0-9]{2}_.*[.]R$", full.names = TRUE))

if (length(modulos) != 11L) stop("Esperados 11 modulos; encontrados ", length(modulos), ". Working directory: ", getwd())

stopifnot(identical(substr(basename(modulos), 1, 2), sprintf("%02d", 1:11)))

if (!file.exists("regiao_mes_limpin.csv")) stop("Colocar regiao_mes_limpin.csv na pasta do projeto.")

# Guardar graficos em PDF para nao depender do tamanho do painel do RStudio.

executar_projeto <- function() {
  dir.create("resultados", showWarnings = FALSE)

  grDevices::pdf("resultados/graficos.pdf", width = 14, height = 10, onefile = TRUE)

  dispositivo <- grDevices::dev.cur()

  on.exit(grDevices::dev.off(dispositivo), add = TRUE)

  for (ficheiro in modulos) {
    parse(file = ficheiro, encoding = "UTF-8")
  }

  for (ficheiro in modulos) {
    message("Executar: ", ficheiro)
    source(ficheiro, local = .GlobalEnv, encoding = "UTF-8")
  }

  stopifnot(nrow(base) == 537L, nrow(treino) == 478L, nrow(teste) == 59L,
    nrow(resultados_globais) == 23L, nrow(previsoes_completas) == 23L * 119L,
    nome_modelo_final == "Log_smearing_regional")

  referencia <- resultados_globais[resultados_globais$Modelo == nome_modelo_final, ]

  if (abs(referencia$RMSE - 0.08612314) > 1e-6 || abs(metricas_finais_2023["RMSE"] - 0.06841999) > 1e-6)
    warning("RMSE diferente do resultado historico: investigar.")

  write.csv(resultados_globais, "resultados/validacao_global.csv", row.names = FALSE)

  write.csv(resultados_por_ano, "resultados/validacao_anual.csv", row.names = FALSE)

  write.csv(tabela_coeficientes_final, "resultados/coeficientes_HAC.csv")

  write.csv(efeitos_estruturais_final, "resultados/efeitos_2021.csv", row.names = FALSE)

  write.csv(testes_conjuntos_HAC, "resultados/testes_conjuntos_HAC.csv")

  write.csv(sensibilidade_HAC, "resultados/sensibilidade_HAC.csv", row.names = FALSE)

  write.csv(sensibilidade_Wald_HAC, "resultados/sensibilidade_Wald_HAC.csv", row.names = FALSE)

  writeLines(capture.output(sessionInfo()), "resultados/sessionInfo.txt")
}

executar_projeto()
