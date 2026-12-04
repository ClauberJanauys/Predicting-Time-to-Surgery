# 3. ANALISE EXPLORATORIA E CORRELACAO

# 3.1. Analise descritiva da variavel dependente

# 3.1.1. Medidas descritivas

summary(dados_treino$demora_media)
var(dados_treino$demora_media)

# 3.1.2. Histograma

hist(
  dados_treino$demora_media,
  breaks = 30,
  main = "Distribuicao da demora media antes da cirurgia",
  xlab = "Demora media (dias)",
  ylab = "Frequencia absoluta",
  col = "lightblue",
  border = "white"
)

abline(v = mean(dados_treino$demora_media), col = "red", lwd = 2)
abline(v = median(dados_treino$demora_media), col = "blue", lwd = 2)
legend("topright", legend = c("Media", "Mediana"), col = c("red", "blue"), lwd = 2)

# 3.1.3. Boxplot

boxplot(
  dados_treino$demora_media,
  main = "Boxplot da demora media antes da cirurgia",
  ylab = "Demora media (dias)",
  col = "lightblue"
)

# Primeiro e terceiro quartis
Q1 <- quantile(dados_treino$demora_media, 0.25)
Q3 <- quantile(dados_treino$demora_media, 0.75)

# Amplitude interquartil
AIQ <- IQR(dados_treino$demora_media)

# Limites de Tukey
limite_inferior <- Q1 - 1.5*AIQ
limite_superior <- Q3 + 1.5*AIQ

limite_inferior
limite_superior

# Numero de observacoes abaixo do limite inferior
sum(dados_treino$demora_media < limite_inferior)

# Numero de observacoes acima do limite superior
sum(dados_treino$demora_media > limite_superior)

# Percentagem de potenciais valores atipicos
mean(
  dados_treino$demora_media < limite_inferior |
    dados_treino$demora_media > limite_superior
)*100

# Identificar potenciais valores atipicos da resposta
atipicos_y <- dados_treino[
  dados_treino$demora_media < limite_inferior |
    dados_treino$demora_media > limite_superior, ]

# Distribuicao dos valores atipicos por hospital
sort(
  table(atipicos_y$hospital),
  decreasing = TRUE
)

# Distribuicao do numero de episodios
summary(atipicos_y$episodios)

# Comparar com o conjunto de treino
summary(dados_treino$episodios)

# Visualizar as 10 maiores demoras medias
head(
  atipicos_y[
    order(atipicos_y$demora_media, decreasing = TRUE),
    c("id", "hospital", "tempo", "demora_media", "episodios")
  ],
  10
)

# Histogramas - Atividade cirurgica

par(mfrow = c(1, 3))

hist(dados_treino$cirurgias_convencionais,
     main = "Cirurgias convencionais",
     xlab = "Numero de cirurgias",
     col = "lightblue")

hist(dados_treino$cirurgias_ambulatorio,
     main = "Cirurgias de ambulatorio",
     xlab = "Numero de cirurgias",
     col = "lightblue")

hist(dados_treino$cirurgias_urgentes,
     main = "Cirurgias urgentes",
     xlab = "Numero de cirurgias",
     col = "lightblue")

par(mfrow = c(1, 1))

boxplot(
  dados_treino[, vars_cirurgias],
  names = c("Convencionais", "Ambulatorio", "Urgentes"),
  main = "Atividade cirurgica",
  ylab = "Numero de cirurgias",
  col = "lightblue"
)

# Histogramas - Recursos humanos

par(mfrow = c(3, 3))

hist(dados_treino$medicos,
     main = "Medicos", xlab = "Numero", col = "lightblue")

hist(dados_treino$medicos_internos,
     main = "Medicos internos", xlab = "Numero", col = "lightblue")

hist(dados_treino$enfermeiros,
     main = "Enfermeiros", xlab = "Numero", col = "lightblue")

hist(dados_treino$tss,
     main = "TSS", xlab = "Numero", col = "lightblue")

hist(dados_treino$tdt,
     main = "TDT", xlab = "Numero", col = "lightblue")

hist(dados_treino$at,
     main = "AT", xlab = "Numero", col = "lightblue")

hist(dados_treino$ao,
     main = "AO", xlab = "Numero", col = "lightblue")

hist(dados_treino$outros,
     main = "Outros profissionais", xlab = "Numero", col = "lightblue")

hist(dados_treino$total_geral,
     main = "Total de RH", xlab = "Numero", col = "lightblue")

par(mfrow = c(1, 1))

boxplot(
  dados_treino[, setdiff(vars_rh, "total_geral")],
  names = c("Medicos", "Internos", "Enfermeiros",
            "TSS", "TDT", "AT", "AO", "Outros"),
  main = "Recursos humanos",
  ylab = "Numero de profissionais",
  col = "lightblue",
  las = 2
)

boxplot(
  dados_treino$total_geral,
  main = "Total geral de recursos humanos",
  ylab = "Numero de profissionais",
  col = "lightblue"
)

# Histogramas - Capacidade hospitalar

par(mfrow = c(1, 3))

hist(dados_treino$camas_cirurgicas,
     main = "Camas cirurgicas",
     xlab = "Numero de camas",
     col = "lightblue")

hist(dados_treino$camas_medicas,
     main = "Camas medicas",
     xlab = "Numero de camas",
     col = "lightblue")

hist(dados_treino$outras_camas,
     main = "Outras camas",
     xlab = "Numero de camas",
     col = "lightblue")

par(mfrow = c(1, 1))

boxplot(
  dados_treino[, vars_camas],
  names = c("Cirurgicas", "Medicas", "Outras"),
  main = "Capacidade hospitalar",
  ylab = "Numero de camas",
  col = "lightblue"
)

# Histogramas - Atividade de internamento

par(mfrow = c(2, 3))

hist(dados_treino$doentes_saidos_cirurgica,
     main = "Saidos - Cirurgica",
     xlab = "Doentes",
     col = "lightblue")

hist(dados_treino$doentes_saidos_medica,
     main = "Saidos - Medica",
     xlab = "Doentes",
     col = "lightblue")

hist(dados_treino$doentes_saidos_outras,
     main = "Saidos - Outras",
     xlab = "Doentes",
     col = "lightblue")

hist(dados_treino$dias_internamento_cirurgica,
     main = "Internamento - Cirurgica",
     xlab = "Dias",
     col = "lightblue")

hist(dados_treino$dias_internamento_medica,
     main = "Internamento - Medica",
     xlab = "Dias",
     col = "lightblue")

hist(dados_treino$dias_internamento_outras,
     main = "Internamento - Outras",
     xlab = "Dias",
     col = "lightblue")

par(mfrow = c(1, 1))

par(mfrow = c(1, 2))

boxplot(
  dados_treino[, c(
    "doentes_saidos_cirurgica",
    "doentes_saidos_medica",
    "doentes_saidos_outras"
  )],
  names = c("Cirurgica", "Medica", "Outras"),
  main = "Doentes saidos",
  ylab = "Numero de doentes",
  col = "lightblue"
)

boxplot(
  dados_treino[, c(
    "dias_internamento_cirurgica",
    "dias_internamento_medica",
    "dias_internamento_outras"
  )],
  names = c("Cirurgica", "Medica", "Outras"),
  main = "Dias de internamento",
  ylab = "Numero de dias",
  col = "lightblue"
)

par(mfrow = c(1, 1))

# Identificar valores atipicos segundo os boxplots

estatisticas_boxplot <- lapply(
  dados_treino[, vars_quant],
  boxplot.stats
)

# Extrair valores atipicos
atipicos_x <- lapply(
  estatisticas_boxplot,
  "[[",
  "out"
)

# Numero de valores atipicos por variavel
numero_atipicos <- lengths(atipicos_x)

# Numero de observacoes disponiveis
numero_disponiveis <- colSums(
  !is.na(dados_treino[, vars_quant])
)

# Percentagem de valores atipicos
percentagem_atipicos <-
  numero_atipicos/numero_disponiveis*100

# Tabela-resumo
resumo_atipicos <- data.frame(
  Disponiveis = numero_disponiveis,
  Atipicos = numero_atipicos,
  Percentagem = round(percentagem_atipicos, 2)
)

# Ordenar por percentagem de atipicos
resumo_atipicos <- resumo_atipicos[
  order(resumo_atipicos$Percentagem, decreasing = TRUE), ]

resumo_atipicos

# Investigar os maiores valores de cirurgias urgentes

head(
  dados_treino[
    order(dados_treino$cirurgias_urgentes,
          decreasing = TRUE),
    c("id", "hospital", "tempo",
      "cirurgias_urgentes")
  ],
  5
)

# Investigar os maiores valores de internamento medico

head(
  dados_treino[
    order(dados_treino$dias_internamento_medica,
          decreasing = TRUE),
    c("id", "hospital", "tempo",
      "dias_internamento_medica",
      "camas_medicas",
      "doentes_saidos_medica")
  ],
  5
)

# 3.3. Analise das variaveis qualitativas

# 3.3.1. Regiao

# Frequencias absolutas
table(dados_treino$regiao)

# Desvio-padrao por regiao
tapply(
  dados_treino$demora_media,
  dados_treino$regiao,
  sd
)

# Resumo descritivo por regiao
tapply(
  dados_treino$demora_media,
  dados_treino$regiao,
  summary
)

# Boxplot da resposta por regiao

par(mar = c(5, 14, 4, 2))

boxplot(
  demora_media ~ regiao,
  data = dados_treino,
  main = "Demora media por regiao",
  xlab = "Demora media (dias)",
  horizontal = TRUE,
  las = 1,
  col = "lightblue"
)

par(mar = c(5.1, 4.1, 4.1, 2.1))

# Investigar o valor extremo de cirurgias urgentes

dados_treino[
  dados_treino$hospital ==
    "centro hospitalar universitario lisboa central" &
    dados_treino$ano == 2019,
  c("id", "tempo", "cirurgias_urgentes")
]

# Investigar os valores extremos do Hospital de Loures

dados_treino[
  dados_treino$hospital == "hospital loures" &
    dados_treino$ano == 2022,
  c("id", "tempo",
    "dias_internamento_medica",
    "camas_medicas",
    "doentes_saidos_medica")
]

# 3.4. Analise da evolucao temporal

# 3.4.1. Evolucao anual

# Resumo descritivo por ano
tapply(
  dados_treino$demora_media,
  dados_treino$ano,
  summary
)

# Media por ano
media_ano <- tapply(
  dados_treino$demora_media,
  dados_treino$ano,
  mean
)

# Desvio-padrao por ano
tapply(
  dados_treino$demora_media,
  dados_treino$ano,
  sd
)

# Gráficos de evolução anual

plot(
  as.numeric(names(media_ano)),
  media_ano,
  type = "b",
  pch = 19,
  col = "steelblue",
  lwd = 2,
  main = "Evolucao anual da demora media",
  xlab = "Ano",
  ylab = "Demora media (dias)",
  xaxt = "n"
)

axis(1, at = 2015:2022)
abline(h = mean(dados_treino$demora_media), col = "red", lty = 2)

boxplot(
  demora_media ~ ano,
  data = dados_treino,
  main = "Demora media por ano",
  xlab = "Ano",
  ylab = "Demora media (dias)",
  col = "lightblue"
)

# 3.4.2. Sazonalidade mensal

# Frequencias
table(dados_treino$mes)

# Resumo descritivo por mes
tapply(
  dados_treino$demora_media,
  dados_treino$mes,
  summary
)

# Media por mes
media_mes <- tapply(
  dados_treino$demora_media,
  dados_treino$mes,
  mean
)

# Gráficos evolução mensal

plot(
  1:12,
  media_mes,
  type = "b",
  pch = 19,
  col = "steelblue",
  lwd = 2,
  main = "Sazonalidade mensal da demora media",
  xlab = "Mes",
  ylab = "Demora media (dias)",
  xaxt = "n"
)

axis(
  1,
  at = 1:12,
  labels = c("Jan", "Fev", "Mar", "Abr",
             "Mai", "Jun", "Jul", "Ago",
             "Set", "Out", "Nov", "Dez")
)

abline(h = mean(dados_treino$demora_media), col = "red", lty = 2)

boxplot(
  demora_media ~ mes,
  data = dados_treino,
  main = "Demora media por mes",
  xlab = "Mes",
  ylab = "Demora media (dias)",
  col = "lightblue"
)

# 3.4.3. Sazonalidade trimestral

# Frequencias
table(dados_treino$trimestre)

# Resumo descritivo por trimestre
tapply(
  dados_treino$demora_media,
  dados_treino$trimestre,
  summary
)

# Media por trimestre
media_trimestre <- tapply(
  dados_treino$demora_media,
  dados_treino$trimestre,
  mean
)

# Gráfico evolução trimestral

plot(
  1:4,
  media_trimestre,
  type = "b",
  pch = 19,
  col = "steelblue",
  lwd = 2,
  main = "Sazonalidade trimestral da demora media",
  xlab = "Trimestre",
  ylab = "Demora media (dias)",
  xaxt = "n"
)

axis(
  1,
  at = 1:4,
  labels = c("T1", "T2", "T3", "T4")
)

abline(h = mean(dados_treino$demora_media), col = "red", lty = 2)

boxplot(
  demora_media ~ trimestre,
  data = dados_treino,
  main = "Demora media por trimestre",
  xlab = "Trimestre",
  ylab = "Demora media (dias)",
  col = "lightblue"
)

# 3.5. Diagramas de dispersao entre X e Y

cor_pontos <- adjustcolor("steelblue", alpha.f = 0.3)

# 3.5.1. Atividade cirurgica

par(mfrow = c(1, 3))

plot(demora_media ~ cirurgias_convencionais,
     data = dados_treino,
     main = "Cirurgias convencionais",
     xlab = "Numero de cirurgias",
     ylab = "Demora media (dias)",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ cirurgias_ambulatorio,
     data = dados_treino,
     main = "Cirurgias de ambulatorio",
     xlab = "Numero de cirurgias",
     ylab = "Demora media (dias)",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ cirurgias_urgentes,
     data = dados_treino,
     main = "Cirurgias urgentes",
     xlab = "Numero de cirurgias",
     ylab = "Demora media (dias)",
     pch = 19, cex = 0.5, col = cor_pontos)

par(mfrow = c(1, 1))

# 3.5.2. Recursos humanos

par(mfrow = c(3, 3))

plot(demora_media ~ medicos,
     data = dados_treino,
     main = "Medicos sem internos",
     xlab = "Numero de profissionais", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ medicos_internos,
     data = dados_treino,
     main = "Medicos internos",
     xlab = "Numero de profissionais", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ enfermeiros,
     data = dados_treino,
     main = "Enfermeiros",
     xlab = "Numero de profissionais", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ tss,
     data = dados_treino,
     main = "TSS",
     xlab = "Numero de profissionais", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ tdt,
     data = dados_treino,
     main = "TDT",
     xlab = "Numero de profissionais", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ at,
     data = dados_treino,
     main = "AT",
     xlab = "Numero de profissionais", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ ao,
     data = dados_treino,
     main = "AO",
     xlab = "Numero de profissionais", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ outros,
     data = dados_treino,
     main = "Outros profissionais",
     xlab = "Numero de profissionais", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ total_geral,
     data = dados_treino,
     main = "Total de RH",
     xlab = "Numero de profissionais", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

par(mfrow = c(1, 1))

# 3.5.3. Capacidade hospitalar

par(mfrow = c(1, 3))

plot(demora_media ~ camas_cirurgicas,
     data = dados_treino,
     main = "Camas cirurgicas",
     xlab = "Numero de camas", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ camas_medicas,
     data = dados_treino,
     main = "Camas medicas",
     xlab = "Numero de camas", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ outras_camas,
     data = dados_treino,
     main = "Outras camas",
     xlab = "Numero de camas", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

par(mfrow = c(1, 1))

# 3.5.4. Atividade de internamento

par(mfrow = c(2, 3))

plot(demora_media ~ doentes_saidos_cirurgica,
     data = dados_treino,
     main = "Saidos - Cirurgica",
     xlab = "Numero de doentes", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ doentes_saidos_medica,
     data = dados_treino,
     main = "Saidos - Medica",
     xlab = "Numero de doentes", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ doentes_saidos_outras,
     data = dados_treino,
     main = "Saidos - Outras",
     xlab = "Numero de doentes", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ dias_internamento_cirurgica,
     data = dados_treino,
     main = "Internamento - Cirurgica",
     xlab = "Numero de dias", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ dias_internamento_medica,
     data = dados_treino,
     main = "Internamento - Medica",
     xlab = "Numero de dias", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

plot(demora_media ~ dias_internamento_outras,
     data = dados_treino,
     main = "Internamento - Outras",
     xlab = "Numero de dias", ylab = "Demora media",
     pch = 19, cex = 0.5, col = cor_pontos)

par(mfrow = c(1, 1))

# 3.6. Matriz de correlacoes

# 3.6.1. Construir matriz de correlacoes

vars_cor <- c(
  "demora_media",
  vars_quant,
  "ano"
)

dados_cor <- dados_treino[, vars_cor]

# Matriz de correlacoes de Pearson
matriz_cor <- cor(
  dados_cor,
  use = "pairwise.complete.obs",
  method = "pearson"
)

# Visualizar matriz
round(matriz_cor, 3)

View(round(matriz_cor, 3))

# Numero de observacoes utilizadas em cada correlacao

matriz_n <- crossprod(!is.na(as.matrix(dados_cor)))

# 3.6.2. Correlacoes com a variavel dependente

cor_resposta <- matriz_cor[
  -1, "demora_media"
]

# Ordenar pela intensidade da correlacao
sort(abs(cor_resposta), decreasing = TRUE)

# Tabela de correlacoes com a resposta
resumo_cor <- data.frame(
  Correlacao = round(cor_resposta, 4),
  N = matriz_n[-1, "demora_media"]
)

# Ordenar pelo valor absoluto da correlacao
resumo_cor <- resumo_cor[
  order(abs(resumo_cor$Correlacao),
        decreasing = TRUE), ]

resumo_cor

# 3.6.3. Grafico das correlacoes com a resposta

cor_ordenada <- sort(cor_resposta)

par(mar = c(5, 17, 4, 2))

barplot(
  cor_ordenada,
  horiz = TRUE,
  las = 1,
  col = ifelse(cor_ordenada >= 0,
               "steelblue", "tomato"),
  main = "Correlacoes com a demora media",
  xlab = "Coeficiente de Pearson",
  xlim = c(-1, 1),
  cex.names = 0.8
)

abline(v = 0, col = "black", lwd = 2)

par(mar = c(5.1, 4.1, 4.1, 2.1))

# 3.6.4. Correlacoes entre os preditores

# Retirar a variavel dependente da matriz
matriz_cor_x <- matriz_cor[-1, -1]

# Visualizar matriz
View(round(matriz_cor_x, 3))

# Identificar pares com correlacao elevada

pares_cor <- which(
  abs(matriz_cor_x) >= 0.80 &
    upper.tri(matriz_cor_x),
  arr.ind = TRUE
)

# Construir tabela dos pares identificados

cor_elevadas <- data.frame(
  Variavel_1 = rownames(matriz_cor_x)[pares_cor[, 1]],
  
  Variavel_2 = colnames(matriz_cor_x)[pares_cor[, 2]],
  
  Correlacao = round(matriz_cor_x[pares_cor], 4)
)

# Ordenar pela intensidade da correlacao
cor_elevadas <- cor_elevadas[
  order(abs(cor_elevadas$Correlacao),
        decreasing = TRUE), ]

print(cor_elevadas, row.names = FALSE)

# Numero de pares identificados
nrow(cor_elevadas)


# 2.5. Construcao da amostra comum de casos completos

# 2.5.1. Variaveis candidatas a modelacao

vars_modelo <- c(
  var_resposta,
  vars_quant,
  vars_contextuais
)

vars_modelo
length(vars_modelo)

# 2.5.2. Selecao de casos completos

casos_completos <- complete.cases(dados_treino[, vars_modelo])
sum(casos_completos)
sum(!casos_completos)

# Criar amostra comum de modelacao
dados_modelo <- dados_treino[casos_completos, ]

dados_excluidos_x <- dados_treino[!casos_completos, ]

# Remover niveis de fatores sem observacoes
dados_modelo <- droplevels(dados_modelo)

dim(dados_modelo)
dim(dados_excluidos_x)

# Percentagem de observacoes preservadas
nrow(dados_modelo)/nrow(dados_treino)*100

# Percentagem de observacoes excluidas
nrow(dados_excluidos_x)/nrow(dados_treino)*100

# Confirmar ausencia de NA nas variaveis candidatas
colSums(is.na(dados_modelo[, vars_modelo]))

# 2.5.3. Impacto da selecao de casos completos

# Frequencias por regiao antes e depois
table(dados_treino$regiao, casos_completos)

# Percentagem de observacoes preservadas por regiao
round(
  tapply(
    casos_completos,
    dados_treino$regiao,
    mean
  )*100,
2)

# Frequencias por ano antes e depois
table(dados_treino$ano, casos_completos)

# Percentagem de observacoes preservadas por ano
round(
  tapply(
    casos_completos,
    dados_treino$ano,
    mean
  )*100,
  2
)

# Percentagem de observacoes preservadas por hospital

retencao_hospital <- tapply(
  casos_completos,
  dados_treino$hospital,
  mean
)*100

sort(round(retencao_hospital, 2))

# Identificar hospitais totalmente excluidos
names(retencao_hospital[retencao_hospital == 0])

# Numero de hospitais antes e depois
nlevels(dados_treino$hospital)
nlevels(dados_modelo$hospital)

# Numero de regioes antes e depois
nlevels(dados_treino$regiao)
nlevels(dados_modelo$regiao)

# 2.5.4. Comparacao da resposta antes e depois

# Amostra elegivel
summary(dados_treino$demora_media)
sd(dados_treino$demora_media)

# Amostra comum de modelacao
summary(dados_modelo$demora_media)
sd(dados_modelo$demora_media)

# Observacoes excluidas
summary(dados_excluidos_x$demora_media)
sd(dados_excluidos_x$demora_media)

boxplot(
  demora_media ~ casos_completos,
  data = dados_treino,
  names = c("Excluidas", "Mantidas"),
  main = "Impacto da selecao de casos completos",
  xlab = "Observacoes",
  ylab = "Demora media (dias)",
  col = c("lightcoral", "lightblue")
)