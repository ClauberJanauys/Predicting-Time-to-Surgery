# Dataset: Hospital-Mes

# 1. PREPARACAO DOS DADOS

# 1.1. Importacao e inspecao inicial

library(car)
library(lmtest)
library(boot)

dados_originais <- read.csv(
  "data/analise/hospital_mes/hospital_mes.csv",
  check.names = FALSE
)

# Dimensao do dataset
dim(dados_originais)

# Nome das variaveis
names(dados_originais)

# Estrutura e tipos das variaveis
str(dados_originais)

# Resumo descritivo
summary(dados_originais)


# 1.2. Verificacao da integridade dos dados

# 1.2.1. Valores omissos

# Numero de valores omissos por variavel
colSums(is.na(dados_originais))

# Percentagem de valores omissos por variavel
round(colMeans(is.na(dados_originais))*100, 2)

# Numero total de valores omissos
sum(is.na(dados_originais))

# Percentagem de valores omissos no dataset
mean(is.na(dados_originais))*100

# 1.2.2. Observacoes duplicadas

# Numero de observacoes duplicadas
sum(duplicated(dados_originais))

# Definir chave da unidade de analise
chave <- c("instituicao_id", "ano", "mes")

# Verificar duplicados Hospital-Mes
sum(duplicated(dados_originais[, chave]))

# 1.2.3. Cobertura hospitalar e regional

# Numero de identificadores hospitalares
length(unique(na.omit(dados_originais$instituicao_id)))

# Numero de nomes de instituicoes
length(unique(na.omit(dados_originais$instituicao)))

# Numero de regioes
length(unique(na.omit(dados_originais$regiao)))

# Identificadores dos hospitais
unique(dados_originais$instituicao_id)

# Regioes existentes
unique(dados_originais$regiao)

# Numero de observacoes por hospital
table(dados_originais$instituicao_id,
      useNA = "ifany")

# Numero de observacoes por regiao
table(dados_originais$regiao,
      useNA = "ifany")

# 1.2.4. Cobertura temporal

# Periodo temporal
range(dados_originais$ano)

# Observacoes por ano
table(dados_originais$ano)

# Observacoes por mes
table(dados_originais$mes)

# Observacoes por trimestre
table(dados_originais$trimestre)

# Distribuicao das observacoes por ano e mes
table(
  dados_originais$ano,
  dados_originais$mes
)

# Distribuicao das observacoes por hospital e ano
table(
  dados_originais$instituicao_id,
  dados_originais$ano
)

# Numero de observacoes por hospital
sort(table(dados_originais$instituicao_id))


# 1.3. Simplificacao dos nomes das variaveis

# Criar copia integral do dataset original
dados <- dados_originais

# Simplificar os nomes das variaveis
names(dados) <- c(
  "hospital",
  "tempo",
  "instituicao",
  "regiao",
  "dias_ate_cirurgia",
  "episodios",
  "demora_media",
  "cirurgias_programadas",
  "cirurgias_convencionais",
  "cirurgias_ambulatorio",
  "cirurgias_urgentes",
  "medicos",
  "medicos_internos",
  "enfermeiros",
  "tss",
  "farmaceuticos",
  "farmaceuticos_residentes",
  "tdt",
  "at",
  "ao",
  "ts",
  "outros",
  "total_geral",
  "camas_cirurgicas",
  "camas_medicas",
  "camas_neutras",
  "outras_camas",
  "doentes_saidos_cirurgica",
  "doentes_saidos_medica",
  "doentes_saidos_outras",
  "dias_internamento_cirurgica",
  "dias_internamento_medica",
  "dias_internamento_outras",
  "tem_demora",
  "tem_cirurgias",
  "tem_rh",
  "tem_camas",
  "tem_internamento",
  "ano",
  "mes",
  "trimestre"
)

# Criar identificador unico por observacao
dados$id <- 1:nrow(dados)

# Verificar dimensao final
dim(dados)

# Verificar identificadores duplicados
sum(duplicated(dados$id))

# Selecionar observacoes de treino com resposta valida
dados_aux <- dados[
  dados$ano < 2023 &
    is.finite(dados$demora_media) &
    dados$demora_media >= 0 &
    is.finite(dados$episodios) &
    dados$episodios > 0, ]

# Percentagem de valores omissos por variavel
percentagem_na <- colMeans(is.na(dados_aux))*100

# Identificar variaveis com mais de 25% de omissos
vars_excluir <- names(percentagem_na[percentagem_na > 25])
round(percentagem_na[vars_excluir], 2)

dados <- dados[, !names(dados) %in% vars_excluir]

# Verificar resultado
dim(dados)
names(dados)
rm(dados_aux)

# 1.4. Classificacao das variaveis

# 1.4.1. Variavel dependente

var_resposta <- "demora_media"

# 1.4.2. Variaveis independentes quantitativas

# Atividade cirurgica
vars_cirurgias <- c(
  "cirurgias_programadas",
  "cirurgias_convencionais",
  "cirurgias_ambulatorio",
  "cirurgias_urgentes"
)

# Recursos humanos
vars_rh <- c(
  "medicos",
  "medicos_internos",
  "enfermeiros",
  "tss",
  "tdt",
  "at",
  "ao",
  "outros",
  "total_geral"
)

# Capacidade hospitalar
vars_camas <- c(
  "camas_cirurgicas",
  "camas_medicas",
  "outras_camas"
)

# Atividade de internamento
vars_internamento <- c(
  "doentes_saidos_cirurgica",
  "doentes_saidos_medica",
  "doentes_saidos_outras",
  "dias_internamento_cirurgica",
  "dias_internamento_medica",
  "dias_internamento_outras"
)

# Conjunto de preditores quantitativos candidatos
vars_quant <- c(
  vars_cirurgias,
  vars_rh,
  vars_camas,
  vars_internamento
)

# Verificar variaveis candidatas
vars_quant
length(vars_quant)

# 1.4.3. Variaveis contextuais e temporais

vars_contextuais <- c(
  "regiao",
  "ano",
  "mes",
  "trimestre"
)

# 1.4.4. Variaveis identificadoras

vars_identificadores <- c(
  "id",
  "hospital",
  "instituicao",
  "tempo"
)

# 1.4.5. Componentes da variavel dependente

vars_componentes <- c(
  "dias_ate_cirurgia",
  "episodios"
)

# 1.4.6. Indicadores de disponibilidade

vars_disponibilidade <- c(
  "tem_demora",
  "tem_cirurgias",
  "tem_rh",
  "tem_camas",
  "tem_internamento"
)

# Verificar categorias e frequencias
table(dados$tem_demora)
table(dados$tem_cirurgias)
table(dados$tem_rh)
table(dados$tem_camas)
table(dados$tem_internamento)

# 1.4.7. Validacao da classificacao

vars_classificadas <- c(
  var_resposta,
  vars_quant,
  vars_contextuais,
  vars_identificadores,
  vars_componentes,
  vars_disponibilidade
)

# Numero de variaveis classificadas
length(vars_classificadas)

# 1.5. Validacao da variavel dependente

# 1.5.1. Valores omissos e invalidos

# Valores omissos
sum(is.na(dados$demora_media))
sum(is.na(dados$dias_ate_cirurgia))
sum(is.na(dados$episodios))

# Valores negativos
sum(dados$demora_media < 0, na.rm = TRUE)
sum(dados$dias_ate_cirurgia < 0, na.rm = TRUE)
sum(dados$episodios < 0, na.rm = TRUE)

# Valores infinitos
sum(is.infinite(dados$demora_media))
sum(is.infinite(dados$dias_ate_cirurgia))
sum(is.infinite(dados$episodios))

# Valores iguais a zero
sum(dados$demora_media == 0, na.rm = TRUE)
sum(dados$dias_ate_cirurgia == 0, na.rm = TRUE)
sum(dados$episodios == 0, na.rm = TRUE)

# 1.5.2. Origem dos valores omissos na resposta

# Resposta omissa e denominador igual a zero
sum(
  is.na(dados$demora_media) &
    dados$episodios == 0,
  na.rm = TRUE
)

# Resposta omissa e denominador omisso
sum(
  is.na(dados$demora_media) &
    is.na(dados$episodios)
)

# Resposta omissa e numerador omisso
sum(
  is.na(dados$demora_media) &
    is.na(dados$dias_ate_cirurgia)
)

# Resposta omissa apesar de existirem componentes validas
sum(
  is.na(dados$demora_media) &
    is.finite(dados$episodios) &
    dados$episodios > 0 &
    is.finite(dados$dias_ate_cirurgia) &
    dados$dias_ate_cirurgia >= 0
)

# 1.5.3. Validacao do calculo da resposta

# Identificar observacoes com componentes validas
validos_calculo <-
  is.finite(dados$dias_ate_cirurgia) &
  is.finite(dados$episodios) &
  dados$dias_ate_cirurgia >= 0 &
  dados$episodios > 0

# Criar vetor auxiliar
demora_calculada <- rep(NA_real_, nrow(dados))

# Calcular demora media apenas nos casos validos
demora_calculada[validos_calculo] <-
  dados$dias_ate_cirurgia[validos_calculo] /
  dados$episodios[validos_calculo]

# Comparar valores originais e calculados
all.equal(
  dados$demora_media,
  demora_calculada
)

# Calcular diferencas
diferenca <- dados$demora_media - demora_calculada

summary(diferenca)

# Maior diferenca absoluta
max(abs(diferenca), na.rm = TRUE)

# Identificar divergencias relevantes
which(abs(diferenca) > 0.000001)

# Identificar incompatibilidades nos valores omissos
which(
  is.na(dados$demora_media) !=
    is.na(demora_calculada)
)

# 1.5.4. Distribuicao dos valores omissos

# Criar amostra auxiliar de treino
dados_aux <- dados[dados$ano < 2023, ]

# Valores omissos por ano
table(
  dados_aux$ano,
  is.na(dados_aux$demora_media)
)

# Valores omissos por regiao
table(
  dados_aux$regiao,
  is.na(dados_aux$demora_media)
)

# Valores omissos por hospital
table(
  dados_aux$hospital,
  is.na(dados_aux$demora_media)
)

# Percentagem de omissos por hospital
omissos_hospital <- tapply(
  is.na(dados_aux$demora_media),
  dados_aux$hospital,
  mean
)*100

# Ordenar por percentagem de omissos
sort(
  round(omissos_hospital, 2),
  decreasing = TRUE
)


# 2. CONSTRUCAO DA AMOSTRA DE MODELACAO

# 2.1. Selecao das observacoes com resposta valida

validos_y <-
  is.finite(dados$demora_media) &
  dados$demora_media >= 0 &
  is.finite(dados$dias_ate_cirurgia) &
  dados$dias_ate_cirurgia >= 0 &
  is.finite(dados$episodios) &
  dados$episodios > 0

# Criar dataset com resposta valida
dados_elegiveis <- dados[validos_y, ]

# Guardar observacoes excluidas
dados_excluidos_y <- dados[!validos_y, ]

# Verificar dimensoes
dim(dados)
dim(dados_elegiveis)
dim(dados_excluidos_y)

# Confirmar ausencia de NA na resposta
sum(is.na(dados_elegiveis$demora_media))

# Dados de treino: 2015-2022

dados_treino <- dados_elegiveis[dados_elegiveis$ano < 2023, ]

# Dados de validacao: 2023

dados_teste <- dados_elegiveis[dados_elegiveis$ano == 2023, ]

# Dimensoes
dim(dados_treino)
dim(dados_teste)

# Periodos temporais
range(dados_treino$ano)
range(dados_teste$ano)

# 2.2. Preparacao dos tipos de variaveis

# 2.2.1. Conversao de variaveis qualitativas

dados_treino$regiao <- as.factor(dados_treino$regiao)

dados_treino$hospital <- as.factor(dados_treino$hospital)

dados_treino$mes <- as.factor(dados_treino$mes)

dados_treino$trimestre <- as.factor(dados_treino$trimestre)

# 2.2.2. Verificacao dos niveis

levels(dados_treino$regiao)
levels(dados_treino$hospital)
levels(dados_treino$mes)
levels(dados_treino$trimestre)

# Numero de niveis de cada variavel

nlevels(dados_treino$regiao)
nlevels(dados_treino$hospital)
nlevels(dados_treino$mes)
nlevels(dados_treino$trimestre)

dim(dados_treino)

# 2.3. Variabilidade e valores invalidos nos preditores

# 2.3.1. Valores negativos e infinitos

# Numero de valores negativos por preditor
colSums(
  dados_treino[, vars_quant] < 0,
  na.rm = TRUE
)

# Numero de valores infinitos por preditor
colSums(
  is.infinite(as.matrix(dados_treino[, vars_quant]))
)

# 2.3.2. Valores iguais a zero

# Numero de zeros por preditor
colSums(
  dados_treino[, vars_quant] == 0,
  na.rm = TRUE
)

# Percentagem de zeros entre os valores disponiveis
round(
  colMeans(
    dados_treino[, vars_quant] == 0,
    na.rm = TRUE
  )*100,
  2
)

# 2.3.3. Variabilidade dos preditores

# Variancia
sapply(
  dados_treino[, vars_quant],
  var,
  na.rm = TRUE
)

# Desvio-padrao
sapply(
  dados_treino[, vars_quant],
  sd,
  na.rm = TRUE
)

# 2.3.4. Tabela-resumo dos preditores

qualidade_preditores <- data.frame(
  Disponiveis = colSums(
    !is.na(dados_treino[, vars_quant])
  ),
  
  Omissos = colSums(
    is.na(dados_treino[, vars_quant])
  ),
  
  Percentagem_NA = round(
    colMeans(is.na(dados_treino[, vars_quant]))*100,
    2
  ),
  
  Percentagem_zeros = round(
    colMeans(
      dados_treino[, vars_quant] == 0,
      na.rm = TRUE
    )*100,
    2
  ),
  
  Minimo = sapply(
    dados_treino[, vars_quant],
    min,
    na.rm = TRUE
  ),
  
  Maximo = sapply(
    dados_treino[, vars_quant],
    max,
    na.rm = TRUE
  ),
  
  Desvio_padrao = round(
    sapply(
      dados_treino[, vars_quant],
      sd,
      na.rm = TRUE
    ),
    2
  )
)

View(qualidade_preditores)

# 2.4. Dependencias matematicas entre variaveis

# 2.4.1. Intervencoes cirurgicas

# Calcular a diferenca entre o total e as componentes
diferenca_cirurgias <-
  dados_treino$cirurgias_programadas -
  (dados_treino$cirurgias_convencionais +
     dados_treino$cirurgias_ambulatorio)

# Numero de observacoes comparaveis
sum(!is.na(diferenca_cirurgias))

# Numero de observacoes em que a igualdade se verifica
sum(diferenca_cirurgias == 0, na.rm = TRUE)

# Numero de observacoes em que a igualdade nao se verifica
sum(diferenca_cirurgias != 0, na.rm = TRUE)

# 2.4.2. Recursos humanos

# Calcular a soma das categorias de RH mantidas
soma_rh <-
  dados_treino$medicos +
  dados_treino$medicos_internos +
  dados_treino$enfermeiros +
  dados_treino$tss +
  dados_treino$tdt +
  dados_treino$at +
  dados_treino$ao +
  dados_treino$outros

# Calcular a diferenca
diferenca_rh <- dados_treino$total_geral - soma_rh

# Resumo das diferencas
summary(diferenca_rh)

# Numero de observacoes comparaveis
sum(!is.na(diferenca_rh))

# Total igual a soma das componentes
sum(diferenca_rh == 0, na.rm = TRUE)

# Total superior a soma das componentes
sum(diferenca_rh > 0, na.rm = TRUE)

# Total inferior a soma das componentes
sum(diferenca_rh < 0, na.rm = TRUE)

# Maior diferenca absoluta
max(abs(diferenca_rh), na.rm = TRUE)

# 2.4.3. Exclusao por redundancia matematica

# Excluir cirurgias programadas da lista de candidatas
# Programadas = Convencionais + Ambulatorio

vars_cirurgias <- setdiff(
  vars_cirurgias,
  "cirurgias_programadas"
)

# Atualizar conjunto de preditores quantitativos
vars_quant <- c(
  vars_cirurgias,
  vars_rh,
  vars_camas,
  vars_internamento
)

# Verificar preditores restantes
vars_quant
length(vars_quant)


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


# 10. ANALISE DOS RESIDUOS

# 10.1. Extracao dos residuos

# Familia VIF6

residuos <- residuals(modelo_contextual)
residuos_padronizados <- rstandard(modelo_contextual)

# Familia VIF10

residuos_alt <- residuals(modelo_contextual_alternativo)
residuos_padronizados_alt <- rstandard(modelo_contextual_alternativo)

# 10.2. Pressuposto 1 - Media zero

mean(residuos)
mean(residuos_alt)

par(mfrow = c(1, 2))

plot(fitted(modelo_contextual), residuos,
     main = "VIF6",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 19, col = cor_pontos)
abline(h = 0, col = "red")

plot(fitted(modelo_contextual_alternativo), residuos_alt,
     main = "VIF10",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 19, col = cor_pontos)
abline(h = 0, col = "red")

par(mfrow = c(1, 1))

# 10.3. Pressuposto 2 - Homocedasticidade

ncvTest(modelo_contextual)

ncvTest(modelo_contextual_alternativo)

# 10.4. Pressuposto 3 - Normalidade

par(mfrow = c(2, 2))

# Familia VIF6

hist(residuos_padronizados,
     main = "Histograma - VIF6",
     xlab = "Residuos padronizados",
     col = "steelblue")

qqnorm(residuos_padronizados,
       main = "QQplot - VIF6",
       pch = 19, col = cor_pontos)

qqline(residuos_padronizados, col = "red")

# Familia VIF10

hist(residuos_padronizados_alt,
     main = "Histograma - VIF10",
     xlab = "Residuos padronizados",
     col = "steelblue")

qqnorm(residuos_padronizados_alt,
       main = "QQplot - VIF10",
       pch = 19, col = cor_pontos)

qqline(residuos_padronizados_alt, col = "red")

par(mfrow = c(1, 1))

# 10.4.2. Teste de Shapiro-Wilk

shapiro.test(residuos_padronizados)

shapiro.test(residuos_padronizados_alt)

# 10.5. Pressuposto 4 - Independencia

ordem <- order(dados_modelo$hospital,
               dados_modelo$ano,
               as.numeric(as.character(dados_modelo$mes)))

# Limites entre hospitais

limites <- cumsum(table(dados_modelo$hospital))

# Representacao grafica

par(mfrow = c(1, 2))

plot(residuos_padronizados[ordem],
     main = "VIF6",
     xlab = "Ordem das observacoes",
     ylab = "Residuos padronizados",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")
abline(v = limites + 0.5, col = "grey", lty = 3)

plot(residuos_padronizados_alt[ordem],
     main = "VIF10",
     xlab = "Ordem das observacoes",
     ylab = "Residuos padronizados",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")
abline(v = limites + 0.5, col = "grey", lty = 3)

par(mfrow = c(1, 1))

# 10.6. Conclusao da analise dos residuos

# MEDIA ZERO
# Ambos os modelos apresentam media amostral
# dos residuos aproximadamente igual a zero.
# Contudo, existem padroes graficos que colocam
# em causa a media condicional nula.

# HOMOCEDASTICIDADE
# A dispersao dos residuos nao apresenta uma
# largura uniforme ao longo dos valores ajustados.
# O teste ncvTest fornece evidencia de
# heterocedasticidade em ambos os modelos.

# NORMALIDADE
# O teste de Shapiro-Wilk, os histogramas e
# os QQplots indicam desvios relevantes
# relativamente a normalidade em ambos os modelos.
# Destaca-se a assimetria positiva e a presenca
# de residuos padronizados de elevada magnitude.

# INDEPENDENCIA
# A analise grafica dos residuos ordenados por
# hospital e periodo nao permite identificar
# claramente padroes de dependencia entre os erros.
# Contudo, a estrutura temporal dos dados e a
# existencia de observacoes repetidas das mesmas
# instituicoes tornam plausivel a dependencia.
# O teste de Durbin-Watson nao foi aplicado por
# nao ser adequado a estrutura global dos dados.
# Assim, a avaliacao do pressuposto da
# independencia dos erros é inconclusiva,
# constituindo uma limitacao do estudo.

# CONCLUSAO GERAL
# Ambas as familias de modelos apresentam
# evidencias de violacao dos pressupostos de
# homocedasticidade e normalidade.
# O pressuposto de media condicional nula
# é questionavel e a independencia é inconclusiva.

# Estas limitacoes devem ser consideradas na
# interpretacao dos testes de hipoteses e dos
# intervalos de confianca dos modelos.

# Os resultados justificam a investigacao
# de outliers, leverage e pontos influentes
# antes de proceder a eventuais modificacoes
# dos modelos.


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

# 14.5. Transformacao e reformulacao dos modelos

# 14.5.1. Transformacao logaritmica da resposta

# Verificar os valores da resposta

range(dados_modelo$demora_media)

sum(dados_modelo$demora_media == 0)

# Familia VIF6

modelo_log <- update(
  modelo_contextual,
  log(1 + demora_media) ~ .
)

summary(modelo_log)

# Familia VIF10

modelo_alt_log <- update(
  modelo_contextual_alternativo,
  log(1 + demora_media) ~ .
)

summary(modelo_alt_log)

# 14.5.2. Comparacao dos pressupostos

modelos_transformacao <- list(
  VIF6_Original = modelo_contextual,
  VIF6_Log = modelo_log,
  VIF10_Original = modelo_contextual_alternativo,
  VIF10_Log = modelo_alt_log
)

testes_ncv_log <- lapply(
  modelos_transformacao, ncvTest
)

residuos_pad_log <- lapply(
  modelos_transformacao, rstandard
)

testes_shapiro_log <- lapply(
  residuos_pad_log, shapiro.test
)

comparacao_transformacao <- data.frame(
  NCV_estatistica = sapply(
    testes_ncv_log, "[[", "ChiSquare"
  ),
  
  NCV_p = sapply(
    testes_ncv_log, "[[", "p"
  ),
  
  Shapiro_W = sapply(
    testes_shapiro_log, "[[", "statistic"
  ),
  
  Shapiro_p = sapply(
    testes_shapiro_log, "[[", "p.value"
  )
)

signif(comparacao_transformacao, 5)

# 14.5.3. Analise grafica dos modelos transformados

par(mfrow = c(2, 2))

# Familia VIF6

plot(fitted(modelo_log),
     residuals(modelo_log),
     main = "Residuos - VIF6 Log",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")

qqnorm(rstandard(modelo_log),
       main = "QQplot - VIF6 Log",
       pch = 19, col = cor_pontos)

qqline(rstandard(modelo_log), col = "red")


# Familia VIF10

plot(fitted(modelo_alt_log),
     residuals(modelo_alt_log),
     main = "Residuos - VIF10 Log",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")

qqnorm(rstandard(modelo_alt_log),
       main = "QQplot - VIF10 Log",
       pch = 19, col = cor_pontos)

qqline(rstandard(modelo_alt_log), col = "red")

par(mfrow = c(1, 1))

# 14.5.5. Transformacao logaritmica sem adicao de 1

# Familia VIF6

modelo_ln <- update(
  modelo_contextual,
  log(demora_media) ~ .
)

summary(modelo_ln)

# Familia VIF10

modelo_alt_ln <- update(
  modelo_contextual_alternativo,
  log(demora_media) ~ .
)

summary(modelo_alt_ln)

# 14.5.6. Comparacao das transformacoes

modelos_transformacao$VIF6_Ln <- modelo_ln

modelos_transformacao$VIF10_Ln <- modelo_alt_ln

testes_ncv_log <- lapply(
  modelos_transformacao, ncvTest
)

residuos_pad_log <- lapply(
  modelos_transformacao, rstandard
)

testes_shapiro_log <- lapply(
  residuos_pad_log, shapiro.test
)

comparacao_transformacao <- data.frame(
  NCV_estatistica = sapply(
    testes_ncv_log, "[[", "ChiSquare"
  ),
  
  NCV_p = sapply(
    testes_ncv_log, "[[", "p"
  ),
  
  Shapiro_W = sapply(
    testes_shapiro_log, "[[", "statistic"
  ),
  
  Shapiro_p = sapply(
    testes_shapiro_log, "[[", "p.value"
  )
)

signif(comparacao_transformacao, 5)

# 14.5.7. Analise grafica

par(mfrow = c(2, 2))

# Familia VIF6

plot(fitted(modelo_ln),
     residuals(modelo_ln),
     main = "Residuos - VIF6 Ln",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")

qqnorm(rstandard(modelo_ln),
       main = "QQplot - VIF6 Ln",
       pch = 19, col = cor_pontos)

qqline(rstandard(modelo_ln), col = "red")

# Familia VIF10

plot(fitted(modelo_alt_ln),
     residuals(modelo_alt_ln),
     main = "Residuos - VIF10 Ln",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")

qqnorm(rstandard(modelo_alt_ln),
       main = "QQplot - VIF10 Ln",
       pch = 19, col = cor_pontos)

qqline(rstandard(modelo_alt_ln), col = "red")

par(mfrow = c(1, 1))

# 14.5.8. Conclusao das transformacoes

# Ambas as transformacoes logaritmicas apresentam
# melhorias relativamente a normalidade dos residuos.

# A transformacao log(demora_media) apresenta
# resultados ligeiramente superiores na normalidade,
# mas menos favoraveis na homocedasticidade.

# A transformacao log(1 + demora_media) apresenta
# um melhor equilibrio entre os dois pressupostos.

# Na familia VIF6, o teste ncvTest deixa de
# rejeitar a hipotese de variancia constante.

# Optou-se provisoriamente pela transformacao
# log(1 + demora_media) em ambas as familias.

# A transformacao nao altera a multicolinearidade,
# uma vez que os preditores e a amostra se mantem.

# Persistem limitacoes relativamente a normalidade,
# media condicional nula e independencia dos erros.

# 14.6. Reavaliacao dos modelos transformados

# 14.6.1. Outliers e influencia

# Familia VIF6

residuos_pad_log_vif6 <- rstandard(modelo_log)

outliers_log <- which(abs(residuos_pad_log_vif6) >= 3)

cook_log <- cooks.distance(modelo_log)

dff_log <- dffits(modelo_log)

influentes_dff_log <- which(abs(dff_log) > limite_dff)


# Familia VIF10

residuos_pad_log_vif10 <- rstandard(modelo_alt_log)

outliers_alt_log <- which(abs(residuos_pad_log_vif10) >= 3)

cook_alt_log <- cooks.distance(modelo_alt_log)

dff_alt_log <- dffits(modelo_alt_log)

influentes_dff_alt_log <- which(
  abs(dff_alt_log) > limite_dff_alt
)

comparacao_diagnostico_log <- data.frame(
  Modelo = c(
    "VIF6_Original", "VIF6_Log",
    "VIF10_Original", "VIF10_Log"
  ),
  
  Outliers = c(
    length(outliers),
    length(outliers_log),
    length(outliers_alt),
    length(outliers_alt_log)
  ),
  
  Leverage = c(
    length(alavanca),
    length(alavanca),
    length(alavanca_alt),
    length(alavanca_alt)
  ),
  
  Cook_maximo = c(
    max(cook),
    max(cook_log),
    max(cook_alt),
    max(cook_alt_log)
  ),
  
  Cook_F = c(
    sum(cook > limite_cook),
    sum(cook_log > limite_cook),
    sum(cook_alt > limite_cook_alt),
    sum(cook_alt_log > limite_cook_alt)
  ),
  
  DFFITS = c(
    length(influentes_dff),
    length(influentes_dff_log),
    length(influentes_dff_alt),
    length(influentes_dff_alt_log)
  )
)

comparacao_diagnostico_log

# 14.6.2. Observacoes prioritarias

indices_investigar <- which(
  dados_modelo$id %in% ids_investigar
)

comparacao_influencia_log <- data.frame(
  ID = dados_modelo$id[indices_investigar],
  
  Residuo_VIF6 = residuos_padronizados[indices_investigar],
  Residuo_VIF6_Log = residuos_pad_log_vif6[indices_investigar],
  
  Residuo_VIF10 = residuos_padronizados_alt[indices_investigar],
  Residuo_VIF10_Log = residuos_pad_log_vif10[indices_investigar],
  
  Cook_VIF6 = cook[indices_investigar],
  Cook_VIF6_Log = cook_log[indices_investigar],
  
  Cook_VIF10 = cook_alt[indices_investigar],
  Cook_VIF10_Log = cook_alt_log[indices_investigar],
  
  DFFITS_VIF6 = dff[indices_investigar],
  DFFITS_VIF6_Log = dff_log[indices_investigar],
  
  DFFITS_VIF10 = dff_alt[indices_investigar],
  DFFITS_VIF10_Log = dff_alt_log[indices_investigar]
)

round(comparacao_influencia_log, 5)

# 14.7. Analise de sensibilidade dos modelos transformados

# 14.7.1. Estimacao dos modelos

# Familia VIF6

modelo_log_sem_ambos <- update(
  modelo_log, data = dados_sem_ambos
)

modelo_log_sem_loures <- update(
  modelo_log, data = dados_sem_loures
)

modelo_log_sem_todos <- update(
  modelo_log, data = dados_sem_todos
)

# Familia VIF10

modelo_alt_log_sem_ambos <- update(
  modelo_alt_log, data = dados_sem_ambos
)

modelo_alt_log_sem_loures <- update(
  modelo_alt_log, data = dados_sem_loures
)

modelo_alt_log_sem_todos <- update(
  modelo_alt_log, data = dados_sem_todos
)

# 14.7.2. Comparacao dos coeficientes

# Familia VIF6

cbind(
  Original = coef(modelo_log),
  Sem_ambos = coef(modelo_log_sem_ambos),
  Sem_loures = coef(modelo_log_sem_loures),
  Sem_todos = coef(modelo_log_sem_todos)
)

# Familia VIF10

cbind(
  Original = coef(modelo_alt_log),
  Sem_ambos = coef(modelo_alt_log_sem_ambos),
  Sem_loures = coef(modelo_alt_log_sem_loures),
  Sem_todos = coef(modelo_alt_log_sem_todos)
)

# 14.7.3. Comparacao global

modelos_sensibilidade_log <- list(
  VIF6_Log = modelo_log,
  VIF6_Sem_ambos = modelo_log_sem_ambos,
  VIF6_Sem_loures = modelo_log_sem_loures,
  VIF6_Sem_todos = modelo_log_sem_todos,
  
  VIF10_Log = modelo_alt_log,
  VIF10_Sem_ambos = modelo_alt_log_sem_ambos,
  VIF10_Sem_loures = modelo_alt_log_sem_loures,
  VIF10_Sem_todos = modelo_alt_log_sem_todos
)

resumos_sensibilidade_log <- lapply(
  modelos_sensibilidade_log, summary
)

testes_ncv_sensibilidade_log <- lapply(
  modelos_sensibilidade_log, ncvTest
)

residuos_sensibilidade_log <- lapply(
  modelos_sensibilidade_log, rstandard
)

testes_shapiro_sensibilidade_log <- lapply(
  residuos_sensibilidade_log, shapiro.test
)

cook_sensibilidade_log <- lapply(
  modelos_sensibilidade_log, cooks.distance
)

comparacao_sensibilidade_log <- data.frame(
  N = sapply(modelos_sensibilidade_log, nobs),
  
  R2_ajustado = sapply(
    resumos_sensibilidade_log, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_sensibilidade_log, "[[", "sigma"
  )^2,
  
  NCV_estatistica = sapply(
    testes_ncv_sensibilidade_log, "[[", "ChiSquare"
  ),
  
  NCV_p = sapply(
    testes_ncv_sensibilidade_log, "[[", "p"
  ),
  
  Shapiro_W = sapply(
    testes_shapiro_sensibilidade_log, "[[", "statistic"
  ),
  
  Shapiro_p = sapply(
    testes_shapiro_sensibilidade_log, "[[", "p.value"
  ),
  
  Cook_maximo = sapply(
    cook_sensibilidade_log, max
  )
)

signif(comparacao_sensibilidade_log, 6)

# 14.7.4. Significancia dos preditores

summary(modelo_log_sem_ambos)$coefficients
summary(modelo_log_sem_loures)$coefficients
summary(modelo_log_sem_todos)$coefficients

summary(modelo_alt_log_sem_ambos)$coefficients
summary(modelo_alt_log_sem_loures)$coefficients
summary(modelo_alt_log_sem_todos)$coefficients

# 14.8.1. Selecao dos modelos candidatos

# Modelos com a amostra completa

modelo_candidato <- modelo_log

modelo_candidato_alternativo <- modelo_alt_log


# Modelos com exclusao dos registos suspeitos

modelo_candidato_filtrado <- modelo_log_sem_todos

modelo_candidato_alternativo_filtrado <- modelo_alt_log_sem_todos


# Lista dos quatro modelos candidatos

modelos_candidatos <- list(
  VIF6_Completo = modelo_candidato,
  VIF10_Completo = modelo_candidato_alternativo,
  VIF6_Filtrado = modelo_candidato_filtrado,
  VIF10_Filtrado = modelo_candidato_alternativo_filtrado
)

sapply(modelos_candidatos, nobs)

# Foram selecionados quatro modelos candidatos,
# todos com a transformacao log(1 + demora_media).

# Duas especificacoes correspondem a familia VIF6
# e duas a familia VIF10.

# Para cada familia, considera-se um modelo com
# a amostra completa e outro com a exclusao
# de dez observacoes com suspeitas de problemas
# na qualidade dos dados.

# A selecao destas observacoes fundamenta-se
# na analise de outliers, leverage, influencia
# e na investigacao dos valores originais.

# A exclusao reduz substancialmente a influencia
# maxima, mas nao melhora todos os pressupostos
# e agrava alguns problemas de multicolinearidade.

# Como nao foi possivel confirmar os erros
# na fonte original, mantem-se ambas as amostras
# como alternativas para a analise.

# Os quatro modelos serao avaliados na etapa
# de validacao.


# 15. VALIDACAO DOS MODELOS

# 15.1. Abordagem do conjunto de validacao

# 15.1.1. Divisao da amostra

set.seed(1)

dim(dados_modelo)

train <- sample(
  nrow(dados_modelo),
  round(0.7*nrow(dados_modelo))
)

length(train)

nrow(dados_modelo[-train, ])

# Indices de treino dos modelos filtrados

train_filtrado <- train[
  !dados_modelo$id[train] %in% ids_excluir
]

length(train_filtrado)

# Registos removidos do treino

dados_modelo$id[setdiff(train, train_filtrado)]

# 15.1.2. Estimacao dos modelos

# VIF6 Completo

modelo_70_vif6 <- lm(
  formula(modelo_candidato),
  data = dados_modelo,
  subset = train
)

# VIF10 Completo

modelo_70_vif10 <- lm(
  formula(modelo_candidato_alternativo),
  data = dados_modelo,
  subset = train
)

# VIF6 Filtrado

modelo_70_vif6_filtrado <- lm(
  formula(modelo_candidato_filtrado),
  data = dados_modelo,
  subset = train_filtrado
)

# VIF10 Filtrado

modelo_70_vif10_filtrado <- lm(
  formula(modelo_candidato_alternativo_filtrado),
  data = dados_modelo,
  subset = train_filtrado
)

# 15.1.3. Calculo do EQM

# Variavel resposta transformada

Y_log <- log(1 + dados_modelo$demora_media)

# VIF6 Completo

eqm_70_vif6 <- mean(
  (Y_log - predict(modelo_70_vif6, dados_modelo))[-train]^2
)

# VIF10 Completo

eqm_70_vif10 <- mean(
  (Y_log - predict(modelo_70_vif10, dados_modelo))[-train]^2
)

# VIF6 Filtrado

eqm_70_vif6_filtrado <- mean(
  (Y_log - predict(modelo_70_vif6_filtrado, dados_modelo))[-train]^2
)

# VIF10 Filtrado

eqm_70_vif10_filtrado <- mean(
  (Y_log - predict(modelo_70_vif10_filtrado, dados_modelo))[-train]^2
)

# 15.1.4. Comparacao dos modelos

comparacao_validacao_70 <- data.frame(
  Modelo = c(
    "VIF6_Completo",
    "VIF10_Completo",
    "VIF6_Filtrado",
    "VIF10_Filtrado"
  ),
  
  EQM = c(
    eqm_70_vif6,
    eqm_70_vif10,
    eqm_70_vif6_filtrado,
    eqm_70_vif10_filtrado
  )
)

comparacao_validacao_70

# 15.1.5. Conclusao da validacao aleatoria

# A familia VIF6 apresenta menor EQM
# relativamente a familia VIF10.

# A filtragem dos registos suspeitos nao
# melhora a capacidade preditiva nesta divisao.

# As duas observacoes mais influentes ficaram
# no conjunto de validacao comum aos modelos.

# As diferencas entre os modelos completos
# e filtrados sao reduzidas.

# Optou-se por manter os quatro candidatos
# para as restantes abordagens de validacao.

# 15.2. Validacao cruzada - 5-fold

# 15.2.1. Preparacao dos modelos

dados_cv <- dados_modelo

dados_cv$peso <- ifelse(
  dados_cv$id %in% ids_excluir, 0, 1
)

table(dados_cv$peso)

# VIF6 Completo

modelo_cv_vif6 <- glm(
  formula(modelo_candidato),
  data = dados_cv
)

# VIF10 Completo

modelo_cv_vif10 <- glm(
  formula(modelo_candidato_alternativo),
  data = dados_cv
)

# VIF6 Filtrado

modelo_cv_vif6_filtrado <- glm(
  formula(modelo_candidato_filtrado),
  data = dados_cv,
  weights = peso
)

# VIF10 Filtrado

modelo_cv_vif10_filtrado <- glm(
  formula(modelo_candidato_alternativo_filtrado),
  data = dados_cv,
  weights = peso
)

# 15.2.2. Validacao cruzada

# VIF6 Completo

set.seed(1)

cv5_vif6 <- cv.glm(
  dados_cv, modelo_cv_vif6, K = 5
)

cv5_vif6$delta


# VIF10 Completo

set.seed(1)

cv5_vif10 <- cv.glm(
  dados_cv, modelo_cv_vif10, K = 5
)

cv5_vif10$delta


# VIF6 Filtrado

set.seed(1)

cv5_vif6_filtrado <- cv.glm(
  dados_cv, modelo_cv_vif6_filtrado, K = 5
)

cv5_vif6_filtrado$delta


# VIF10 Filtrado

set.seed(1)

cv5_vif10_filtrado <- cv.glm(
  dados_cv, modelo_cv_vif10_filtrado, K = 5
)

cv5_vif10_filtrado$delta

# 15.2.3. Comparacao dos modelos

comparacao_cv5 <- data.frame(
  Modelo = c(
    "VIF6_Completo",
    "VIF10_Completo",
    "VIF6_Filtrado",
    "VIF10_Filtrado"
  ),
  
  EQM = c(
    cv5_vif6$delta[1],
    cv5_vif10$delta[1],
    cv5_vif6_filtrado$delta[1],
    cv5_vif10_filtrado$delta[1]
  ),
  
  EQM_corrigido = c(
    cv5_vif6$delta[2],
    cv5_vif10$delta[2],
    cv5_vif6_filtrado$delta[2],
    cv5_vif10_filtrado$delta[2]
  )
)

comparacao_cv5

# 15.2.4. Comparacao das abordagens

comparacao_validacao <- data.frame(
  Modelo = comparacao_validacao_70$Modelo,
  
  EQM_70_30 = comparacao_validacao_70$EQM,
  
  EQM_CV5 = comparacao_cv5$EQM
)

comparacao_validacao

# 15.2.5. Conclusao da validacao cruzada 5-fold

# A familia VIF6 apresenta menor EQM
# relativamente a familia VIF10.

# A filtragem dos registos suspeitos provoca
# um ligeiro aumento do EQM em ambas as familias.

# As diferencas entre os modelos completos
# e filtrados continuam a ser reduzidas.

# A ordenacao dos modelos e consistente
# com a obtida na validacao aleatoria 70/30.

# Mantem-se os quatro modelos candidatos.

# 15.3. Validacao cruzada - 10-fold

# 15.3.1. Validacao cruzada

# VIF6 Completo

set.seed(1)

cv10_vif6 <- cv.glm(
  dados_cv, modelo_cv_vif6, K = 10
)

cv10_vif6$delta


# VIF10 Completo

set.seed(1)

cv10_vif10 <- cv.glm(
  dados_cv, modelo_cv_vif10, K = 10
)

cv10_vif10$delta


# VIF6 Filtrado

set.seed(1)

cv10_vif6_filtrado <- cv.glm(
  dados_cv, modelo_cv_vif6_filtrado, K = 10
)

cv10_vif6_filtrado$delta


# VIF10 Filtrado

set.seed(1)

cv10_vif10_filtrado <- cv.glm(
  dados_cv, modelo_cv_vif10_filtrado, K = 10
)

cv10_vif10_filtrado$delta

# 15.3.2. Comparacao dos modelos

comparacao_cv10 <- data.frame(
  Modelo = c(
    "VIF6_Completo",
    "VIF10_Completo",
    "VIF6_Filtrado",
    "VIF10_Filtrado"
  ),
  
  EQM = c(
    cv10_vif6$delta[1],
    cv10_vif10$delta[1],
    cv10_vif6_filtrado$delta[1],
    cv10_vif10_filtrado$delta[1]
  ),
  
  EQM_corrigido = c(
    cv10_vif6$delta[2],
    cv10_vif10$delta[2],
    cv10_vif6_filtrado$delta[2],
    cv10_vif10_filtrado$delta[2]
  )
)

comparacao_cv10

# 15.3.3. Comparacao global

comparacao_validacao$EQM_CV10 <- comparacao_cv10$EQM

comparacao_validacao

# 15.3.4. Conclusao das validacoes internas

# A ordenacao dos quatro modelos manteve-se
# identica nos tres metodos de validacao.

# A familia VIF6 apresenta menor EQM
# relativamente a familia VIF10.

# A filtragem dos registos suspeitos nao
# melhora a capacidade preditiva, mas tambem
# nao provoca perdas expressivas.

# As validacoes internas favorecem o VIF6
# completo quanto a capacidade preditiva.

# Mantem-se os quatro candidatos para
# a validacao temporal com os dados de 2023.

# 15.4. Validacao temporal - 2023

# 15.4.1. Preparacao da amostra

dim(dados_teste)

table(dados_teste$ano)

# Variaveis necessarias para os quatro modelos

vars_validacao <- union(
  all.vars(formula(modelo_candidato)),
  all.vars(formula(modelo_candidato_alternativo))
)

vars_validacao

# Valores omissos

colSums(is.na(dados_teste[, vars_validacao]))

# Selecionar observacoes completas

dados_validacao_2023 <- dados_teste[
  complete.cases(dados_teste[, vars_validacao]),
]

# Dimensao da amostra de validacao

nrow(dados_teste)

nrow(dados_validacao_2023)

# 15.4.2. Previsoes na escala logaritmica

# VIF6 Completo

previsao_2023_vif6 <- predict(
  modelo_candidato,
  newdata = dados_validacao_2023
)

# VIF10 Completo

previsao_2023_vif10 <- predict(
  modelo_candidato_alternativo,
  newdata = dados_validacao_2023
)

# VIF6 Filtrado

previsao_2023_vif6_filtrado <- predict(
  modelo_candidato_filtrado,
  newdata = dados_validacao_2023
)

# VIF10 Filtrado

previsao_2023_vif10_filtrado <- predict(
  modelo_candidato_alternativo_filtrado,
  newdata = dados_validacao_2023
)

# 15.4.3. Calculo do EQM

Y_log_2023 <- log(
  1 + dados_validacao_2023$demora_media
)

eqm_2023_vif6 <- mean(
  (Y_log_2023 - previsao_2023_vif6)^2
)

eqm_2023_vif10 <- mean(
  (Y_log_2023 - previsao_2023_vif10)^2
)

eqm_2023_vif6_filtrado <- mean(
  (Y_log_2023 - previsao_2023_vif6_filtrado)^2
)

eqm_2023_vif10_filtrado <- mean(
  (Y_log_2023 - previsao_2023_vif10_filtrado)^2
)

# 15.4.4. Comparacao global

comparacao_validacao$EQM_2023 <- c(
  eqm_2023_vif6,
  eqm_2023_vif10,
  eqm_2023_vif6_filtrado,
  eqm_2023_vif10_filtrado
)

comparacao_validacao

# 15.4.5. Valores observados vs. previstos

par(mfrow = c(2, 2))

limites_2023 <- range(
  Y_log_2023,
  previsao_2023_vif6,
  previsao_2023_vif10,
  previsao_2023_vif6_filtrado,
  previsao_2023_vif10_filtrado
)

plot(Y_log_2023, previsao_2023_vif6,
     main = "VIF6 Completo",
     xlab = "Valores observados",
     ylab = "Valores previstos",
     xlim = limites_2023,
     ylim = limites_2023,
     pch = 19, col = cor_pontos)

abline(a = 0, b = 1, col = "red")

plot(Y_log_2023, previsao_2023_vif10,
     main = "VIF10 Completo",
     xlab = "Valores observados",
     ylab = "Valores previstos",
     xlim = limites_2023,
     ylim = limites_2023,
     pch = 19, col = cor_pontos)

abline(a = 0, b = 1, col = "red")

plot(Y_log_2023, previsao_2023_vif6_filtrado,
     main = "VIF6 Filtrado",
     xlab = "Valores observados",
     ylab = "Valores previstos",
     xlim = limites_2023,
     ylim = limites_2023,
     pch = 19, col = cor_pontos)

abline(a = 0, b = 1, col = "red")

plot(Y_log_2023, previsao_2023_vif10_filtrado,
     main = "VIF10 Filtrado",
     xlab = "Valores observados",
     ylab = "Valores previstos",
     xlim = limites_2023,
     ylim = limites_2023,
     pch = 19, col = cor_pontos)

abline(a = 0, b = 1, col = "red")

par(mfrow = c(1, 1))

# 15.4.7. Retransformacao das previsoes

# Z = log(1 + Y)
# Y = exp(Z) - 1

# VIF6 Completo

previsao_original_vif6 <-
  exp(previsao_2023_vif6) - 1

# VIF10 Completo

previsao_original_vif10 <-
  exp(previsao_2023_vif10) - 1

# VIF6 Filtrado

previsao_original_vif6_filtrado <-
  exp(previsao_2023_vif6_filtrado) - 1

# VIF10 Filtrado

previsao_original_vif10_filtrado <-
  exp(previsao_2023_vif10_filtrado) - 1

# 15.4.8. Erros na escala original

Y_2023 <- dados_validacao_2023$demora_media

eqm_original_vif6 <- mean(
  (Y_2023 - previsao_original_vif6)^2
)

eqm_original_vif10 <- mean(
  (Y_2023 - previsao_original_vif10)^2
)

eqm_original_vif6_filtrado <- mean(
  (Y_2023 - previsao_original_vif6_filtrado)^2
)

eqm_original_vif10_filtrado <- mean(
  (Y_2023 - previsao_original_vif10_filtrado)^2
)

comparacao_original_2023 <- data.frame(
  Modelo = comparacao_validacao$Modelo,
  
  EQM = c(
    eqm_original_vif6,
    eqm_original_vif10,
    eqm_original_vif6_filtrado,
    eqm_original_vif10_filtrado
  )
)

comparacao_original_2023$REQM <-
  sqrt(comparacao_original_2023$EQM)

comparacao_original_2023

# 15.4.9. Previsao de referencia

media_treino <- mean(dados_modelo$demora_media)

eqm_referencia <- mean(
  (Y_2023 - media_treino)^2
)

eqm_referencia

sqrt(eqm_referencia)

# Melhoria percentual face a referencia

comparacao_original_2023$Melhoria_EQM <-
  (1 - comparacao_original_2023$EQM /
     eqm_referencia) * 100

comparacao_original_2023

# 15.5. Sintese da capacidade preditiva

# 15.5.1. Comparacao global

comparacao_validacao_final <- data.frame(
  comparacao_validacao,
  
  EQM_2023_original =
    comparacao_original_2023$EQM,
  
  REQM_2023_original =
    comparacao_original_2023$REQM,
  
  Melhoria_EQM =
    comparacao_original_2023$Melhoria_EQM
)

comparacao_validacao_final

# 15.5.2. Comparacao grafica

barplot(
  as.matrix(comparacao_validacao[, -1]),
  beside = TRUE,
  names.arg = c("70/30", "5-fold", "10-fold", "2023"),
  col = c("steelblue", "darkseagreen3",
          "lightblue", "darkseagreen4"),
  main = "Comparacao da capacidade preditiva",
  ylab = "EQM",
  ylim = c(0, 0.03),
  legend.text = comparacao_validacao$Modelo,
  args.legend = list(
    x = "topright",
    cex = 0.8,
    bty = "n"
  )
)

# 15.5.3. Conclusao da validacao dos modelos

# A ordenacao dos quatro modelos manteve-se
# identica nos quatro metodos de validacao.

# A familia VIF6 apresenta sistematicamente
# menor erro de previsao que a familia VIF10.

# A filtragem dos registos suspeitos nao
# melhora a capacidade preditiva, embora
# as diferencas sejam reduzidas.

# Na validacao temporal, foram utilizadas
# 410 das 527 observacoes disponiveis em 2023.

# Na escala original da resposta, todos os
# modelos apresentam uma reducao do EQM
# superior a 30% face ao modelo de referencia.

# O VIF6 completo apresenta a maior reducao
# do EQM, correspondente a 35.09%.

# Os modelos apresentam dificuldades na
# previsao dos valores extremos da resposta.

# As validacoes internas apresentam limitacoes
# devido a selecao previa dos modelos e a
# existencia de observacoes repetidas por hospital.

# A retransformacao foi realizada sem correcao
# do vies associado a transformacao logaritmica.

# A validacao temporal utiliza os valores
# observados dos preditores em 2023, tratando-se
# de uma avaliacao preditiva condicional.

# Os resultados favorecem o VIF6 completo
# relativamente a capacidade preditiva.


# 16. SELECAO E INTERPRETACAO DO MODELO FINAL

# 16.1. Comparacao global dos candidatos

resumos_candidatos <- lapply(
  modelos_candidatos, summary
)

vif_candidatos <- lapply(
  modelos_candidatos, vif
)

ncv_candidatos <- lapply(
  modelos_candidatos, ncvTest
)

shapiro_candidatos <- lapply(
  lapply(modelos_candidatos, rstandard),
  shapiro.test
)

cook_candidatos <- lapply(
  modelos_candidatos, cooks.distance
)

comparacao_final <- data.frame(
  N = sapply(modelos_candidatos, nobs),
  
  Preditores =
    sapply(modelos_candidatos, nobs) -
    sapply(modelos_candidatos, df.residual) - 1,
  
  R2_ajustado = sapply(
    resumos_candidatos, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_candidatos, "[[", "sigma"
  )^2,
  
  VIF_maximo = sapply(vif_candidatos, max),
  
  NCV_p = sapply(ncv_candidatos, "[[", "p"),
  
  Shapiro_W = sapply(
    shapiro_candidatos, "[[", "statistic"
  ),
  
  Cook_maximo = sapply(cook_candidatos, max),
  
  EQM_70_30 = comparacao_validacao$EQM_70_30,
  
  EQM_CV5 = comparacao_validacao$EQM_CV5,
  
  EQM_CV10 = comparacao_validacao$EQM_CV10,
  
  EQM_2023 = comparacao_validacao$EQM_2023,
  
  EQM_2023_original =
    comparacao_original_2023$EQM,
  
  REQM_2023_original =
    comparacao_original_2023$REQM
)

signif(comparacao_final, 6)

# 16.2. Selecao do modelo final

modelo_final <- modelo_candidato_alternativo_filtrado
modelo_final_sensibilidade <- modelo_candidato_alternativo

# 16.3. Caracterizacao do modelo final

formula(modelo_final)

summary(modelo_final)

anova(modelo_final)

coef(modelo_final)

confint(modelo_final)

AIC(modelo_final)

BIC(modelo_final)

sort(vif(modelo_final), decreasing = TRUE)

nobs(modelo_final)

# 16.4. Interpretacao dos coeficientes

coeficientes_final <- coef(modelo_final)[-1]

interpretacao_coeficientes <- data.frame(
  Coeficiente = coeficientes_final,
  
  Efeito_multiplicativo =
    exp(coeficientes_final),
  
  Variacao_percentual =
    (exp(coeficientes_final) - 1) * 100
)

signif(interpretacao_coeficientes, 6)

# 16.5. Interpretacao substantiva dos preditores

# 16.5.1. Incrementos considerados

incrementos <- c(
  cirurgias_ambulatorio = 100,
  medicos_internos = 10,
  tss = 10,
  at = 10,
  outros = 10,
  camas_cirurgicas = 10,
  camas_medicas = 10,
  doentes_saidos_cirurgica = 100,
  doentes_saidos_outras = 100,
  dias_internamento_medica = 100,
  dias_internamento_outras = 100,
  ano = 1
)

interpretacao_final <- data.frame(
  Coeficiente = coeficientes_final,
  
  Incremento =
    incrementos[names(coeficientes_final)],
  
  Variacao_percentual =
    (exp(coeficientes_final *
           incrementos[names(coeficientes_final)]) - 1) * 100
)

signif(interpretacao_final, 6)

# 16.6. Comparacao com o modelo de sensibilidade

# 16.6.1. Estabilidade dos coeficientes

coef_sensibilidade <-
  coef(modelo_final_sensibilidade)[-1]

comparacao_coef_final <- data.frame(
  Filtrado = coeficientes_final,
  
  Completo = coef_sensibilidade,
  
  Variacao_magnitude =
    (abs(coef_sensibilidade) /
       abs(coeficientes_final) - 1) * 100,
  
  Mesmo_sinal =
    sign(coeficientes_final) ==
    sign(coef_sensibilidade)
)

# A variacao da magnitude e calculada tomando
# o modelo filtrado como referencia.

comparacao_coef_final


# 16.6.2. Estabilidade da significancia estatistica

comparacao_significancia_final <- data.frame(
  Valor_p_filtrado =
    summary(modelo_final)$coefficients[-1, 4],
  
  Valor_p_completo =
    summary(modelo_final_sensibilidade)$coefficients[-1, 4]
)

comparacao_significancia_final$Significativo_filtrado <-
  comparacao_significancia_final$Valor_p_filtrado < 0.05

comparacao_significancia_final$Significativo_completo <-
  comparacao_significancia_final$Valor_p_completo < 0.05

comparacao_significancia_final

# 16.7. CONCLUSAO GERAL

# O presente estudo teve como objetivo identificar
# os fatores associados a variabilidade da demora
# media antes da cirurgia, considerando os dados
# hospitalares na granularidade Hospital-Mes.

# Ao longo do procedimento de modelacao, foram
# avaliadas diferentes especificacoes de modelos
# de regressao linear simples e multipla.

# A selecao dos preditores considerou a qualidade
# do ajustamento, a significancia estatistica,
# a multicolinearidade e a parcimonia dos modelos.

# Foram ainda avaliadas variaveis contextuais,
# interacoes entre preditores e a influencia
# do periodo pandemico.

# A analise dos pressupostos revelou limitacoes
# que motivaram a transformacao logaritmica
# da variavel resposta, log(1 + demora_media).

# Esta transformacao permitiu melhorar os
# diagnosticos dos residuos, embora nao tenha
# resolvido integralmente as violacoes
# dos pressupostos.

# A identificacao de outliers, observacoes
# com elevado leverage e observacoes influentes
# motivou uma investigacao da qualidade
# dos registos originais.

# Foram identificados dez registos com indicios
# de inconsistencias, cuja exclusao foi avaliada
# atraves de uma analise de sensibilidade.

# A exclusao destes registos representa uma
# decisao metodologica fundamentada nos indicios
# encontrados, e nao na confirmacao definitiva
# da existencia de erros nos dados.

# Foram comparados quatro modelos candidatos,
# considerando duas especificacoes de preditores
# e duas alternativas de tratamento dos dados.

# A capacidade preditiva foi avaliada atraves
# da divisao aleatoria 70/30, da validacao
# cruzada 5-fold e 10-fold e da validacao
# temporal com os dados de 2023.

# Embora o VIF6 Completo tenha apresentado
# a melhor capacidade preditiva, optou-se
# pela familia VIF10, privilegiando a parcimonia,
# a reducao da multicolinearidade e a
# interpretabilidade dos coeficientes.

# Dentro da familia VIF10, selecionou-se
# o modelo VIF10 Filtrado como modelo final,
# privilegiando a qualidade dos dados e a
# reducao da influencia dos registos suspeitos.

# A filtragem permitiu reduzir a distancia
# de Cook maxima de 0.91219 para 0.06147,
# correspondendo a uma reducao de aproximadamente
# 93.26% da influencia individual maxima
# medida por este indicador.

# Em contrapartida, verificou-se um agravamento
# da multicolinearidade relativamente ao
# VIF10 Completo, passando o VIF maximo
# de 15.96 para 21.74.

# O modelo final possui 3353 observacoes
# e 12 preditores, apresentando um R2 de
# 41.64% e um R2 ajustado de 41.43%,
# na escala transformada da resposta.

# Todos os preditores apresentam significancia
# estatistica individual convencional ao
# nivel de significancia de 5%, embora
# a validade da inferencia esteja condicionada
# pelas violacoes dos pressupostos.

# Na validacao temporal, foram utilizadas
# 410 das 527 observacoes disponiveis em 2023.

# Na escala original da resposta, o modelo
# apresentou um EQM de 0.090320 e um
# REQM de aproximadamente 0.3005 dias.

# O EQM foi aproximadamente 30.52% inferior
# ao da previsao de referencia, baseada
# na media observada na amostra de treino.

# A filtragem provocou um aumento de apenas
# 0.64% no EQM de 2023, relativamente
# ao VIF10 Completo, representando uma
# perda reduzida de capacidade preditiva.

# O VIF10 Completo foi mantido como modelo
# complementar de sensibilidade, permitindo
# avaliar o impacto da exclusao dos
# registos suspeitos nas conclusoes.

# A analise de sensibilidade demonstrou
# estabilidade dos sinais e da significancia
# estatistica convencional dos 12 preditores.

# Contudo, foram identificadas alteracoes
# relevantes na magnitude de alguns coeficientes,
# particularmente nas camas medicas, nos
# dias de internamento medico e nos
# doentes saidos de outras especialidades.

# Os resultados evidenciam associacoes entre
# a demora media antes da cirurgia e fatores
# relacionados com a atividade cirurgica,
# os recursos humanos, a capacidade hospitalar,
# a atividade de internamento e a evolucao temporal.

# Persistem limitacoes relacionadas com a
# heterocedasticidade, a normalidade dos residuos,
# a multicolinearidade, a qualidade dos dados
# e a possivel dependencia entre observacoes
# pertencentes ao mesmo hospital.

# A interpretacao dos coeficientes deve ainda
# considerar a transformacao da resposta,
# uma vez que as variacoes percentuais estimadas
# se referem a media geometrica condicional
# de 1 + demora_media.

# As validacoes internas podem apresentar
# algum otimismo devido a selecao previa
# das especificacoes e a estrutura dos dados.

# A validacao temporal representa uma avaliacao
# preditiva condicionada ao conhecimento dos
# preditores observados em 2023, tendo os seus
# resultados sido considerados na escolha final.

# Em conclusao, o modelo VIF10 Filtrado
# representa um compromisso entre a capacidade
# explicativa, a capacidade preditiva,
# a parcimonia, a interpretabilidade e
# a qualidade dos dados utilizados.