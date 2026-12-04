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