# Dataset: Regiao-Mes

# CSV ja filtrado em Python (>=25% de omissos); preservar calendario e excluir apenas Y invalido.

# Componentes de Y nao sao preditores; 2023 nao e teste independente.

# 1. PREPARACAO DOS DADOS

# 1.1. Importacao e inspecao inicial

caminho_csv <- "regiao_mes_limpin.csv"

if (!file.exists(caminho_csv)) stop("CSV nao encontrado. Altere caminho_csv na secao 1.1.")

dados_originais <- read.csv(caminho_csv, stringsAsFactors = FALSE, check.names = FALSE)

print(dim(dados_originais))

print(names(dados_originais))

str(dados_originais)

print(summary(dados_originais))

# 1.2. Integridade dos dados

omissos <- is.na(dados_originais)

print(data.frame(N = colSums(omissos), Percentagem = round(colMeans(omissos) * 100, 2)))

print(c(Total = sum(omissos), Percentagem = mean(omissos) * 100))

print(sum(duplicated(dados_originais)))

# 1.3. Preparacao e classificacao das variaveis

dados <- dados_originais

var_resposta <- "demora_media_antes_da_cirurgia"

vars_componentes <- c(
  "no_de_dias_ate_cirurgia_em_episodios_de_gdh_cirurgicos_programados",
  "no_de_episodios_em_gdh_cirurgicos_de_internamento_programados_com_exclusoes"
)

necessarias <- c("regiao", "ano", "mes", var_resposta, vars_componentes)

stopifnot(all(necessarias %in% names(dados)))

dados$id <- seq_len(nrow(dados))

dados$ano_num <- as.numeric(as.character(dados$ano))

dados$mes_num <- as.numeric(as.character(dados$mes))

dados$Y <- dados[[var_resposta]]

stopifnot(is.numeric(dados$Y), !anyNA(dados$regiao), !anyNA(dados$ano_num),
          !anyNA(dados$mes_num), all(dados$ano_num %in% 2015:2023),
          all(dados$mes_num %in% 1:12))

dados$regiao <- relevel(
  factor(dados$regiao),
  ref = "Região de Saúde do Alentejo"
)

dados$mes_fator <- factor(dados$mes_num, levels = 1:12)

dados$trimestre_fator <- factor(ceiling(dados$mes_num/3), levels = 1:4)

dados$tempo_num <- (dados$ano_num - 2015)*12 + dados$mes_num - 1

dados$data_ref <- as.Date(sprintf("%04d-%02d-01", dados$ano_num, dados$mes_num))

dados$covid <- as.integer(dados$ano_num %in% c(2020, 2021))

dados$pos2021 <- as.integer(dados$ano_num >= 2021)

vars_contextuais <- c("regiao", "tempo_num", "mes_fator", "trimestre_fator", "covid", "pos2021")

variaveis_cobertura <- grep("^n_hospitais_", names(dados), value = TRUE)

vars_identificadores <- intersect(c("id", "tempo", "data", "data_ref", "ano", "mes", "trimestre"),
  names(dados))

print(variaveis_cobertura)

# 1.4. Cobertura regional e temporal

chave <- c("regiao", "ano_num", "mes_num")

duplicados_chave <- duplicated(dados[, chave])

print(sum(duplicados_chave))

print(dados[duplicados_chave, chave])

print(table(dados$regiao))

print(table(dados$ano_num))

print(table(dados$mes_num))

print(table(dados$regiao, dados$ano_num))

print(table(dados$ano_num, dados$mes_num))

combinacoes_esperadas <- expand.grid(regiao = levels(dados$regiao),
  ano_num = 2015:2023,
  mes_num = 1:12,
  stringsAsFactors = FALSE)

chave_texto <- function(d) paste(d$regiao, d$ano_num, d$mes_num, sep = "|")

meses_em_falta <- combinacoes_esperadas[!chave_texto(combinacoes_esperadas) %in% chave_texto(dados), ]

print(meses_em_falta)

print(nrow(meses_em_falta))

if (any(duplicados_chave)) stop("Investigar duplicados Regiao-Mes antes de continuar.")

if (nlevels(dados$regiao) != 5 || nrow(meses_em_falta) > 0) stop("Cobertura regional/temporal diferente da esperada.")

# 1.5. Validacao da variavel resposta

numerador <- dados[[vars_componentes[1]]]

denominador <- dados[[vars_componentes[2]]]

stopifnot(is.numeric(numerador), is.numeric(denominador))

validos_calculo <- is.finite(numerador) & is.finite(denominador) & numerador >= 0 & denominador > 0

Y_calculado <- rep(NA_real_, nrow(dados))

Y_calculado[validos_calculo] <- numerador[validos_calculo]/denominador[validos_calculo]

print(all.equal(dados$Y, Y_calculado))

diferenca <- dados$Y - Y_calculado

print(summary(diferenca))

print(max(abs(diferenca), na.rm = TRUE))

print(which(abs(diferenca) > 1e-6))

print(which(is.na(dados$Y) != is.na(Y_calculado)))

print(c(Omissos = sum(is.na(dados$Y)),
  Negativos = sum(dados$Y < 0, na.rm = TRUE),
  Infinitos = sum(is.infinite(dados$Y)),
  Zeros = sum(dados$Y == 0, na.rm = TRUE)))

validos_y <- is.finite(dados$Y) & dados$Y >= 0 & validos_calculo

dados_invalidos <- dados[!validos_y, ]

print(dados_invalidos[, c(chave, "Y", vars_componentes)])

print(table(dados$regiao, is.na(dados$Y)))

print(table(dados$ano_num, is.na(dados$Y)))

if (any(is.finite(diferenca) & abs(diferenca) > 1e-6) ||
    any(is.na(dados$Y) != is.na(Y_calculado)))

  stop("Investigar divergencias no calculo de Y e nos omissos.")

if (any(dados$Y == 0, na.rm = TRUE)) stop("Y igual a zero: rever transformacao logaritmica.")

if (any(!is.na(dados$Y) & !validos_y)) stop("Resposta observada invalida: investigar antes de excluir.")

# 2. CONSTRUCAO DA AMOSTRA DE MODELACAO

ids_validos <- dados$id[validos_y]

dados <- dados[order(dados$regiao, dados$tempo_num), ]

rownames(dados) <- as.character(dados$id)

base <- dados[dados$id %in% ids_validos, , drop = FALSE]

treino <- base[base$ano_num <= 2022, , drop = FALSE]

teste <- base[base$ano_num == 2023, , drop = FALSE]

print(c(Base = nrow(base), Treino = nrow(treino), Validacao = nrow(teste)))

print(table(treino$ano_num))

print(table(teste$ano_num))

print(table(treino$regiao))

print(table(teste$regiao))

if (!identical(c(nrow(base), nrow(treino), nrow(teste)),
  c(537L, 478L, 59L))) stop("Amostras diferentes das anteriores: investigar antes de comparar resultados.")
