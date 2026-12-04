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