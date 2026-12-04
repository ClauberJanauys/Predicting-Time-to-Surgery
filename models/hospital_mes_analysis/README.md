# Hospital–Mês | Modelos Lineares e Aplicações

Análise integrante do projeto **Predicting-Time-to-Surgery**. O objetivo é identificar fatores associados à demora média antes da cirurgia e avaliar a capacidade preditiva de modelos de regressão linear, utilizando dados hospitalares mensais do SNS entre 2015 e 2023.

## 1. Dados e amostras

- **Unidade de observação:** hospital–mês.
- **Dados de entrada:** [`hospital_mes.csv`](../../data/analise/hospital_mes/hospital_mes.csv).
- **Variável resposta:** `demora_media`, calculada pelo quociente entre os dias até à cirurgia e o número de episódios cirúrgicos programados de internamento considerados no indicador.
- **Preditores:** atividade cirúrgica, recursos humanos, capacidade hospitalar, atividade de internamento e variáveis contextuais e temporais.

| Amostra | Observações | Período |
|---|---:|---|
| Dados originais (41 colunas) | 5281 | 2015–2023 |
| Observações com resposta válida | 4745 | 2015–2023 |
| Treino | 4218 | 2015–2022 |
| Validação temporal | 527 | 2023 |
| Amostra comum de casos completos | 3363 | 2015–2022 |
| Amostra filtrada | 3353 | 2015–2022 |
| Casos completos para validação temporal | 410 | 2023 |

Foram excluídas da lista de preditores as variáveis com elevada proporção de valores omissos e `cirurgias_programadas`, devido à sua redundância matemática com `cirurgias_convencionais` e `cirurgias_ambulatorio`. A lista inicial de modelação contém 21 preditores quantitativos, além das variáveis contextuais candidatas. Os registos sem resposta válida são excluídos; os modelos iniciais são comparados na mesma amostra de casos completos.

## 2. Estrutura dos ficheiros

```text
Predicting-Time-to-Surgery/
├── data/analise/hospital_mes/
│   └── hospital_mes.csv
└── models/
    ├── hospital_mes_model.R
    └── hospital_mes_analysis/
        ├── 01_data_preparation.R
        ├── 02_exploratory_analysis.R
        ├── 03_initial_regression_models.R
        ├── 04_multicollinearity_selection.R
        ├── 05_contextual_variables_interactions.R
        ├── 06_model_assumptions.R
        ├── 07_influential_observations.R
        ├── 08_data_quality_sensitivity.R
        ├── 09_response_transformation.R
        ├── 10_predictive_validation.R
        ├── 11_final_model.R
        └── README.md
```

| Ficheiro | Etapas do código original | Conteúdo |
|---|---|---|
| [01_data_preparation.R](01_data_preparation.R) | 1–2.4 | Importação, integridade, preparação dos dados e divisão temporal. |
| [02_exploratory_analysis.R](02_exploratory_analysis.R) | 3 e 2.5 | Estatística descritiva, gráficos, correlações e amostra de casos completos. |
| [03_initial_regression_models.R](03_initial_regression_models.R) | 4 | Regressão linear simples e múltipla inicial. |
| [04_multicollinearity_selection.R](04_multicollinearity_selection.R) | 5–6 | VIF, remoção progressiva de preditores e métodos de seleção. |
| [05_contextual_variables_interactions.R](05_contextual_variables_interactions.R) | 7–9 | Variáveis qualitativas e temporais; avaliação de interações. |
| [06_model_assumptions.R](06_model_assumptions.R) | 10 | Análise dos resíduos e avaliação dos pressupostos. |
| [07_influential_observations.R](07_influential_observations.R) | 11–13 | Outliers, período pandémico, leverage, distância de Cook e DFFITS. |
| [08_data_quality_sensitivity.R](08_data_quality_sensitivity.R) | 14.1–14.4 | Investigação de registos suspeitos e análise de sensibilidade. |
| [09_response_transformation.R](09_response_transformation.R) | 14.5–14.8 | Transformação da resposta, novos diagnósticos e definição de candidatos. |
| [10_predictive_validation.R](10_predictive_validation.R) | 15 | Validação 70/30, cruzada e temporal. |
| [11_final_model.R](11_final_model.R) | 16 | Seleção, caracterização e interpretação do modelo final. |

O script principal [`hospital_mes_model.R`](../hospital_mes_model.R) executa os 11 módulos sequencialmente através de `source()`. Os módulos partilham os objetos da sessão R e não são independentes. A secção 2.5 permanece depois da secção 3 para preservar a ordem de execução original.

## 3. Requisitos e execução

É recomendado utilizar R e RStudio, uma vez que a análise inclui gráficos e chamadas a `View()`. São utilizados R base e os packages `car`, `lmtest` e `boot`.

Caso ainda não estejam instalados, executar uma única vez:

```r
install.packages(c("car", "lmtest", "boot"))
```

Abrir o projeto RStudio (`.Rproj`) situado na raiz do repositório. Caso não exista, criá-lo através de **File > New Project > Existing Directory**, selecionando a raiz de `Predicting-Time-to-Surgery`. Não é necessário alterar manualmente o diretório de trabalho nem usar caminhos absolutos.

Guardar os ficheiros, reiniciar a sessão R (**Session > Restart R**) e confirmar:

```r
getwd()
file.exists("data/analise/hospital_mes/hospital_mes.csv")
file.exists("models/hospital_mes_model.R")
```

As duas chamadas a `file.exists()` devem devolver `TRUE`. Para executar toda a análise:

```r
source("models/hospital_mes_model.R")
```

Os resultados numéricos ficam disponíveis na consola e no Environment; os gráficos são apresentados no RStudio. Para consultar uma etapa isoladamente, devem estar previamente executados os módulos dos quais depende. As sementes de aleatoriedade (`set.seed(1)`) são preservadas na validação. Para registar as versões de R e dos packages utilizadas, executar `sessionInfo()`.

## 4. Modelação e validação

Foram selecionadas duas especificações quantitativas de referência: VIF6 e VIF10 (designações correspondentes às etapas de remoção progressiva de preditores, não a limites máximos de VIF). A variável `ano` foi acrescentada às duas especificações; as restantes variáveis contextuais e interações testadas não foram mantidas.

Após os diagnósticos, foi adotada a transformação `log(1 + demora_media)`. Foram comparadas quatro alternativas, combinando as duas especificações de preditores com a amostra completa e a amostra filtrada. A filtragem exclui 10 registos com indícios de inconsistência, sem que isso constitua confirmação de erros nos dados.

A capacidade preditiva é avaliada através de uma divisão aleatória 70/30, validação cruzada 5-fold e 10-fold e validação temporal de 2023. Os modelos são comparados nas mesmas observações de validação; nos candidatos filtrados, os registos suspeitos são excluídos do ajuste (peso zero nos ajustes da validação cruzada). As previsões temporais são também retransformadas para a escala original através de `exp(previsao) - 1`.

## 5. Principais resultados

| Modelo | N | Preditores | R² ajustado | VIF máximo | Cook máximo |
|---|---:|---:|---:|---:|---:|
| VIF6 Completo | 3363 | 16 | 0,423215 | 39,3418 | 1,071990 |
| VIF10 Completo | 3363 | 12 | 0,401859 | 15,9601 | 0,912188 |
| VIF6 Filtrado | 3353 | 16 | 0,430872 | 42,7143 | 0,147612 |
| **VIF10 Filtrado** | **3353** | **12** | **0,414266** | **21,7438** | **0,061465** |

| Modelo | EQM 70/30 | EQM CV5 | EQM CV10 | EQM 2023 (log) | EQM 2023 (original) |
|---|---:|---:|---:|---:|---:|
| VIF6 Completo | 0,0211802 | 0,0201204 | 0,0197963 | 0,0221249 | 0,0843767 |
| VIF10 Completo | 0,0221446 | 0,0206087 | 0,0205103 | 0,0236273 | 0,0897460 |
| VIF6 Filtrado | 0,0213305 | 0,0201591 | 0,0198040 | 0,0223691 | 0,0852144 |
| **VIF10 Filtrado** | **0,0221523** | **0,0206863** | **0,0205920** | **0,0236886** | **0,0903201** |

O **VIF10 Filtrado** foi escolhido como modelo final por representar um compromisso entre parcimónia, interpretação, capacidade preditiva e menor influência dos registos suspeitos. O VIF6 Completo apresenta menor erro preditivo, mas maior multicolinearidade e maior influência individual. O VIF10 Completo mantém-se como modelo complementar de sensibilidade.

O modelo final apresenta R² ajustado de 41,43% na escala transformada, REQM de aproximadamente 0,3005 dias na validação temporal e redução de 30,52% do EQM face à previsão de referência baseada na média de treino. Face ao VIF10 Completo, o EQM temporal na escala original aumenta aproximadamente 0,64%, enquanto a distância de Cook máxima diminui cerca de 93,26%. A multicolinearidade, contudo, agrava-se relativamente ao VIF10 Completo.

## 6. Consulta e verificação do modelo final

Após executar o script principal:

```r
formula(modelo_final)
summary(modelo_final)
coef(modelo_final)
signif(comparacao_final, 6)
interpretacao_final
comparacao_coef_final
```

Os seguintes comandos permitem confirmar os principais resultados reproduzidos:

```r
nobs(modelo_final)                       # 3353
length(coef(modelo_final)) - 1           # 12
summary(modelo_final)$adj.r.squared      # 0.4142663
summary(modelo_final)$sigma^2            # 0.01974985
max(vif(modelo_final))                   # 21.74376
max(cooks.distance(modelo_final))        # 0.06146503
```

`modelo_final_sensibilidade` contém o modelo VIF10 Completo, permitindo avaliar a estabilidade dos coeficientes relativamente às exclusões efetuadas.

## 7. Limitações

- Persistem heterocedasticidade, desvios à normalidade e multicolinearidade. A independência dos resíduos não foi estabelecida, dada a estrutura de observações repetidas por hospital. A inferência convencional deve ser interpretada com cautela.
- Os registos excluídos apresentam indícios de inconsistência, mas não erros definitivamente confirmados. Os sinais dos coeficientes são estáveis entre as duas versões VIF10; algumas magnitudes são sensíveis às exclusões.
- As associações observadas não implicam causalidade. A análise não separa efeitos intra-hospitalares de diferenças entre hospitais.
- Os efeitos percentuais dos coeficientes referem-se à média geométrica condicional de `1 + demora_media`, não diretamente à demora média aritmética. A retransformação utilizada não inclui correção de viés.
- As validações internas podem ser otimistas devido à seleção prévia das especificações e à presença de observações do mesmo hospital nos conjuntos de treino e validação.
- A avaliação de 2023 é condicionada ao conhecimento dos preditores desse período e os resultados foram considerados na seleção final. Não constitui uma avaliação externa totalmente independente nem uma previsão antecipada sem acesso a esses preditores.