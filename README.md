# Desenvolvimento e Validação de Modelos Lineares para a Previsão da Demora Média antes da Cirurgia no SNS

## Enquadramento académico

- **Instituição:** Universidade do Minho
- **Curso:** Licenciatura em Ciência de Dados
- **Unidade curricular:** Modelos Lineares e Aplicações
- **Ano letivo:** 2026/2027

### Autores

- Nathan Sperinde
- Clauber Filho
- Rafael Copetti

## 1. Descrição do projeto

Este projeto tem como objetivo desenvolver e validar modelos de regressão linear múltipla que permitam identificar fatores associados à demora média antes da cirurgia nas instituições hospitalares do Serviço Nacional de Saúde (SNS) em Portugal, bem como avaliar a sua capacidade preditiva.

A análise utiliza dados hospitalares referentes ao período de 2015 a 2023, considerando indicadores de atividade cirúrgica, recursos humanos, capacidade hospitalar e atividade de internamento.

A variável resposta corresponde ao tempo médio, em dias, decorrido entre a admissão hospitalar e a realização da primeira cirurgia nos episódios de internamento elegíveis, distinguindo-se do tempo de permanência em lista de espera cirúrgica.

## 2. Objetivos

- Integrar, preparar e explorar os dados hospitalares;
- Desenvolver e comparar modelos de regressão linear;
- Avaliar e tratar problemas de multicolinearidade;
- Aplicar métodos de seleção de variáveis;
- Avaliar os pressupostos da regressão linear;
- Identificar observações influentes e potenciais inconsistências nos dados;
- Avaliar a capacidade preditiva dos modelos;
- Comparar diferentes níveis de agregação temporal e geográfica.

## 3. Fonte dos dados

Os dados foram obtidos através do [Portal da Transparência do SNS](https://transparencia.sns.gov.pt/), integrando cinco conjuntos de dados:

- Demora Média antes da Cirurgia;
- Intervenções Cirúrgicas nos Cuidados de Saúde Hospitalares;
- Trabalhadores por Grupo Profissional;
- Lotação Hospitalar para Doentes Agudos;
- Atividade de Internamento Hospitalar.

A integração, limpeza e preparação dos dados foram realizadas em Python, recorrendo principalmente à biblioteca pandas. A análise estatística, modelação e validação foram desenvolvidas em R.

## 4. Unidades de análise

O projeto contempla três unidades de análise:

| Unidade | Observações | Variáveis |
|---|---:|---:|
| Hospital-Mês | 5281 | 41 |
| Hospital-Ano | 444 | 34 |
| Região-Mês | 540 | 63 |

O relatório e a apresentação final centram-se nas análises Hospital-Mês e Hospital-Ano, permitindo aprofundar a comparação entre as abordagens mensal e anual. A análise Região-Mês permanece disponível no repositório como trabalho complementar.

## 5. Estrutura do repositório

```text
Predicting-Time-to-Surgery/
├── data/
│   ├── raw/
│   ├── analise/
│   │   ├── hospital_mes/
│   │   ├── hospital_ano/
│   │   └── regiao_mes/
│   └── base_sns_completa.csv
├── docs/
│   └── preparacao_dados.md
├── scripts/
│   ├── agregate.py
│   ├── agregate_simples.py
│   └── preparar_dados.py
├── models/
│   ├── hospital_mes_analysis/
│   ├── hospital_ano_analysis/
│   ├── regiao_mes_analysis/
│   ├── hospital_mes_model.R
│   └── regiao_mes_model.R
├── pyproject.toml
├── uv.lock
└── README.md
```

## 6. Documentação e análises

### Preparação dos dados

- [Documentação da integração e preparação dos dados](docs/preparacao_dados.md)
- [Dados originais](data/raw/)
- [Bases de dados preparadas](data/analise/)

### Hospital-Mês

- [Documentação da análise Hospital-Mês](models/hospital_mes_analysis/README.md)
- [Script principal](models/hospital_mes_model.R)
- [Módulos de análise](models/hospital_mes_analysis/)
- [Base de dados](data/analise/hospital_mes/hospital_mes.csv)

### Hospital-Ano

- [Relatório de modelação](models/hospital_ano_analysis/hospital_ano_model.html)
- [Código da modelação em R Markdown](models/hospital_ano_analysis/hospital_ano_model.Rmd)
- [Relatório de validação temporal](models/hospital_ano_analysis/validacao_hospital_ano.html)
- [Código da validação em R Markdown](models/hospital_ano_analysis/validacao_hospital_ano.Rmd)
- [Base de dados](data/analise/hospital_ano/hospital_ano.csv)

### Região-Mês

- [Script principal](models/regiao_mes_model.R)
- [Módulos de análise](models/regiao_mes_analysis/)
- [Base de dados](data/analise/regiao_mes/regiao_mes.csv)

## 7. Execução do projeto

### 7.1. Preparação dos dados

Com Python e pandas instalados, executar os seguintes comandos no diretório principal do projeto:

```bash
python3 scripts/agregate_simples.py
python3 scripts/preparar_dados.py
```

As bases de dados resultantes encontram-se também disponíveis no repositório, pelo que não é necessário repetir esta etapa para executar as análises estatísticas.

### 7.2. Análise Hospital-Mês

Recomenda-se a utilização do RStudio.

Instalar os packages necessários:

```r
install.packages(c("car", "lmtest", "boot"))
```

A partir do diretório principal do projeto, executar:

```r
source("models/hospital_mes_model.R")
```

O script principal executa sequencialmente os onze módulos que constituem a análise.

### 7.3. Análise Hospital-Ano

Abrir os ficheiros `hospital_ano_model.Rmd` e `validacao_hospital_ano.Rmd`, disponíveis na pasta `models/hospital_ano_analysis/`, através do RStudio.

Os resultados encontram-se igualmente disponíveis nos respetivos ficheiros HTML, permitindo consultar as análises sem executar novamente o código.

### 7.4. Análise Região-Mês

Os códigos encontram-se na pasta `models/regiao_mes_analysis/`, estando organizados sequencialmente por etapas de análise.

O script `regiao_mes_model.R` coordena a execução dos respetivos módulos.

## 8. Tecnologias utilizadas

- Python
- pandas
- R
- RStudio
- R Markdown
- Git e GitHub

---

Projeto académico desenvolvido no âmbito da Licenciatura em Ciência de Dados da Universidade do Minho, 2026/2027.
