# Predicting Time to Surgery

Projeto de preparação e integração de dados hospitalares do Serviço Nacional de Saúde (SNS) de Portugal para estudar a demora média antes da cirurgia e apoiar futuras análises preditivas.

Atualmente, o repositório contém as fontes de dados e os scripts de agregação. Ainda não inclui um modelo preditivo treinado. Os indicadores são agregados por instituição e período; não representam tempos de espera individuais de pacientes.

## Requisitos e instalação

- Python 3.14 ou superior.
- [uv](https://docs.astral.sh/uv/) instalado.

```bash
git clone https://github.com/ClauberJanauys/Predicting-Time-to-Surgery.git
cd Predicting-Time-to-Surgery
uv sync --locked
```

O uv cria o ambiente `.venv` e instala as versões registradas em `uv.lock`. As dependências declaradas são pandas, NumPy, Matplotlib, seaborn e statsmodels.

## Gerar as bases

Execute os comandos na raiz do projeto:

```bash
# Base anual: dezembro de cada ano entre 2015 e 2023.
uv run --locked python scripts/agregate.py

# Base mensal: união das instituições e períodos das cinco fontes.
uv run --locked python scripts/agregate_simples.py
```

O primeiro script gera `data/base_sns_anual.csv`, usando a fonte de demora como referência para as instituições e anos. Reutiliza os CSVs em `data/raw/`; se um CSV estiver ausente, tenta convertê-lo do JSON correspondente ou baixar a fonte pela API do SNS.

O segundo gera `data/base_sns_completa.csv`, preservando a união das instituições e meses das cinco fontes. Requer os cinco CSVs em `data/raw/`.

Os comandos sobrescrevem os respectivos arquivos agregados. Os CSVs usam vírgula como separador, ponto decimal e codificação UTF-8 com BOM.

## Estrutura

```text
.
├── data/
│   ├── raw/                     # Fontes do SNS em CSV e JSON
│   ├── base_sns_anual.csv        # Agregado por instituição e ano
│   └── base_sns_completa.csv     # Agregado por instituição e mês
├── scripts/
│   ├── agregate.py              # Integração anual, 2015–2023
│   └── agregate_simples.py      # Integração mensal completa
├── INTEGRACAO_DADOS.md          # Metodologia, chaves e verificações
├── pyproject.toml              # Metadados e dependências
└── uv.lock                     # Versões fixadas das dependências
```

## Fontes e interpretação

As cinco fontes são demora média antes da cirurgia, intervenções cirúrgicas, trabalhadores por grupo profissional, lotação por tipo de cama e atividade de internamento hospitalar. Os endereços e detalhes da integração estão em [INTEGRACAO_DADOS.md](INTEGRACAO_DADOS.md).

A base anual usa os dados de dezembro: os indicadores acumulados não são somados ao longo dos meses. Nomes de instituições são normalizados para construir as chaves, e as junções verificam a unicidade de cada instituição e período. Campos vazios não significam zero. A presença das cinco fontes não garante o preenchimento de todos os indicadores.
