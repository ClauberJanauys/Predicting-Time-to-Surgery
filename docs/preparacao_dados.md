# Preparação das bases do SNS

## O que queremos prever

A demora média pré-operatória, em dias, num período futuro. A definição técnica adotada mede o tempo entre a admissão no internamento e a primeira cirurgia desse internamento. O indicador divide os dias até à cirurgia pelo número de episódios elegíveis. Para prever, as explicativas deverão estar disponíveis à data da previsão. [Ficha técnica da SPMS](https://spmspt.atlassian.net/wiki/spaces/SCLH/pages/1361445163) · [Catálogo SNS](https://transparencia.sns.gov.pt/explore/assets/demora-media-antes-da-cirurgia/)

## O que encontrámos

A junção original usa instituição e mês. Mantém a união das cinco fontes e guarda os indicadores publicados com os valores ausentes. O agregado tem 10.189 linhas. Entre 2015 e 2023, há 7.019 linhas, das quais 5.281 têm registo na fonte de demora e entram na análise. Nestas, as 521 demoras originalmente ausentes têm zero dias e zero episódios. Nos casos comparáveis, a demora publicada coincide com dias divididos por episódios dentro do arredondamento a duas casas decimais. O script imprime as ausências por fonte, coluna e ano.

## Decisões de limpeza e agregação

- **Colunas.** Removemos `informaticos` pela fraca relação operacional com a pergunta, e `tas` e `ao0` porque estão vazias em todo o recorte. Mantemos as restantes ausências como `NA`, incluindo as de indicadores com cobertura baixa. As marcas `tem_*` indicam a presença de um registo na fonte.
- **Acumulados.** Dias, episódios, cirurgias e internamento apresentam reinício recorrente em janeiro e poucas ou nenhumas descidas de fevereiro a dezembro. Isso sustenta a hipótese de acumulação anual em 2015–2023. Os catálogos descrevem as séries, mas a regra histórica completa continua por confirmar. Usamos o valor de janeiro e, nos restantes meses, a diferença para o mês anterior exato da mesma instituição, coluna e categoria. Ficaram como `NA` 82 células sem valor anterior e 60 com diferenças negativas. Pessoal e camas usam o valor publicado no mês. [Cirurgias](https://transparencia.sns.gov.pt/explore/assets/intervencoes-cirurgicas/) · [Internamento](https://transparencia.sns.gov.pt/explore/assets/atividade-de-internamento-hospitalar/)
- **Hospital–mês.** A demora é recalculada com dias e episódios mensais. Zero episódios deixa o alvo ausente. `trimestre` vai de 1 a 4 e identifica o trimestre de calendário.
- **Hospital–ano.** Inclui todos os pares instituição–ano observados na base mensal limpa. Um total anual de atividade exige 12 meses válidos. Camas e pessoal usam dezembro, quando disponível. Quatro pares sem dezembro permanecem identificados como anos incompletos.
- **Região–mês.** Somamos por indicador apenas se todos os hospitais observados na região e no mês têm valor. As colunas `n_hospitais_*` mostram a cobertura de cada soma. A composição regional pode variar entre meses. Nas duas bases agregadas, a demora é calculada pela soma dos dias dividida pela soma dos episódios.

## Reproduzir as bases

Executar na raiz do projeto com Python e pandas instalados.

```bash
python3 scripts/agregate_simples.py
python3 scripts/preparar_dados.py
```

O primeiro comando gera `data/base_sns_completa.csv` a partir de `data/raw/`. O segundo cria as três bases em `data/analise/` e mostra o diagnóstico no terminal. Em CSV, os `NA` são representados por campos vazios.

| Base | Linhas | Colunas | Unidades | Alvos ausentes |
| --- | ---: | ---: | ---: | ---: |
| `hospital_mes/hospital_mes.csv` | 5.281 | 41 | 53 instituições | 536 |
| `hospital_ano/hospital_ano.csv` | 444 | 34 | 53 instituições | 50 |
| `regiao_mes/regiao_mes.csv` | 540 | 63 | 5 regiões | 3 |
