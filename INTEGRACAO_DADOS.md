# Como os dados do SNS foram integrados

O arquivo `data/base_sns_anual.csv` reúne cinco fontes do SNS. Cada linha representa **uma instituição em um ano**, entre 2015 e 2023.

## Como abrir o CSV

Os CSVs usam **vírgula para separar colunas**, **ponto decimal** e codificação **UTF-8 com BOM**, para preservar os acentos. Por exemplo:

```csv
instituicao,ano,demora_media_antes_da_cirurgia
"Hospital de Braga, EPE",2023,0.75
```

O valor acima é apenas ilustrativo. As aspas mantêm o nome do hospital em uma única coluna, mesmo contendo uma vírgula.

Se o Excel colocar tudo na mesma coluna, use **Dados → De Texto/CSV** e selecione o delimitador **vírgula**. Para números, selecione uma configuração que reconheça o ponto decimal. Antes desta revisão, os arquivos usavam `;`, que alguns visualizadores não reconheciam automaticamente.

## O caminho dos dados

```mermaid
flowchart TD
    A[Cinco fontes do portal SNS] --> B[Arquivos completos em data/raw]
    B --> C[Selecionar dezembro de 2015 a 2023]
    C --> D[Padronizar nomes das instituições]
    D --> E[Transformar tipos de camas e especialidades em colunas]
    E --> F[Juntar por instituição e ano]
    F --> G[Validar que cada chave aparece uma única vez]
    G --> H[Salvar data/base_sns_anual.csv]
```

1. **Ler as fontes.** Os JSONs originais e suas versões CSV ficam em `data/raw`. O script reutiliza os CSVs existentes; não baixa novamente a cada execução. Para atualizar uma fonte, remova suas cópias JSON e CSV e execute o script novamente.
2. **Selecionar o período.** Mantemos dezembro de cada ano do recorte original. Cirurgias, internamento e os totais usados na demora são acumulados: não somamos os doze meses, pois isso contaria a mesma atividade várias vezes. Para trabalhadores e camas, usamos o valor publicado em dezembro; não calculamos uma média anual.
3. **Criar uma chave comum.** Acentos, pontuação e diferenças como `EPE` e `E.P.E.` são padronizados. Algumas variações conhecidas têm correspondências explícitas, como `Instituto de Oftalmologia Gama Pinto` e `Instituto Gama Pinto`. O resultado é `instituicao_id`; junto com `ano`, identifica a linha. A chave é criada pelo script e não é um código oficial do SNS. Designações PPP e EPE continuam distintas; não se presume continuidade entre entidades ao longo dos anos.
4. **Transformar categorias em colunas.** Camas vêm em várias linhas por instituição e ano, uma para cada tipo. O `pivot` transforma esses tipos em colunas. O mesmo acontece com as especialidades do internamento. Não se somam categorias nem se escolhe arbitrariamente a primeira linha repetida.
5. **Juntar as fontes.** A tabela de demora define as instituições e anos do resultado. As outras tabelas são ligadas a ela com `merge`, usando `instituicao_id` e `ano`. Esse tipo de junção é chamado `left`: preserva as linhas da primeira tabela e deixa em branco os dados sem correspondência.

## O que cada fonte acrescenta

| Fonte | Dados acrescentados |
| --- | --- |
| Demora antes da cirurgia | Dias até cirurgia, episódios e demora média publicada |
| Intervenções cirúrgicas | Cirurgias programadas, convencionais, de ambulatório e urgentes |
| Trabalhadores | Quantidade por grupo profissional e total geral |
| Lotação | Camas por tipo |
| Internamento | Doentes saídos e dias de internamento por especialidade |

## Como interpretar os campos vazios

**Vazio não significa zero.** Pode indicar que a fonte não contém aquele hospital/ano, que uma categoria não foi publicada ou que o indicador não pode ser calculado. Por exemplo, as 43 linhas sem demora média têm zero episódios e zero dias na fonte: a divisão `0 / 0` não tem resultado definido.

As colunas `tem_cirurgias`, `tem_rh`, `tem_camas` e `tem_internamento` indicam se encontramos uma linha correspondente naquela fonte. `tem_cinco_fontes` indica presença nas cinco fontes, **não preenchimento de todas as células**. Mesmo uma linha marcada como verdadeira pode ter campos vazios na origem.

O resultado é uma base hospitalar ancorada na fonte de demora, não a união de todas as entidades do SNS. Por isso, as 145 combinações de instituição e ano de RH sem correspondência na base, como administrações regionais e serviços centrais, não entram no agregado. Os arquivos completos continuam disponíveis em `data/raw`.

## O que foi conferido nesta revisão

- **440 linhas, 53 identificadores de instituição e 41 colunas**, sem repetição de instituição/ano.
- **370 linhas com correspondência nas cinco fontes**.
- Os valores do agregado permaneceram iguais após trocar o separador dos CSVs.
- As cirurgias programadas correspondem à soma de convencionais e ambulatório quando os valores estão disponíveis.
- O total de trabalhadores corresponde à soma dos grupos publicados nas linhas com dados de RH.
- A demora publicada corresponde à divisão dos dias pelos episódios, com tolerância de arredondamento, quando há episódios.

Essas conferências não garantem a exatidão dos dados publicados pelo SNS. Nesta revisão, não foi encontrada divergência nessas contas; o problema de separação das colunas foi corrigido sem alterar os valores.

Para gerar novamente:

```bash
python3 scripts/agregate.py
```

As cinco fontes e suas definições estão no portal: [demora](https://transparencia.sns.gov.pt/explore/assets/demora-media-antes-da-cirurgia/), [cirurgias](https://transparencia.sns.gov.pt/explore/assets/intervencoes-cirurgicas/), [trabalhadores](https://transparencia.sns.gov.pt/explore/assets/trabalhadores-por-grupo-profissional/), [camas](https://transparencia.sns.gov.pt/explore/assets/lotacao-praticada-por-tipo-de-cama/) e [internamento](https://transparencia.sns.gov.pt/explore/assets/atividade-de-internamento-hospitalar/).
