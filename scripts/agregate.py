import re
import unicodedata
from pathlib import Path
from urllib.request import urlretrieve

import pandas as pd


# Os caminhos funcionam mesmo ao executar o script de outra pasta.
PASTA_DADOS = Path(__file__).resolve().parent.parent / 'data'
PASTA_RAW = PASTA_DADOS / 'raw'
PASTA_RAW.mkdir(parents=True, exist_ok=True)


# Dezembro: atividade acumulada do ano; trabalhadores e camas publicados em dezembro.
# Recorte mantido do projeto: 2015 a 2023, antes da mudança das ULS em 2024.
ANO_INICIO, ANO_FIM = 2015, 2023
API = 'https://transparencia.sns.gov.pt/api/explore/v2.1/catalog/datasets/'
FONTES = {
    'demora': 'demora-media-antes-da-cirurgia',
    'cirurgias': 'intervencoes-cirurgicas',
    'rh': 'trabalhadores-por-grupo-profissional',
    'camas': 'lotacao-praticada-por-tipo-de-cama',
    'internamento': 'atividade-de-internamento-hospitalar',
}


def normalizar(nome):
    # Retira acentos, pontuação e palavras que variam entre as fontes.
    nome = unicodedata.normalize('NFKD', nome)
    nome = nome.encode('ascii', 'ignore').decode().lower()
    nome = re.sub(r'\be\s*\.?\s*p\s*\.?\s*e\b', '', nome)
    nome = re.sub(r'[^a-z0-9]+', ' ', nome).strip()
    nome = re.sub(r'\bs joao\b', 'sao joao', nome)
    nome = ' '.join(p for p in nome.split() if p not in {'de', 'da', 'do', 'das', 'dos', 'o', 'a', 'e'})
    if nome.startswith('instituto portugues oncologia'):
        for cidade in ['lisboa', 'porto', 'coimbra', 'centro']:
            if cidade in nome.split():
                return 'ipo ' + ('coimbra' if cidade == 'centro' else cidade)
    return {
        'hospital arcebispo joao crisostomo cantanhede': 'hospital arcebispo joao crisostomo',
        'hospital doutor francisco zagalo ovar': 'hospital dr francisco zagalo',
        'hospital jose luciano castro anadia': 'hospital jose luciano castro',
        'instituto oftalmologia gama pinto': 'instituto gama pinto',
    }.get(nome, nome)


# 1. Baixar as fontes, converter para CSV e preparar uma tabela de cada fonte.
dados = {}
for fonte, identificador in FONTES.items():
    arquivo_json = PASTA_RAW / f'{identificador}.json'
    arquivo = PASTA_RAW / f'{identificador}.csv'
    if not arquivo.exists():
        if not arquivo_json.exists():
            print(f'Baixando {identificador}...')
            urlretrieve(API + identificador + '/exports/json', arquivo_json)
        df = pd.read_json(arquivo_json)
        df.to_csv(arquivo, index=False, encoding='utf-8-sig')

    # O arquivo original fica intacto. Os filtros são aplicados só na memória.
    df = pd.read_csv(arquivo, encoding='utf-8-sig')
    df = df.rename(columns={'periodo': 'tempo'})
    data = pd.to_datetime(df['tempo'])
    df['ano'] = data.dt.year
    df = df.loc[(data.dt.month == 12) & df['ano'].between(ANO_INICIO, ANO_FIM)].copy()
    df['instituicao_id'] = df['instituicao'].map(normalizar)
    dados[fonte] = df

# 2. Juntar as tabelas: uma linha por instituição e ano.
# A fonte de demora define as linhas; dados ausentes nas outras ficam em branco.
chave = ['instituicao_id', 'ano']
base = dados['demora'].drop(columns=['tempo', 'localizacao_geografica'])

for fonte in ['cirurgias', 'rh', 'camas', 'internamento']:
    df = dados[fonte]
    if fonte == 'camas':
        # Cada tipo de cama vira uma coluna.
        df = df.pivot(index=chave, columns='tipo_de_camas', values='lotacao')
        df = df.add_prefix('camas_').reset_index()
    elif fonte == 'internamento':
        # Cada especialidade vira colunas de doentes e dias de internamento.
        df = df.pivot(index=chave, columns='tipo_de_especialidade',
                      values=['doentes_saidos', 'dias_de_internamento'])
        df.columns = ['_'.join(coluna) for coluna in df.columns]
        df = df.reset_index()
    else:
        df = df.drop(columns=['tempo', 'instituicao', 'regiao', 'localizacao_geografica'])
    df['tem_' + fonte] = True
    # A validação impede que linhas repetidas multipliquem os dados na junção.
    base = base.merge(df, on=chave, how='left', validate='one_to_one')
    base['tem_' + fonte] = base['tem_' + fonte].notna()

base['tem_cinco_fontes'] = base[['tem_cirurgias', 'tem_rh', 'tem_camas', 'tem_internamento']].all(axis=1)
base = base.sort_values(chave)
# 3. Salvar o agregado fora de raw, preservando os cinco arquivos originais.
arquivo_final = PASTA_DADOS / 'base_sns_anual.csv'
# CSV padrão: vírgula separa colunas; ponto separa as casas decimais.
base.to_csv(arquivo_final, index=False, encoding='utf-8-sig')
print(f'Agregado salvo em {arquivo_final}')
print(f'{len(base)} linhas; {base.instituicao_id.nunique()} instituições.')
print(f'{base.tem_cinco_fontes.sum()} linhas com as cinco fontes.')

