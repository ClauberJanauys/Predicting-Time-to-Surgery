"""Junta os cinco CSVs de data/raw, sem filtrar datas ou instituições.

Cada linha do resultado representa uma instituição em um mês.
Execute: python3 scripts/agregate_simples.py
"""

import re
import unicodedata
from pathlib import Path

import pandas as pd


PASTA_DADOS = Path(__file__).resolve().parent.parent / 'data'
FONTES = {
    'demora': 'demora-media-antes-da-cirurgia.csv',
    'cirurgias': 'intervencoes-cirurgicas.csv',
    'rh': 'trabalhadores-por-grupo-profissional.csv',
    'camas': 'lotacao-praticada-por-tipo-de-cama.csv',
    'internamento': 'atividade-de-internamento-hospitalar.csv',
}


def normalizar(nome):
    # A mesma instituição pode ter nomes escritos de maneiras diferentes.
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


def main():
    # 1. Ler os cinco arquivos completos e padronizar a chave da junção.
    chave = ['instituicao_id', 'tempo']
    dados = {}
    cadastros = []
    for fonte, arquivo in FONTES.items():
        df = pd.read_csv(PASTA_DADOS / 'raw' / arquivo, encoding='utf-8-sig')
        df = df.rename(columns={'periodo': 'tempo'})
        df['instituicao_id'] = df['instituicao'].map(normalizar)
        dados[fonte] = df
        cadastros.append(df[chave + ['instituicao', 'regiao']])

    # 2. Criar a lista de todas as instituições e meses das cinco fontes.
    # Se o nome variar entre fontes, conservar o primeiro nome encontrado.
    base = pd.concat(cadastros).drop_duplicates(chave)

    # 3. Acrescentar os indicadores de cada fonte a essa lista completa.
    for fonte, df in dados.items():
        if fonte == 'camas':
            # Uma coluna por tipo de cama, em vez de várias linhas por mês.
            df = df.pivot(index=chave, columns='tipo_de_camas', values='lotacao')
            df = df.add_prefix('camas_').reset_index()
        elif fonte == 'internamento':
            # Uma coluna por indicador e especialidade.
            df = df.pivot(index=chave, columns='tipo_de_especialidade',
                          values=['doentes_saidos', 'dias_de_internamento'])
            df.columns = ['_'.join(coluna) for coluna in df.columns]
            df = df.reset_index()
        else:
            df = df.drop(columns=['instituicao', 'regiao', 'localizacao_geografica'])

        # A lista inicial já contém todas as chaves. Dados ausentes ficam vazios.
        base = base.merge(df, on=chave, how='left', validate='one_to_one')

    # 4. Salvar em outro arquivo, sem alterar a versão anual.
    base = base.sort_values(chave)
    arquivo_final = PASTA_DADOS / 'base_sns_completa.csv'
    base.to_csv(arquivo_final, index=False, encoding='utf-8-sig')
    print(f'Arquivo salvo em {arquivo_final}')
    print(f'{len(base)} linhas; {base.instituicao_id.nunique()} instituições.')


if __name__ == "__main__":
    main()
