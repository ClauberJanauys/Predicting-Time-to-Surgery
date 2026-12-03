"""Limpa a junção mensal do SNS e gera as três bases de análise."""

import pandas as pd

from agregate_simples import FONTES, PASTA_DADOS, normalizar

ANO_INICIO, ANO_FIM = 2015, 2023
CHAVE = ['instituicao_id', 'tempo']
DIAS = 'no_de_dias_ate_cirurgia_em_episodios_de_gdh_cirurgicos_programados'
EPISODIOS = 'no_de_episodios_em_gdh_cirurgicos_de_internamento_programados_com_exclusoes'
ALVO = 'demora_media_antes_da_cirurgia'
EXCLUSOES = {'informaticos': 'Sem ligação operacional direta com a pergunta de previsão.'}


def verificar_chave(base, chave):
    if base[chave].isna().any().any() or base.duplicated(chave).any():
        raise ValueError(f'Chave ausente ou repetida: {chave}')


def chaves_da_fonte(arquivo):
    # Os valores vêm do agregado. Aqui só verificamos se a fonte tinha o registo.
    fonte = pd.read_csv(
        PASTA_DADOS / 'raw' / arquivo, encoding='utf-8-sig',
        usecols=lambda coluna: coluna in {'instituicao', 'tempo', 'periodo'},
    ).rename(columns={'periodo': 'tempo'})
    fonte['instituicao_id'] = fonte['instituicao'].map(normalizar)
    return pd.MultiIndex.from_frame(fonte[CHAVE])


def ler_agregado():
    base = pd.read_csv(PASTA_DADOS / 'base_sns_completa.csv', encoding='utf-8-sig')
    verificar_chave(base, CHAVE)
    chaves = pd.MultiIndex.from_frame(base[CHAVE])
    for fonte, arquivo in FONTES.items():
        base[f'tem_{fonte}'] = chaves.isin(chaves_da_fonte(arquivo))
    base['tempo'] = pd.to_datetime(base['tempo'], format='%Y-%m')
    base['ano'] = base['tempo'].dt.year
    return base.loc[base['ano'].between(ANO_INICIO, ANO_FIM)].copy()


def analisar_ausencias(base):
    print(f'Agregado no recorte {ANO_INICIO}–{ANO_FIM}: {len(base)} linhas')
    por_ano = base.groupby('ano')
    print('\nRegistos ausentes por fonte e ano (no universo da junção):')
    presenca = [f'tem_{fonte}' for fonte in FONTES]
    print(por_ano[presenca].agg(lambda valores: (~valores).sum()).to_string())

    mensal = base.loc[base['tem_demora']].copy()
    if mensal.empty:
        raise ValueError('Nenhum registo da fonte de demora no recorte.')
    print('\nCélulas NA por coluna e ano (universo com registo de demora):')
    ausencias = mensal.isna().groupby(mensal['ano']).sum().T
    ausencias['total'] = ausencias.sum(axis=1)
    print(ausencias.loc[ausencias['total'].gt(0)].sort_values('total', ascending=False).to_string())

    dias, episodios, publicada = mensal[DIAS], mensal[EPISODIOS], mensal[ALVO]
    calculada = demora(dias, episodios)
    print('\nCoerência da demora publicada:')
    print(f'  Alvo ausente com zero dias e zero episódios: '
          f'{(publicada.isna() & dias.eq(0) & episodios.eq(0)).sum()}')
    print(f'  Dias positivos com zero episódios: {(dias.gt(0) & episodios.eq(0)).sum()}')
    print(f'  Divergências acima do arredondamento de 0,005 dias: '
          f'{(publicada.sub(calculada).abs().gt(0.00500001)).sum()}')
    return mensal


def grupos_de_indicadores(base):
    # Cada coluna de internamento já representa uma categoria distinta.
    fluxos = {
        'demora': [DIAS, EPISODIOS],
        'cirurgias': [c for c in base if c.startswith('no_intervencoes_cirurgicas_')],
        'internamento': [c for c in base if c.startswith(('doentes_saidos_', 'dias_de_internamento_'))],
    }
    outras = {'instituicao_id', 'instituicao', 'regiao', 'tempo', 'ano', ALVO}
    stocks = [c for c in base if c not in outras and not c.startswith('tem_')
              and all(c not in colunas for colunas in fluxos.values())]
    return fluxos, stocks


def demora(dias, episodios):
    return dias.div(episodios.where(episodios.gt(0))).where(dias.ge(0))


def desacumular(mensal, fluxos, stocks):
    mensal = mensal.sort_values(CHAVE).copy()
    meses = mensal['tempo'].dt.month
    indice_mes = mensal['ano'] * 12 + meses
    hospitais = mensal['instituicao_id']
    mes_anterior_exato = indice_mes.sub(indice_mes.groupby(hospitais).shift()).eq(1)
    janeiro = meses.eq(1)

    print('\nVariações negativas por fonte e ano (células comparáveis, antes da limpeza):')
    for fonte, colunas in fluxos.items():
        atuais = mensal[colunas]
        anteriores = atuais.groupby(hospitais).shift().where(mes_anterior_exato, axis=0)
        diferencas = atuais - anteriores
        dentro_do_ano = diferencas.loc[~janeiro]
        virada_do_ano = diferencas.loc[janeiro]
        resumo = pd.DataFrame({
            'quedas_fev_dez': dentro_do_ano.lt(0).sum(axis=1).groupby(mensal['ano']).sum(),
            'pares_fev_dez': dentro_do_ano.notna().sum(axis=1).groupby(mensal['ano']).sum(),
            'quedas_janeiro': virada_do_ano.lt(0).sum(axis=1).groupby(mensal['ano']).sum(),
            'pares_janeiro': virada_do_ano.notna().sum(axis=1).groupby(mensal['ano']).sum(),
        })
        print(f'\n{fonte}\n{resumo.to_string()}')

        valores = diferencas.where(~janeiro, atuais, axis=0)
        negativos_publicados = atuais.lt(0) | anteriores.lt(0).where(~janeiro, False, axis=0)
        sem_anterior = anteriores.isna().where(~janeiro, False, axis=0)
        sem_anterior = sem_anterior & atuais.notna() & ~negativos_publicados
        quedas = valores.lt(0).where(~janeiro, False, axis=0) & ~negativos_publicados
        mensal[colunas] = valores.mask(valores.lt(0) | negativos_publicados)
        print(f'Células convertidas para NA: {int(sem_anterior.sum().sum())} sem valor anterior, '
              f'{int(quedas.sum().sum())} por queda, '
              f'{int(negativos_publicados.sum().sum())} com valor publicado negativo.')

    negativos = mensal[stocks].lt(0)
    mensal[stocks] = mensal[stocks].mask(negativos)
    print(f'\nValores negativos em pessoal/camas convertidos para NA: {int(negativos.sum().sum())}')
    incompativeis = mensal[DIAS].gt(0) & mensal[EPISODIOS].eq(0)
    mensal.loc[incompativeis, [DIAS, EPISODIOS]] = float('nan')
    print(f'Pares mensais de dias positivos e zero episódios marcados como NA: {incompativeis.sum()}')
    mensal[ALVO] = demora(mensal[DIAS], mensal[EPISODIOS])
    mensal['mes'] = meses
    mensal['trimestre'] = mensal['tempo'].dt.quarter
    return mensal


def hospital_ano(mensal, fluxos, stocks):
    chave_ano = ['instituicao_id', 'ano']
    grupos = mensal.groupby(chave_ano)
    if grupos['regiao'].nunique().gt(1).any():
        raise ValueError('Uma instituição mudou de região dentro do ano. Reveja a chave anual.')
    totais = grupos[fluxos].sum(min_count=12)
    cobertura = grupos.size().rename('n_meses_observados')
    cadastro = mensal.sort_values('tempo').drop_duplicates(chave_ano, keep='last')
    cadastro = cadastro.set_index(chave_ano)
    dezembro = mensal.loc[mensal['mes'].eq(12)].set_index(chave_ano)
    anual = cadastro[['instituicao', 'regiao']].join([cobertura, totais, dezembro[stocks]])
    anual[ALVO] = demora(anual[DIAS], anual[EPISODIOS])
    return anual.reset_index()


def regiao_mes(mensal, indicadores):
    grupos = mensal.groupby(['regiao', 'tempo'])
    hospitais = grupos.size().rename('n_hospitais')
    cobertura = grupos[indicadores].count()
    completos = cobertura.eq(hospitais, axis=0)
    regional = grupos[indicadores].sum(min_count=1).where(completos)
    regional[ALVO] = demora(regional[DIAS], regional[EPISODIOS])
    regional = regional.join(hospitais).join(cobertura.add_prefix('n_hospitais_')).reset_index()
    regional['ano'] = regional['tempo'].dt.year
    regional['mes'] = regional['tempo'].dt.month
    regional['trimestre'] = regional['tempo'].dt.quarter
    return regional


def salvar(base, nome, chave):
    verificar_chave(base, chave)
    destino = PASTA_DADOS / 'analise' / nome / f'{nome}.csv'
    destino.parent.mkdir(parents=True, exist_ok=True)
    saida = base.sort_values(chave).copy()
    if 'tempo' in saida:
        saida['tempo'] = saida['tempo'].dt.strftime('%Y-%m')
    saida.to_csv(destino, index=False, encoding='utf-8-sig')
    print(f'{nome}: {len(saida)} linhas, {saida.shape[1]} colunas, '
          f'{saida[chave[0]].nunique()} unidades, {saida[ALVO].isna().sum()} alvos NA')


def main():
    universo = analisar_ausencias(ler_agregado())
    verificar_chave(universo, CHAVE)
    if universo['regiao'].isna().any():
        raise ValueError('Há instituições sem região no recorte de análise.')

    exclusoes = {**EXCLUSOES}
    for coluna in universo.columns[universo.isna().all()]:
        exclusoes[coluna] = 'Sem valores no recorte.'
    print('\nColunas removidas:')
    for coluna, motivo in exclusoes.items():
        print(f'  {coluna}: {motivo}')
    mensal = universo.drop(columns=list(exclusoes))
    fluxos_por_fonte, stocks = grupos_de_indicadores(mensal)
    mensal = desacumular(mensal, fluxos_por_fonte, stocks)
    fluxos = [coluna for grupo in fluxos_por_fonte.values() for coluna in grupo]
    anual = hospital_ano(mensal, fluxos, stocks)
    regional = regiao_mes(mensal, fluxos + stocks)

    print('\nBases finais:')
    salvar(mensal, 'hospital_mes', CHAVE)
    salvar(anual, 'hospital_ano', ['instituicao_id', 'ano'])
    salvar(regional, 'regiao_mes', ['regiao', 'tempo'])


if __name__ == '__main__':
    main()
