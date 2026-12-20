# Dicionário de `data/processed/painel.csv`

Uma linha por município e ano. Sufixo `_pc`: reais por habitante, a preços de 2019 (IPCA médio anual).

| Variável | Definição |
|---|---|
| `cod_ibge`, `municipio`, `ano` | Identificação |
| `pop`, `pop_base` | População no ano e em 2017 |
| `x`, `s`, `pos` | População de 2017 menos 50 mil; 1 se até 50 mil; 1 a partir de 2018 |
| `conta_valida` | Declarou, sem zeros, e despesa/receita entre 0,5 e 2 |
| `receita` | Receitas correntes + de capital + intraorçamentárias, líquidas de deduções (Fundeb e outras) |
| `despesa` | Despesas correntes + de capital, empenhadas (incluem as intraorçamentárias) |
| `deficit` | `despesa - receita` |
| `deficit_fin` | Déficit sem operações de crédito na receita e sem amortização na despesa |
| `hiato` | (`despesa - juros - amortizacao`) - (`receita - transf`), o *fiscal gap* do paper |
| `tributos`, `iptu`, `iss` | Receita tributária total e os dois impostos, líquidos de deduções |
| `transf`, `fpm` | Transferências correntes e de capital; maior rubrica bruta cujo nome identifica a cota-parte do FPM |
| `op_credito`, `juros`, `amortizacao`, `pessoal`, `investimento` | Rubricas do balanço orçamentário |
| `n_convenios`, `algum_convenio`, `vl_convenios` | Instrumentos assinados no ano pela administração municipal: número, indicador e repasse registrado na extração, sujeito a alterações posteriores |
| `vl_desembolso` | Desembolsos da União no ano, de convênios assinados em qualquer ano |
| `limite_mandato` | Indicador aproximado de vitória em 2012 e 2016 pelo mesmo prefeito |
| `n_partidos` | Partidos com vereador eleito em 2016 |
| `inadimplente` | Só se `data/raw/cauc_2017.csv` existir |
| `pct_0_14_2010` | Percentual de 0 a 14 anos no Censo 2010, anterior à intervenção |
| `ibge6` | Seis primeiros dígitos do código municipal, para o cruzamento histórico |

Os demais perfis têm unidades e deflatores próprios, descritos em [extensões](extensoes.md).
