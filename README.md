# Regras fiscais importam no Brasil?

Código, dados e resultados de um exercício inspirado em Grembi, Nannicini e Troiano (2016),
[*Do Fiscal Rules Matter?*](https://doi.org/10.1257/app.20150076) (AEJ: Applied Economics, 8(3)).

**Pergunta.** Em 2018, municípios de até 50 mil habitantes passaram a poder assinar convênios com a União mesmo
inadimplentes no CAUC. Afrouxar essa punição mudou os convênios e as contas municipais?

**Resposta.** Não de forma detectável. A dispensa não aumentou os convênios dos municípios pequenos. Sem esse primeiro
passo, o resultado do déficit não deve ser lido como efeito da regra.

![Convênios em torno do corte de 50 mil habitantes](outputs/figuras/f2_primeiro_estagio.png)

## Resultados

Diferença em descontinuidades, 2014-2017 contra 2018-2019. Valor positivo: aumento abaixo do corte.

| Desfecho | Efeito | IC 95% | p | Banda | Municípios |
|---|---:|---:|---:|---:|---:|
| Assinou convênio (0/1) | -0,03 | -0,15 a 0,09 | 0,62 | 15.000 | 459 |
| Convênios assinados (nº) | -0,13 | -1,04 a 0,77 | 0,77 | 10.000 | 293 |
| Convênios assinados (R$ por hab.) | 3,74 | -17,87 a 25,35 | 0,73 | 15.000 | 459 |
| Desembolso recebido (R$ por hab.) | 4,15 | -5,18 a 13,49 | 0,38 | 11.000 | 329 |
| Déficit (R$ por hab.) | 7,19 | -64,61 a 79,00 | 0,84 | 15.000 | 459 |
| Receita tributária (R$ por hab.) | -22,01 | -63,59 a 19,57 | 0,30 | 12.000 | 366 |

Reais de 2019. Erros-padrão agrupados por município. Tabela completa em [`t2_principal.csv`](outputs/tabelas/t2_principal.csv).

**O que a amostra consegue ver.** Na banda de 15 mil, o menor efeito detectável com 80% de poder é de 18 pontos percentuais
na probabilidade de assinar convênio e de R$ 102 por habitante no déficit. Efeitos menores não estão descartados.

**Placebos.** Nenhum placebo no tempo é significativo a 5%. Entre as especificações de robustez dos quatro desfechos centrais,
só uma é: convênios em R$ por habitante, ao excluir a faixa seguinte do FPM (26,88; p = 0,025). Ela deixa apenas 14 municípios
acima do corte e não se repete nas demais.
Na tabela principal, o ISS é significativo a 5% na banda fixa (-R$ 27 por habitante), mas não na banda por validação cruzada.

### Outras análises

| Análise | Resultado | Pasta |
|---|---|---|
| LRF, prazo do planejamento fiscal (corte de 50 mil, 2002-2008) | Nenhum efeito significativo a 5% | `outputs/historico` |
| LC 131, prazo da transparência (corte de 50 mil, 2008-2012) | Nenhum efeito significativo a 5% | `outputs/historico` |
| Teto de gastos e exposição a repasses | Desembolsos caem mais onde a exposição era maior (-R$ 16,5 por R$ 100 de exposição, com controles) | `outputs/teto` |
| Arcabouço e exposição a repasses | Despesa corrente: associação de R$ 191 some com controles (-R$ 4; p = 0,87) | `outputs/arcabouco` |
| Resultado primário federal por regime | Descritivo | `outputs/rtn` |
| Descontinuidades mensais na virada de 2017 e 2024 | Descritivo | [`outputs/rdd/graficos_rdd.pdf`](outputs/rdd/graficos_rdd.pdf) |

**Teto e arcabouço são associações, não efeitos causais.** São regras federais, sem corte municipal, e alguns placebos falham:
na janela do CAUC, a despesa e o hiato já variavam com a exposição antes do teto; no país, o número de instrumentos já
variava antes do arcabouço. Detalhes no [guia metodológico](docs/extensoes.md).

## Reproduzir

Requer R 4.5 ou mais recente (usado: 4.6.1, com `fixest` 0.14.2).

```r
install.packages(c("data.table", "fixest", "ggplot2", "curl", "jsonlite", "yaml"))
```

```bash
git clone https://github.com/luizmarioags/Regras_Fiscais.git
cd Regras_Fiscais
Rscript run_all.R --de=3
```

Esse comando refaz estimativas, tabelas e figuras com os dados incluídos, sem internet, em cerca de um minuto.

| Objetivo | Comando |
|---|---|
| Refazer as análises com os dados incluídos | `Rscript run_all.R --de=3` |
| Baixar as contas municipais e refazer o painel | `Rscript run_all.R` |
| Conferir a instalação com dados inventados | `Rscript run_all.R --simulado` |
| Reconstruir todas as bases a partir das fontes (dias) | `source("scripts/coleta_completa.R", encoding = "UTF-8")` no console |

No RStudio ou no Positron, abra a pasta como projeto, defina `ARGS <- "--de=3"` e rode `source("run_all.R", encoding = "UTF-8")`.

Para baixar as contas (passo 1), há duas rotas: 14 arquivos do Finbra salvos à mão em `data/raw/finbra`
([instruções](data/raw/finbra/LEIA-ME.txt)), em minutos, ou a API do Siconfi, em horas. A coleta retoma de onde parou.

Se `rdrobust` e `rddensity` estiverem instalados, a tabela principal ganha uma coluna com a banda de Calonico, Cattaneo e
Titiunik. Os resultados publicados aqui foram gerados sem eles.

## Estrutura

```
run_all.R        ponto de entrada, passos 1 a 7
config.yml       corte, anos, bandas e endereços das fontes
R/               funções: baixar, tratar, estimar, tabelas, figuras, fontes e estudos
scripts/         teto_arcabouco.R (passo 6), graficos_rdd.R (passo 7), coleta_completa.R
data/base/       agregados municipais usados nas análises
data/processed/  painel.csv, município-ano, 2014-2020
data/raw/        dados brutos, fora do Git
outputs/         resultados; comece por resumo.md
docs/            dicionário, guia metodológico e lista de fontes com hashes
exemplos/        amostras da coleta nacional (Recife e CGU)
simulacao/       gerador de dados inventados com efeito conhecido
tests/           testes
```

| Pasta em `outputs` | Conteúdo |
|---|---|
| `tabelas`, `figuras`, `thread` | Estudo principal: tabelas em CSV e LaTeX, figuras e versões 16:9 |
| `pos_05` | Síntese do teto e do arcabouço, com todos os contrastes |
| `teto`, `arcabouco`, `rtn`, `historico`, `convenios`, `recente` | Resultados de cada análise |
| `rdd` | Caderno de 21 gráficos de descontinuidade |

## Desenho

A Lei 13.602, de 9/1/2018, incluiu o § 12 no art. 74 da LDO de 2018.

| Ano | Regra para até 50 mil habitantes | Uso |
|---|---|---|
| 2014-2017 | Exigência normal | Antes |
| 2018 | Assina inadimplente; recebe só depois de regularizar | Depois |
| 2019 | Mesma regra (LDO de 2019, art. 78, § 10, incluído pela Lei 13.857/2019, com o ano já em curso) | Depois |
| 2020 | Assina e recebe (Lei 13.898/2019, art. 76, parágrafo único) | Só robustez, por causa da Covid |
```math
Y = d0 + d1 X + S(g0 + g1 X) + T[a0 + a1 X + S(b0 + b1 X)] + e
``` 
com 
```math
|X| <= h
``` 

`S` indica até 50 mil habitantes em 2017, `T` indica 2018-2019 e `X` é a população menos 50 mil. O efeito é `b0`. A diferença no
tempo desconta o que já mudava no corte, como o número de vereadores e o teto do subsídio deles. A banda vem de validação
cruzada (Ludwig e Miller, 2007), com uma banda fixa de 10 mil como alternativa.

## Limitações

- **Não é o mesmo tratamento do paper.** A Itália afrouxou um limite de déficit. Aqui se afrouxa uma punição.
- **Intenção de tratar.** Só os inadimplentes são afetados diretamente, o que dilui o efeito. O CAUC público mostra a situação
  do dia; para separar os grupos, salve `data/raw/cauc_2017.csv` com `cod_ibge` e `inadimplente` (0/1) e rode `--de=2`.
- **Outras regras no corte.** O FPM-Interior muda de faixa em 50.941 habitantes, e as LDOs fixavam contrapartida menor até
  50 mil. O desenho supõe que nada disso mudou em 2018, o que não foi verificado nas LDOs de 2014 a 2018.
- **Contas descartadas.** Saem municípios-ano sem declaração, com valores zerados ou com razão despesa/receita fora de 0,5 a 2.
- **Vários desfechos.** São 14 na tabela principal; algum falso positivo é esperado.
- **Coleta nacional.** A LC 178 e as séries completas do Siconfi e da CGU estão no código, mas não foram executadas nesta versão.

## Testes

```bash
Rscript tests/testar.R       # leitura, estimador (viés e cobertura) e caminho completo com efeito conhecido
Rscript tests/extensoes.R    # bases incluídas e análises complementares
Rscript tests/banda_cv.R     # seleção de banda
Rscript tests/retomada.R     # retomada da coleta
```

Requerem `testthat`; o primeiro também precisa do programa `zip`.

## Fontes

Siconfi/Finbra e Resultado do Tesouro Nacional (STN), Transferegov, IBGE, TSE e Banco Central. Endereços, datas e hashes em
[`fontes_historicas.csv`](docs/fontes_historicas.csv), [`fontes_recentes.csv`](docs/fontes_recentes.csv) e
[`fontes_instrumentos_eleicoes.csv`](docs/fontes_instrumentos_eleicoes.csv). Variáveis em [`dicionario.md`](docs/dicionario.md).

## Autor

Luiz Mario Andrade Gomes da Silva
