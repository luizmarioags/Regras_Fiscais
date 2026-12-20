# Gráficos de descontinuidade

Leia graficos_rdd.pdf. As imagens estão em png. Em pontos.csv e retas_e_intervalos.csv, x é a distância ao corte. O lado 1 está à esquerda e o 2 à direita. Os círculos vazados são as previsões no corte.

## Séries mensais

O RTN está em bilhões de reais de outubro de 2026. A posição zero fica entre dezembro e janeiro. Os pontos são observações mensais descontado o componente sazonal estimado, centrado na média dos doze meses. Cada par federal compartilha a escala vertical. As regressões incluem tendência linear, indicador de pós, interação e efeitos fixos de mês do ano. As bandas são pontuais. Erros Newey–West com kernel de Bartlett, três defasagens e correção de graus de liberdade. O arquivo sensibilidade_tempo.csv também traz janelas de 18 e 30 meses, seis defasagens e versões sem ajuste sazonal. A janela de 30 meses inclui parte de 2026 para o arcabouço.
O corte marca o início do exercício orçamentário. A janela de 2024 inclui a transição de 2023. A quebra observada pode refletir outros choques, antecipação, calendário de pagamentos e reversão de valores atípicos. Não é uma estimativa causal isolada da regra nem uma auditoria dos limites legais.

## Municípios

Amostra balanceada por desfecho. Cada ponto representa as médias de x e do desfecho em uma de dez faixas por lado. A regressão usa as observações originais e peso uniforme na janela. As retas são separadas no corte. O salto da variação é o salto posterior menos o anterior. A incerteza vem da covariância conjunta agrupada por município. A amostra das contas locais pode diferir da tabela do passo 3, que usa filtros e winsorização próprios. A próxima faixa do FPM em 50.941 habitantes está dentro da janela ampla. Verifique a sensibilidade às bandas estreitas antes de atribuir efeitos.
Na LC 178, o gasto inicial define o grupo. Regressão à média, arredondamentos e seleção exigem cautela. São exigidos ao menos dez municípios por lado e variação suficiente.

## Cobertura nesta execução

LC 178 depende de outputs/siconfi/anuais.csv, sem dados suficientes nesta execução.

## Referências

- https://www.planalto.gov.br/ccivil_03/constituicao/emendas/emc/emc95.htm
- https://www.planalto.gov.br/ccivil_03/leis/lcp/lcp200.htm
- https://www.nber.org/papers/w23602
- https://www.tesourotransparente.gov.br/ckan/dataset/ab56485b-9c40-4efb-8563-9ce3e1973c4b/resource/527ccdb1-3059-42f3-bf23-b5e3ab4c6dc6/download/seriehistoricaout26.xlsx
