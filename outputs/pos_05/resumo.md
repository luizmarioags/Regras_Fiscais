# Teto e arcabouço fiscal

As regras são federais. A análise municipal mede associação com exposição prévia aos desembolsos do Transferegov. Cada coeficiente mostra a mudança associada a R$ 100 adicionais por habitante de exposição a preços de 2025. A medida inclui recursos de naturezas distintas e não isola transferências discricionárias.

## Teto de gastos

Exposição de 2014. Comparam-se 2015–2016 e 2017–2019. O ajuste usa o log da população de 2014 e a parcela de jovens em 2010. O teste restrito a 2017 antecede a alteração do CAUC de 2018. A seleção da janela do CAUC usa população de 2017, já sob o teto. A análise nacional de instrumentos evita essa seleção.
Os indicadores fiscais municipais usam o painel local, em reais por habitante a preços do último ano da janela principal do CAUC.

## Arcabouço fiscal

Exposição média de 2017–2019. Comparam-se 2021–2022 e 2024–2025, excluindo a transição de 2023. O ajuste usa população, idade e cobertura etária de 2022. Os valores monetários nacionais usam reais de 2025 por habitante.

| Regra | Amostra | Desfecho | Ajuste | Municípios | Coef. | IC 95% | p |
|---|---|---|---|---:|---:|---:|---:|
| Teto | Brasil | Desembolsos por habitante | Não | 5563 | -17,137 | [-23,199, -11,075] | 0,000 |
| Teto | Brasil | Desembolsos por habitante | Sim | 5563 | -16,529 | [-22,854, -10,205] | 0,000 |
| Teto | Brasil | Instrumentos assinados | Não | 5563 | -0,052 | [-0,092, -0,013] | 0,010 |
| Teto | Brasil | Instrumentos assinados | Sim | 5563 | -0,033 | [-0,077, 0,011] | 0,144 |
| Teto | Janela do CAUC | Despesa por habitante | Não | 644 | 36,173 | [-31,567, 103,913] | 0,295 |
| Teto | Janela do CAUC | Despesa por habitante | Sim | 644 | 38,502 | [-34,269, 111,272] | 0,299 |
| Teto | Janela do CAUC | Investimento por habitante | Não | 644 | -22,118 | [-93,305, 49,069] | 0,542 |
| Teto | Janela do CAUC | Investimento por habitante | Sim | 644 | -17,520 | [-88,086, 53,047] | 0,626 |
| Teto | Janela do CAUC | Déficit por habitante | Não | 644 | -10,258 | [-121,532, 101,016] | 0,856 |
| Teto | Janela do CAUC | Déficit por habitante | Sim | 644 | 5,903 | [-105,612, 117,417] | 0,917 |
| Teto | Janela do CAUC | Hiato fiscal por habitante | Não | 644 | -47,071 | [-177,438, 83,295] | 0,479 |
| Teto | Janela do CAUC | Hiato fiscal por habitante | Sim | 644 | -38,928 | [-168,280, 90,423] | 0,555 |
| Arcabouço | Brasil | Despesa corrente por habitante | Não | 5474 | 191,330 | [146,056, 236,604] | 0,000 |
| Arcabouço | Brasil | Despesa corrente por habitante | Sim | 5474 | -3,636 | [-46,925, 39,653] | 0,869 |
| Arcabouço | Brasil | Desembolsos por habitante | Não | 5568 | 4,249 | [-6,315, 14,813] | 0,430 |
| Arcabouço | Brasil | Desembolsos por habitante | Sim | 5568 | 2,899 | [-8,565, 14,363] | 0,620 |
| Arcabouço | Brasil | Instrumentos assinados | Não | 5568 | -0,265 | [-0,318, -0,213] | 0,000 |
| Arcabouço | Brasil | Instrumentos assinados | Sim | 5568 | -0,101 | [-0,164, -0,039] | 0,001 |

O arquivo todos_os_contrastes.csv inclui o placebo anterior e as diferenças por ano. Cada regressão usa um painel balanceado por desfecho e erros robustos sobre uma diferença por município. Os intervalos são individuais. A existência de tendências anteriores ou sensibilidade aos controles limita a interpretação. Estas comparações não demonstram causalidade nem aferem o cumprimento legal do limite federal.

Série do RTN disponível em ../rtn. As médias por regime incluem apenas anos completos. Valores em milhões de reais de outubro de 2026.

A LRF, o primeiro estágio dos convênios e a cobertura recente estão nas pastas historico, convenios e recente.
