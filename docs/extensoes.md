# Guia dos dados e das extensões

Edição de 19 de dezembro de 2026. A unidade usual é município e ano. Os arquivos CSV são UTF-8 com vírgula e ponto decimal. Células vazias representam ausência de informação. Os perfis gravam resultados em subpastas distintas de `outputs` e registram as versões de R e pacotes em `sessionInfo.txt`.

## Como atualizar

Execute na raiz do projeto, depois de extrair o ZIP. A coleta de um perfil e a análise offline são comandos independentes.

| Comando | Dados e operação |
|---|---|
| `Rscript run_all.R --perfil=atualizar` | Recria os agregados de população e IPCA, instrumentos, eleições, CAPAG e estimativas de 2026. Também guarda a planilha do Resultado do Tesouro Nacional. |
| `Rscript run_all.R --perfil=censo` | Reagrega os setores de 2022 com censobr, confere os totais com o SIDRA já incluído e atualiza as colunas censitárias da seção transversal. |
| `Rscript run_all.R --perfil=capag` | Atualiza a prévia da CAPAG e a população de 2026, mantendo as colunas censitárias. Requer readxl. |
| `Rscript run_all.R --perfil=siconfi` | Coleta as contas anuais e os relatórios do Executivo configurados em `extensoes.entes`. |
| `Rscript run_all.R --perfil=cgu` | Agrega por município, competência e tipo de transferência, com correspondência oficial SIAFI–IBGE. |
| `Rscript run_all.R --perfil=finbra` | Baixa os 15 arquivos Access e as fontes de população e IPCA, depois reconstrói o CSV em R. |
| `Rscript run_all.R --perfil=offline` | Recalcula os quatro estudos usando os CSVs em `data/base`. |

**Cache.** As coletas reutilizam os brutos em `data/raw`. Para buscar uma revisão da fonte, mova para outra pasta o arquivo bruto correspondente antes de executar o comando. O censobr mantém cache próprio. Guarde uma cópia de `data/base` antes de atualizar se quiser reproduzir exatamente esta edição. A atualização nacional pode exigir vários gigabytes temporários. CAPAG, RTN e IBGE 2026 têm versões fixas em `config.yml`. Confira as abas e colunas ao trocar a edição. Use a cópia distribuída como ponto de partida, pois os perfis Censo e CAPAG complementam um ao outro.

## Estudos e interpretação

### 1. FINBRA, LRF e transparência

O painel de 1998 a 2012 tem 83.342 linhas e 78.829 observações com totais fiscais positivos e população disponível. A chave `ibge6` corresponde a `cod_ibge %/% 10L`. Examine mudanças de território. Para a rubrica de arrecadação, o dado mede receita efetiva. As alíquotas não estão disponíveis neste painel. O déficit é a despesa menos a receita. Os resultados por habitante usam preços médios de 2012.

- O exercício do [art. 63, III, da LRF](https://www.planalto.gov.br/ccivil_03/leis/lcp/lcp101.htm) fixa a população de 2004, compara 2002–2004 com 2006–2008 e deixa 2005 de fora. O grupo de interesse tem menos de 50 mil habitantes. Investiga a transição do prazo de planejamento fiscal. A opção de usar a regra não é observada.
- O exercício da [LC 131](https://www.planalto.gov.br/ccivil_03/leis/lcp/lcp131.htm) fixa a população de 2010 e compara 2008–2010 com 2012. Exclui o ponto exato de 50 mil e o ano de transição de 2011. Há um único ano posterior completo de contraste na série. A adoção antecipada pode diluir a diferença.

O CSV histórico inclui os totais oficiais do IBGE e as parcelas de jovens de 2000 e 2010 obtidas pelo SIDRA. O perfil finbra usa mdbr e readxl para reconstruir o painel em R.

### 2. Convênios, CAUC e política local

O estudo principal preserva o desenho de 2018 do projeto original. O [Transferegov](https://api-publica.transferegov.gestao.gov.br/downloads/) fornece proposta, convênio e desembolso. A ligação usa ID da proposta e número do instrumento. A seleção usa natureza jurídica municipal, código IBGE válido e data de assinatura reconhecida. Ausência de instrumento ligado no painel é codificada como zero. Falhas de ligação podem afetar essa medida. O valor do repasse é o observado na extração e pode refletir alterações posteriores. O desembolso entra no ano do pagamento, independentemente da data da assinatura.

O perfil `convenios` cobre o primeiro estágio sem o filtro de contas do estudo principal. Nas extensões, os valores per capita usam o IPCA médio de 2025 como referência. O estudo principal usa 2019. A banda de 900 habitantes evita o limiar seguinte do FPM na população fixa. Nessa banda há apenas 5 municípios do lado tratado e 12 do outro lado no primeiro estágio. O estimador exige ao menos 10 por lado e variação suficiente. Campos vazios nessa situação indicam insuficiência de dados.

Os arquivos `politica_2016`, `politica_2020` e `politica_2024` comparam vencedores de eleições ordinárias consecutivas pelo identificador válido ou pelo nome normalizado. Homônimos e alterações de nome podem afetar o indicador. O número de partidos mede siglas com vereador eleito. Os CSVs guardam somente indicadores municipais. O perfil principal usa a eleição de 2016 e a composição etária de 2010.

### 3. Censo e cobertura recente

A planilha municipal de 2026 contém 5.571 unidades, incluindo Brasília e Fernando de Noronha. Há 5.570 códigos comuns no Censo 2022 e no SIDRA 4709. Boa Esperança do Norte não tem observação própria em 2022. A presença simultânea nas listas DCA, RGF e RREO da prévia da CAPAG e a RCL positiva selecionam 5.469 unidades. A presença nas listas não atesta adimplência. O recorte em 50 mil e 65 mil com população de 2026 é descritivo.

O [censobr](https://ipeagit.github.io/censobr/) fornece os agregados públicos de setores. Em `Basico`, soma-se V0001 por code_muni. Em `Pessoas`, entram apenas setores com os seis campos preenchidos. V01006 mede a população observada, V01031 a V01033 compõem o grupo de 0–14 anos e V01040 a V01041 formam o grupo de 60 anos ou mais. Os dois percentuais usam `n_idade` como denominador. A cobertura é a razão entre essa população e a do SIDRA. A omissão de setores pode afetar os percentuais.

### 4. Arcabouço fiscal e exposição municipal

A [LC 200/2023](https://www.planalto.gov.br/ccivil_03/leis/lcp/lcp200.htm) estabelece o regime federal. A análise municipal investiga um possível canal indireto. A exposição equivale à média anual de desembolsos do Transferegov por habitante em 2017–2019, em centenas de reais de 2025. Os instrumentos podem incluir verbas vinculadas e emendas. Essa medida aproxima a dependência de repasses. Não isola a parcela sujeita às restrições federais.

O painel compara 2021–2022 com 2024–2025. Exclui 2023, que tem população de 2022 marcada como aproximação em `pop_ipca`. O modelo usa efeitos fixos de município e ano, com erros agrupados por município. O coeficiente da interação mede quanto a mudança do desfecho varia por R$ 100 adicionais de exposição média por habitante. Cada desfecho exige observações nos quatro anos. A série de despesas correntes empenhadas vem da aba Datalake da CAPAG. O RTN é analisado separadamente. A tabela 1.1-A resume receitas, despesas e resultado primário do Governo Central. A série não permite auditar sozinha o cumprimento legal do teto.

**Leitura desta edição.** Em 5.474 municípios, a associação com a despesa corrente por habitante é de R$ 191,33 (erro-padrão de R$ 23,09). Com interações do período posterior com log da população de 2022, proporções de jovens e idosos e cobertura etária, passa a −R$ 3,64 (erro-padrão de R$ 22,08). A amostra é a mesma. Essa sensibilidade limita a interpretação. O placebo de 2022 também detecta uma diferença anterior na contagem de instrumentos. Não atribua essas variações causalmente ao arcabouço.

### 5. Pessoal, resultado primário e transferências

O perfil Siconfi coleta todos os municípios por padrão. Para um teste em Recife, defina `entes: [2611606]`. A coleta nacional é longa. Para focar em pessoal, use `anexos: [rgf]`. O RGF usa o terceiro quadrimestre ou, na ausência de linhas, o segundo semestre. As duas periodicidades não são somadas. O RREO usa o sexto bimestre. Para 2026, segundo quadrimestre ou primeiro semestre e quinto bimestre ficam em `parciais.csv`, sem DCA anual. Os leiautes de resultado primário antigo, com RPPS e sem RPPS ficam separados.

A despesa total com pessoal do Executivo é dividida pela RCL ajustada do próprio RGF. Prioriza-se a razão calculada antes de arredondar. O parâmetro de referência é 54% em 2021. Para os casos acima do limite, o código calcula uma trajetória indicativa de redução de um décimo do excesso inicial por ano, de 2023 a 2032, inspirada no [art. 15 da LC 178](https://www.planalto.gov.br/ccivil_03/leis/lcp/lcp178.htm). A trajetória não certifica conformidade jurídica. A comparação exploratória usa 2018–2020 e 2023–2025. As bandas são pontos percentuais. Despesas e déficit deste perfil estão em reais nominais. Variações no porte, inflação e regressão à média exigem cautela. Com um único ente não se estima uma descontinuidade.

Os três CSVs em `exemplos` trazem a coleta de Recife e as transferências municipais da CGU de outubro de 2024, 2025 e 2026. A categoria ampla de transferências legais, voluntárias e específicas não permite identificar sozinha a parcela discricionária. Examine códigos SIAFI sem correspondência antes de agregar.

## 6. Teto de gastos e análises posteriores às figuras

A [EC 95/2016](https://www.planalto.gov.br/ccivil_03/constituicao/emendas/emc/emc95.htm) fixou limites federais a partir de 2017. Os contrastes de scripts/teto_arcabouco.R medem a mudança em cada desfecho por R$ 100 por habitante a mais em desembolsos de 2014, usando preços de 2025. O ajuste considera o log da população de 2014 e a proporção de jovens em 2010. O ano-base da exposição fica de fora dos resultados. Comparam-se 2015–2016 e 2017–2019. Há um placebo de 2015 para 2016, um contraste limitado a 2017 e contrastes relativos a 2016. A pandemia fica fora da estimação principal.

Tanto no teto quanto no arcabouço, a tabela comparável estima a regressão da diferença das médias por município com erros robustos HC1. O painel balanceado por desfecho mantém a mesma amostra com e sem controles. A inclinação coincide com a do modelo com efeitos fixos e interação entre exposição e período posterior. As correções de graus de liberdade podem gerar pequenas diferenças nos erros-padrão. Os intervalos de 95% são individuais. A regressão à média, mudanças concomitantes em convênios, emendas e regras do CAUC, assim como tendências prévias, impedem atribuir causalidade ao contraste isolado.

A janela fiscal municipal é definida pela população de 2017, portanto sua seleção pode refletir mudanças posteriores à aprovação do teto. A cobertura nacional de instrumentos é estimada separadamente. O RTN separa 2017–2019 de 2020–2022, trata 2023 como transição e inclui apenas 2024 e 2025 completos no arcabouço. O agregado de janeiro a outubro de 2026 fica fora das médias.

## Verificação

Foram exercitados os dois caminhos de scripts/teto_arcabouco.R com os agregados nacionais reais e, em teste separado, com um painel fiscal simulado de 698 municípios e 4.886 linhas. Somente os resultados nacionais com dados reais foram incluídos. A coleta integral de todos os municípios do Siconfi e das 154 competências da CGU não foi executada nesta validação.
