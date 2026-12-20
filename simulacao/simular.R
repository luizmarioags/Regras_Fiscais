# Gera arquivos brutos INVENTADOS, com os mesmos nomes e formatos das fontes, para testar
# o pacote sem internet. Os efeitos verdadeiros são conhecidos:
EFEITO_CONVENIOS <- 0.8   # convênios a mais por ano, abaixo do corte, depois da mudança
EFEITO_DEFICIT   <- 60    # R$ por habitante (a preços correntes)

br <- function(v) formatC(v, format = "f", digits = 2, decimal.mark = ",")

simular_dados <- function(cfg, efeito_convenios = EFEITO_CONVENIOS, efeito_deficit = EFEITO_DEFICIT, n = 900, semente = 1) {
  set.seed(semente); raw <- cfg$dir$raw; unlink(raw, recursive = TRUE)
  for (s in c("ibge", "finbra", "transferegov", "tse")) dir.create(file.path(raw, s), recursive = TRUE)
  corte <- cfg$desenho$corte; jan <- cfg$amostra$janela; anos <- cfg$anos
  # densidade decrescente; alguns municípios ficam fora da janela
  m <- data.table(cod_ibge = 1100000L + sort(sample(9e5, n)),
                  pop = round(corte * exp(runif(n)^1.5 * log(2.6) - log(1.8))))
  m[, `:=`(s = as.integer(pop <= corte), alfa = rnorm(.N, 0, 60), gama = rnorm(.N), tse = seq_len(.N) + 100L)]
  zipar <- function(dt, nome_csv, zip, enc = "UTF-8", ...) {
    f <- file.path(tempdir(), nome_csv); on.exit(unlink(f))
    fwrite(dt, f, sep = ";", encoding = if (enc == "UTF-8") "UTF-8" else "native", ...)
    if (enc != "UTF-8") { l <- readLines(f, encoding = "UTF-8"); con <- file(f, "wb"); writeLines(iconv(l, "UTF-8", enc), con, useBytes = TRUE); close(con) }
    old <- setwd(tempdir()); on.exit(setwd(old), add = TRUE, after = FALSE)
    prog <- Sys.getenv("R_ZIPCMD", "zip"); if (!nzchar(prog)) prog <- "zip"
    if (!nzchar(Sys.which(prog))) stop("A simulação precisa do programa `zip` (no Windows, vem com o Rtools).")
    utils::zip(zip, nome_csv, flags = "-q9X", zip = prog)
  }
  # IBGE
  ser <- lapply(seq_len(nrow(m)), function(i) list(
    localidade = list(id = as.character(m$cod_ibge[i]), nivel = list(id = "N6", nome = "Município"), nome = paste("Município", i, "- XX")),
    serie = as.list(setNames(as.character(round(m$pop[i] * 1.008^(anos - cfg$desenho$ano_populacao))), anos))))
  jsonlite::write_json(list(list(id = "9324", resultados = list(list(classificacoes = list(), series = ser)))),
                       file.path(raw, "ibge", "populacao.json"), auto_unbox = TRUE)
  mes <- as.vector(outer(sprintf("%02d", 1:12), anos, function(a, b) paste0(b, a)))
  jsonlite::write_json(list(list(id = "2266", resultados = list(list(classificacoes = list(), series = list(list(
    localidade = list(id = "1", nome = "Brasil"), serie = as.list(setNames(as.character(4000 * 1.004^seq_along(mes)), mes)))))))),
    file.path(raw, "ibge", "ipca.json"), auto_unbox = TRUE)
  # painel verdadeiro
  p <- CJ(cod_ibge = m$cod_ibge, ano = anos)[m, on = "cod_ibge"]
  p[, t := as.integer(ano > max(cfg$desenho$anos_pre))]
  p[, popt := round(pop * 1.008^(ano - cfg$desenho$ano_populacao))]
  p[, nconv := rpois(.N, exp(0.2 + 0.2 * gama - 0.1 * t) * 0.8 + efeito_convenios * s * t)]
  p[, rec := 3000 + 8 * (corte - pop) / 1000 + alfa * 3 + 60 * (ano - 2014) + rnorm(.N, 0, 90)]
  p[, def := 15 - 10 * s + rnorm(.N, 0, 110) + efeito_deficit * s * t]   # -10*s: confundidor fixo no tempo
  p[, desp := rec + def]
  # Finbra (layout do site do Siconfi, códigos antigos até 2017 e novos depois)
  gravar <- function(x, tipo, a) {
    f <- file.path(raw, "finbra", paste0(tipo, "_", a, ".csv"))
    cab <- c(paste0("Exercício: ", a), "Escopo: Municípios", paste0("Tabela: ", tipo, " (SIMULADA)"))
    corpo <- x[, paste(paste0("Prefeitura ", cod_ibge), cod_ibge, "XX", popt, coluna, conta, "id", br(valor), sep = ";")]
    con <- file(f, "wb"); writeLines(iconv(c(cab, "Instituição;Cod.IBGE;UF;População;Coluna;Conta;Identificador da Conta;Valor", corpo),
                                           "UTF-8", "latin1"), con, useBytes = TRUE); close(con)
  }
  for (a in anos) {
    q <- p[ano == a]; novo <- a >= 2018
    q <- q[runif(.N) > 0.04]                         # não declarantes
    z <- function(conta, v, col = "Receitas Brutas Realizadas") q[, .(cod_ibge, popt, coluna = col, conta = conta, valor = v)]
    R <- with(q, rec * popt); fundeb <- 0.08 * R
    cod <- if (novo) c(iptu = "1.1.1.8.01.1.0", iss = "1.1.1.8.02.3.0", fpm = "1.7.1.8.01.2.0") else
                     c(iptu = "1.1.1.2.02.00.00", iss = "1.1.1.3.05.00.00", fpm = "1.7.2.1.01.02.00")
    sf <- if (novo) c(".0.0.00.0.0") else ".0.0.00.00.00"; sf2 <- if (novo) ".0.00.0.0" else ".0.00.00.00"
    gravar(rbind(
      z("Total Receitas", R + fundeb),
      z(paste0("1.0", sf, " - Receitas Correntes"), .93 * R + fundeb),
      z(paste0("1.0", sf, " - Receitas Correntes"), fundeb, "Deduções - FUNDEB"),
      z(paste0("1.1.0", sf2, " - Receita Tributária"), .12 * R),
      z(paste0(cod[["iptu"]], " - Imposto sobre a Propriedade Predial e Territorial Urbana"), .03 * R),
      z(paste0(cod[["iss"]], " - Imposto sobre Serviços de Qualquer Natureza"), .05 * R),
      z(paste0("1.7.0", sf2, " - Transferências Correntes"), .7 * R + fundeb),
      z(paste0("1.7.0", sf2, " - Transferências Correntes"), fundeb, "Deduções - FUNDEB"),
      z(paste0(cod[["fpm"]], " - Cota-Parte do Fundo de Participação dos Municípios"), .25 * R),
      z(paste0("2.0", sf, " - Receitas de Capital"), .05 * R),
      z(paste0("2.1.0", sf2, " - Operações de Crédito"), .01 * R),
      z(paste0("2.4.0", sf2, " - Transferências de Capital"), .03 * R),
      z(paste0("7.0", sf, " - Receitas Correntes Intraorçamentárias"), .02 * R)), "receitas", a)
    G <- with(q, desp * popt); e <- "Despesas Empenhadas"
    gravar(rbind(
      z("Total Despesas", G, e), z("3.0.00.00.00 - Despesas Correntes", .9 * G, e), z("3.0.00.00.00 - Despesas Correntes", .85 * G, "Despesas Pagas"),
      z("3.1.00.00.00 - Pessoal e Encargos Sociais", .5 * G, e), z("3.2.00.00.00 - Juros e Encargos da Dívida", .003 * G, e),
      z("4.0.00.00.00 - Despesas de Capital", .1 * G, e), z("4.4.00.00.00 - Investimentos", .085 * G, e),
      z("4.6.00.00.00 - Amortização da Dívida", .012 * G, e)), "despesas", a)
  }
  # Transferegov
  cv <- p[rep(seq_len(.N), nconv), .(cod_ibge, ano)]; cv[, id := 1e5 + .I]
  cv[, v := round(rgamma(.N, 2, scale = 2.5e5), 2)]
  zipar(rbind(cv[, .(ID_PROPOSTA = id, UF_PROPONENTE = "XX", COD_MUNIC_IBGE = cod_ibge, NATUREZA_JURIDICA = "Administração Pública Municipal")],
              data.table(ID_PROPOSTA = 1:50, UF_PROPONENTE = "XX", COD_MUNIC_IBGE = m$cod_ibge[1:50], NATUREZA_JURIDICA = "Organização da Sociedade Civil")),
        "siconv_proposta.csv", file.path(raw, "transferegov", "siconv_proposta.csv.zip"), quote = TRUE)
  cv[, nr := 8e5 + .I]
  zipar(rbind(cv[, .(NR_CONVENIO = nr, ID_PROPOSTA = id, DIA_ASSIN_CONV = sprintf("%02d/%02d/%d", sample(28, .N, TRUE), sample(12, .N, TRUE), ano), VL_REPASSE_CONV = br(v))],
              data.table(NR_CONVENIO = 1:50, ID_PROPOSTA = 1:50, DIA_ASSIN_CONV = "01/03/2018", VL_REPASSE_CONV = "999999999,00")),
        "siconv_convenio.csv", file.path(raw, "transferegov", "siconv_convenio.csv.zip"), quote = TRUE)
  zipar(cv[ano < max(anos), .(NR_CONVENIO = nr, ANO_DESEMBOLSO = ano + 1L, VL_DESEMBOLSADO = br(v * .4))],
        "siconv_desembolso.csv", file.path(raw, "transferegov", "siconv_desembolso.csv.zip"), quote = TRUE)
  # TSE
  fwrite(m[, .(codigo_tse = tse, uf = "XX", nome_municipio = "X", capital = 0, codigo_ibge = cod_ibge)], file.path(raw, "tse", "tse_ibge.csv"))
  reel <- runif(n) < .35
  cand <- function(a) rbind(
    m[, .(SG_UE = sprintf("%05d", tse), CD_CARGO = "11", NM_CANDIDATO = paste("PREFEITO", if (a == 2012) tse else fifelse(reel, tse, tse + 5000L)),
          NR_CPF_CANDIDATO = sprintf("%011d", if (a == 2012) tse else fifelse(reel, tse, tse + 5000L)), SG_PARTIDO = "AA", DS_SIT_TOT_TURNO = "ELEITO", NM_TIPO_ELEICAO = "ELEIÇÃO ORDINÁRIA")],
    m[rep(seq_len(n), each = 13), .(SG_UE = sprintf("%05d", tse), CD_CARGO = "13", NM_CANDIDATO = "VEREADOR", NR_CPF_CANDIDATO = "-4",
          SG_PARTIDO = paste0("P", sample(14, .N, TRUE)), DS_SIT_TOT_TURNO = "ELEITO POR MÉDIA", NM_TIPO_ELEICAO = "ELEIÇÃO ORDINÁRIA")])
  for (a in c(2012, 2016)) zipar(cand(a), sprintf("consulta_cand_%d_BRASIL.csv", a), file.path(raw, "tse", sprintf("consulta_cand_%d.zip", a)), enc = "latin1", quote = TRUE)
  msg("Dados simulados em ", raw)
}
