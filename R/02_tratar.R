# Passo 2: lê os dados brutos e monta o painel município-ano.

# --- contas (Siconfi) --------------------------------------------------------

# O Finbra baixado pelo site tem linhas de cabeçalho antes da tabela.
ler_finbra <- function(arq) {
  if (grepl("\\.zip$", arq, ignore.case = TRUE)) {
    tmp <- tempfile("fin"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE))
    n <- grep("\\.csv$", utils::unzip(arq, list = TRUE)$Name, value = TRUE, ignore.case = TRUE)
    if (!length(n)) stop("Sem CSV em ", arq)
    utils::unzip(arq, files = n[1], exdir = tmp, junkpaths = TRUE)
    arq <- file.path(tmp, basename(n[1]))
  }
  topo <- iconv(readLines(arq, n = 20, warn = FALSE), "latin1", "UTF-8")
  ini <- grep("Cod\\.?\\s*IBGE", topo, ignore.case = TRUE)[1]
  if (is.na(ini)) stop("Não achei o cabeçalho (Cod.IBGE) em ", arq)
  dt <- fread(arq, sep = ";", skip = ini - 1, encoding = "Latin-1", header = TRUE,
              colClasses = "character")
  setnames(dt, normalizar(names(dt)))
  setnames(dt, c("cod ibge", "identificador da conta"), c("cod_ibge", "cod_conta"),
           skip_absent = TRUE)
  exigir_colunas(dt, c("cod_ibge", "coluna", "conta", "valor"), basename(arq))
  if (!"cod_conta" %in% names(dt)) dt[, cod_conta := ""]
  dt[, .(cod_ibge = as.integer(cod_ibge), coluna, cod_conta, conta, valor = num_br(valor))]
}

ler_dca <- function(cfg, ano, anexo, ids) {
  arqs <- caminho_dca(cfg, ano, ids, anexo); arqs <- arqs[file.exists(arqs)]
  rbindlist(lapply(arqs, function(a) {
    x <- ler_consulta(a)
    if (!nrow(x)) return(NULL)
    exigir_colunas(x, c("cod_ibge", "coluna", "conta", "valor"), basename(a))
    if (!"cod_conta" %in% names(x)) x[, cod_conta := ""]
    x[, .(cod_ibge = as.integer(cod_ibge), coluna, cod_conta, conta, valor = num_br(valor))]
  }))
}

# "1.7.2.1.01.02.00 - Cota-Parte..." -> "17210102" (zeros finais caem).
# Os dois primeiros dígitos têm o mesmo sentido antes e depois do ementário de 2018.
raiz_conta <- function(conta, cod_conta = "") {
  cod <- regmatches(conta, regexpr("^\\s*[0-9]+(\\.[0-9]+)+", conta))
  out <- rep(NA_character_, length(conta))
  out[grepl("^\\s*[0-9]+(\\.[0-9]+)+", conta)] <- cod
  alt <- gsub("^[A-Za-z]+", "", cod_conta)
  usa <- is.na(out) & grepl("^[0-9]+(\\.[0-9]+)+$", alt)
  out[usa] <- rep_len(alt, length(conta))[usa]
  sub("0+$", "", gsub("[^0-9]", "", out))
}

receitas_mun <- function(x) {
  x <- copy(x); x[, `:=`(r = raiz_conta(conta, cod_conta), d = normalizar(conta), k = normalizar(coluna))]
  x[, bruta := grepl("^receitas (brutas )?realizadas", k)][, deduz := grepl("deduc", k)]
  if (!any(x$bruta)) stop("Coluna de receitas realizadas não encontrada. Há: ",
                          paste(unique(x$coluna), collapse = " | "))
  # uma linha por conta, líquida de deduções
  y <- x[bruta | deduz, .(v = max(c(valor[bruta], 0), na.rm = TRUE) -
                             sum(abs(valor[deduz]), na.rm = TRUE),
                          bruto = max(c(valor[bruta], 0), na.rm = TRUE)),
         by = .(cod_ibge, r, d)]
  um <- function(v, sel) if (any(sel)) max(v[sel]) else 0
  y[, .(
    rec_correntes   = um(v, r %in% "1"),  rec_capital = um(v, r %in% "2"),
    rec_intra       = um(v, r %in% "7") + um(v, r %in% "8"),
    tributos        = um(v, r %in% "11"),
    transf          = um(v, r %in% "17") + um(v, r %in% "24"),
    op_credito      = um(v, r %in% "21"),
    iptu = um(v, grepl("propriedade predial e territorial urbana", d) & !grepl("divida ativa|multas", d)),
    iss  = um(v, grepl("impostos? sobre servicos de qualquer natureza", d) & !grepl("divida ativa|multas", d)),
    fpm  = um(bruto, grepl("cota parte do fundo de participacao d[eo]s? municipios", d))
  ), by = cod_ibge][, receita := rec_correntes + rec_capital + rec_intra][]
}

despesas_mun <- function(x) {
  x <- copy(x); x[, `:=`(r = raiz_conta(conta, cod_conta), k = normalizar(coluna))]
  x <- x[k == "despesas empenhadas"]
  if (!nrow(x)) stop("Coluna 'Despesas Empenhadas' não encontrada.")
  um <- function(v, sel) if (any(sel)) max(v[sel], na.rm = TRUE) else 0
  x[, .(desp_correntes = um(valor, r %in% "3"), desp_capital = um(valor, r %in% "4"),
        pessoal = um(valor, r %in% "31"), juros = um(valor, r %in% "32"),
        investimento = um(valor, r %in% "44"), amortizacao = um(valor, r %in% "46")),
    by = cod_ibge][, despesa := desp_correntes + desp_capital][]
}

montar_contas <- function(cfg, ids) {
  rbindlist(lapply(cfg$anos, function(a) {
    ler <- function(tipo, anexo) {
      f <- arquivo_finbra(cfg, tipo, a)
      x <- if (!is.na(f) && cfg$download$fonte_contas != "api") ler_finbra(f) else ler_dca(cfg, a, anexo, ids)
      if (!nrow(x)) stop("Sem contas de ", tipo, " para ", a, ". Rode o passo 1.")
      x[cod_ibge %in% ids]
    }
    merge(receitas_mun(ler("receitas", "I-C")), despesas_mun(ler("despesas", "I-D")),
          by = "cod_ibge")[, ano := a][]
  }))
}

# --- convênios (Transferegov) -----------------------------------------------

montar_convenios <- function(cfg, ids) {
  ler <- function(nome, cols) {
    arqs <- file.path(cfg$dir$raw, "transferegov", paste0(nome, c(".zip", ".csv.zip")))
    f <- arqs[file.exists(arqs)][1]
    if (is.na(f)) stop("Falta o ZIP do Transferegov para ", nome)
    x <- ler_zip(f, sep = ";", select = cols,
                 encoding = "UTF-8", colClasses = "character", quote = "\"")
    setnames(x, toupper(gsub("[^A-Za-z0-9_]", "", sem_acento(names(x)))))
    exigir_colunas(x, cols, nome); x[, ..cols]
  }
  prop <- ler("siconv_proposta", c("ID_PROPOSTA", "COD_MUNIC_IBGE", "NATUREZA_JURIDICA"))
  prop <- prop[grepl("municipal", normalizar(NATUREZA_JURIDICA))]
  # o código às vezes vem com 6 dígitos (sem o verificador)
  chave <- c(setNames(ids, ids), setNames(ids, ids %/% 10))
  prop[, cod_ibge := unname(chave[trimws(COD_MUNIC_IBGE)])]
  prop <- unique(prop[!is.na(cod_ibge), .(ID_PROPOSTA, cod_ibge)])
  conv <- ler("siconv_convenio", c("NR_CONVENIO", "ID_PROPOSTA", "DIA_ASSIN_CONV", "VL_REPASSE_CONV"))
  conv[, data := as.IDate(DIA_ASSIN_CONV, "%d/%m/%Y")]
  if (!any(!is.na(conv$data))) stop("Datas de assinatura não reconhecidas")
  conv <- unique(conv[!is.na(data)], by = "NR_CONVENIO")
  conv <- merge(conv, prop, by = "ID_PROPOSTA")
  if (!nrow(conv)) stop("Nenhum instrumento foi ligado aos códigos IBGE. Verifique a fonte.")
  ass <- conv[, .(n_convenios = .N, vl_convenios = sum(num_br(VL_REPASSE_CONV), na.rm = TRUE)),
              by = .(cod_ibge, ano = year(data))]
  des <- ler("siconv_desembolso", c("NR_CONVENIO", "ANO_DESEMBOLSO", "VL_DESEMBOLSADO"))
  des <- merge(des, conv[, .(NR_CONVENIO, cod_ibge)], by = "NR_CONVENIO")
  des <- des[, .(vl_desembolso = sum(num_br(VL_DESEMBOLSADO), na.rm = TRUE)),
             by = .(cod_ibge, ano = as.integer(ANO_DESEMBOLSO))]
  x <- merge(CJ(cod_ibge = ids, ano = cfg$anos), ass, by = c("cod_ibge", "ano"), all.x = TRUE)
  x <- merge(x, des, by = c("cod_ibge", "ano"), all.x = TRUE)
  if (!nrow(des)) stop("Não há desembolsos ligados. Confira a junção e o formato dos dados.")
  # Ausência de instrumento na extração completa é codificada como zero.
  for (v in c("n_convenios", "vl_convenios", "vl_desembolso")) set(x, which(is.na(x[[v]])), v, 0)
  x[, algum_convenio := as.numeric(n_convenios > 0)][]
}

# --- política local (TSE) ----------------------------------------------------

montar_politica <- function(cfg, ids, pleito = 2016L) {
  d <- file.path(cfg$dir$raw, "tse")
  arqs <- file.path(d, c(sprintf("consulta_cand_%d.zip", c(pleito-4L, pleito)), "municipio_tse_ibge.zip"))
  if (!file.exists(arqs[3])) arqs[3] <- file.path(d, "tse_ibge.csv")
  if (!all(file.exists(arqs))) return(NULL)
  ler <- function(f) {
    campos <- c("SG_UE", "CD_CARGO", "NM_CANDIDATO", "NR_CPF_CANDIDATO", "SG_PARTIDO",
                "DS_SIT_TOT_TURNO", "NM_TIPO_ELEICAO")
    x <- ler_zip(f, select = campos, padrao = "\\.csv$", preferir = "BRASIL", sep = ";", encoding = "Latin-1",
                 colClasses = "character", quote = "\"")
    exigir_colunas(x, c("SG_UE", "CD_CARGO", "NM_CANDIDATO", "NR_CPF_CANDIDATO", "SG_PARTIDO",
                        "DS_SIT_TOT_TURNO", "NM_TIPO_ELEICAO"), basename(f))
    x <- x[grepl("ordinaria", normalizar(NM_TIPO_ELEICAO))]
    s <- normalizar(x$DS_SIT_TOT_TURNO)
    x[s %in% c("eleito", "eleito por qp", "eleito por media", "media")]
  }
  if (endsWith(arqs[3], ".zip")) {
    cw <- ler_zip(arqs[3], sep = ";", encoding = "Latin-1", colClasses = "character")
    setnames(cw, c("CD_MUNICIPIO_TSE", "CD_MUNICIPIO_IBGE"), c("codigo_tse", "codigo_ibge"))
  } else cw <- fread(arqs[3])
  exigir_colunas(cw, c("codigo_tse", "codigo_ibge"), "TSE e IBGE")
  cw <- unique(cw[, .(codigo_tse = as.integer(codigo_tse), codigo_ibge = as.integer(codigo_ibge))])
  cw <- cw[!is.na(codigo_tse) & !is.na(codigo_ibge) & codigo_ibge %in% ids]
  if (anyDuplicated(cw$codigo_tse)) stop("Correspondência TSE ambígua")
  e12 <- ler(arqs[1]); e16 <- ler(arqs[2])
  pref <- function(x) unique(x[CD_CARGO == "11", .(tse = as.integer(SG_UE),
      cpf = fifelse(grepl("^[0-9]{11}$", NR_CPF_CANDIDATO) & NR_CPF_CANDIDATO != "00000000000", NR_CPF_CANDIDATO, NA_character_),
      nome = normalizar(NM_CANDIDATO))], by = "tse")
  p <- merge(pref(e12), pref(e16), by = "tse", suffixes = c("12", "16"), all.y = TRUE)
  # Proxy de reeleição em pleitos consecutivos. CPF mascarado requer nome.
  p[, limite_mandato := as.numeric(fcoalesce(cpf12 == cpf16, nome12 == nome16))]
  ver <- e16[CD_CARGO == "13", .(n_partidos = uniqueN(SG_PARTIDO)), by = .(tse = as.integer(SG_UE))]
  x <- merge(merge(p[, .(tse, limite_mandato)], ver, by = "tse", all = TRUE),
             cw[, .(tse = as.integer(codigo_tse), cod_ibge = as.integer(codigo_ibge))], by = "tse")
  x[cod_ibge %in% ids, .(cod_ibge, limite_mandato, n_partidos)]
}

# --- painel ------------------------------------------------------------------

passo_tratar <- function(cfg) {
  ids <- municipios_janela(cfg)
  msg("Tratamento: ", length(ids), " municípios na janela")
  pop <- pop_principal(cfg)
  pop[, `:=`(cod_ibge = as.integer(id), ano = as.integer(periodo))]
  pop <- pop[cod_ibge %in% ids]
  if(usar_agregados(cfg)) {
    ipca <- unique(ler_base("pop_ipca")[ano %in% cfg$anos,.(ano,ipca)])
  } else {
    ipca <- ler_agregado_ibge(file.path(cfg$dir$raw, "ibge", "ipca.json"))
    ipca <- ipca[, .(ipca = mean(valor)), by = .(ano = as.integer(substr(periodo, 1, 4)))]
  }
  base_pc <- max(cfg$desenho$anos_pos)
  ipca[, deflator := ipca[ano == base_pc] / ipca]

  dt <- merge(pop[, .(cod_ibge, municipio = nome, ano, pop = valor)],
              pop[ano == cfg$desenho$ano_populacao, .(cod_ibge, pop_base = valor)], by = "cod_ibge")
  dt <- merge(dt, ipca[, .(ano, deflator)], by = "ano")
  dt <- merge(dt, montar_contas(cfg, ids), by = c("cod_ibge", "ano"), all.x = TRUE)
  inst <- if(usar_agregados(cfg)) ler_base("instrumentos")[cod_ibge %in% ids & ano %in% cfg$anos] else montar_convenios(cfg, ids)
  if(anyDuplicated(inst,by=c("cod_ibge","ano")) || nrow(inst)!=length(ids)*length(cfg$anos))
    stop("Painel de instrumentos incompleto ou com duplicatas.")
  dt <- merge(dt, inst, by = c("cod_ibge", "ano"), all.x = TRUE)

  # contas zeradas ou com receita e despesa incompatíveis são erro de declaração
  dt[, conta_valida := !is.na(despesa) & !is.na(receita) & receita > 0 & despesa > 0 &
       rec_correntes > 0 & desp_correntes > 0 & between(despesa / receita, 0.5, 2)]
  cont <- c("receita", "despesa", "rec_correntes", "rec_capital", "rec_intra", "tributos", "transf",
            "op_credito", "iptu", "iss", "fpm", "desp_correntes", "desp_capital", "pessoal", "juros",
            "investimento", "amortizacao")
  dt[, (cont) := lapply(.SD, function(v) fifelse(conta_valida, v, NA_real_)), .SDcols = cont]
  dt[, deficit := despesa - receita]
  dt[, deficit_fin := (despesa - amortizacao) - (receita - op_credito)]
  dt[, hiato := (despesa - juros - amortizacao) - (receita - transf)]
  # reais por habitante, a preços do último ano do período principal
  vals <- c(cont, "deficit", "deficit_fin", "hiato", "vl_convenios", "vl_desembolso")
  dt[, (paste0(vals, "_pc")) := lapply(.SD, function(v) v * deflator / pop), .SDcols = vals]

  dt[, `:=`(x = pop_base - cfg$desenho$corte, s = as.integer(pop_base <= cfg$desenho$corte),
            pos = as.integer(ano %in% c(cfg$desenho$anos_pos, cfg$desenho$anos_extensao)))]
  pol <- if (isTRUE(cfg$download$baixar_tse)) {
    if(usar_agregados(cfg)) ler_base("politica_2016") else montar_politica(cfg, ids)
  }
  if (!is.null(pol)) dt <- merge(dt, pol, by = "cod_ibge", all.x = TRUE)
  # Composição demográfica prévia. O Censo 2022 seria posterior à mudança.
  if (!cfg$simulado && file.exists(base_csv("painel_finbra_ibge"))) {
    jovens <- ler_base("painel_finbra_ibge")[ano==2010,.(ibge6,pct_0_14_2010=pct_0_14)]
    dt[, ibge6:=cod_ibge %/% 10L]
    dt <- merge(dt,jovens,by="ibge6",all.x=TRUE)
  }
  f <- file.path(cfg$dir$raw, "cauc_2017.csv")            # opcional, ver README
  if (file.exists(f)) {
    ca <- fread(f); exigir_colunas(ca, c("cod_ibge", "inadimplente"), "cauc_2017.csv")
    dt <- merge(dt, ca[, .(cod_ibge = as.integer(cod_ibge), inadimplente)], by = "cod_ibge", all.x = TRUE)
  }
  setorder(dt, cod_ibge, ano)
  if (anyDuplicated(dt, by = c("cod_ibge", "ano"))) stop("Painel com município-ano repetido.")

  cob <- dt[, .(municipios = .N, com_contas_validas = sum(conta_valida, na.rm = TRUE),
                soma_receita_mi = sum(receita, na.rm = TRUE) / 1e6,
                convenios = sum(n_convenios)), by = .(ano, abaixo_do_corte = s)][order(ano, -abaixo_do_corte)]
  fwrite(cob, file.path(cfg$dir$tabelas, "t0_cobertura.csv"))
  # Se o nome ou o código de uma conta mudar na fonte, ela some em alguns anos e não em outros.
  chk <- c("rec_correntes", "tributos", "iptu", "iss", "transf", "fpm", "pessoal", "investimento", "amortizacao")
  dia <- melt(dt[conta_valida == TRUE, lapply(.SD, function(v) mean(v > 0)), by = ano, .SDcols = chk],
              id.vars = "ano", variable.name = "conta", value.name = "parcela_positiva")
  fwrite(dia, file.path(cfg$dir$tabelas, "t0_diagnostico_contas.csv"))
  ruim <- dia[parcela_positiva < 0.7]
  if (nrow(ruim)) warning("Contas ausentes em mais de 30% dos municípios: ",
      paste(ruim$conta, ruim$ano, collapse = ", "), ". Confira os nomes em R/02_tratar.R antes de usar.",
      call. = FALSE, immediate. = TRUE)
  inv <- dt[, .(v = mean(conta_valida)), by = ano][v < 0.7]
  if (nrow(inv)) warning("Menos de 70% dos municípios com contas válidas em: ", paste(inv$ano, collapse = ", "),
                         call. = FALSE, immediate. = TRUE)
  fwrite(dt, file.path(cfg$dir$proc, "painel.csv"))
  msg("Painel: ", nrow(dt), " linhas, ", round(100 * mean(dt$conta_valida)), "% com contas válidas")
  invisible(dt)
}
