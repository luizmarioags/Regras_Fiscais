# Passo 1: baixa os dados brutos para data/raw. Tudo fica em cache: rodar de novo
# continua de onde parou.

baixar_ibge <- function(cfg) {
  u <- cfg$download$urls$ibge; d <- file.path(cfg$dir$raw, "ibge"); t <- cfg$download$tentativas
  msg("IBGE: estimativas de população (tabela 6579)")
  baixar(sprintf("%s/6579/periodos/%s/variaveis/9324?localidades=N6%%5Ball%%5D", u,
                 paste(cfg$anos, collapse = "%7C")),
         file.path(d, "populacao.json"), t)
  msg("IBGE: IPCA, número-índice (tabela 1737)")
  baixar(sprintf("%s/1737/periodos/%d01-%d12/variaveis/2266?localidades=N1%%5Ball%%5D", u,
                 min(cfg$anos), max(cfg$anos)),
         file.path(d, "ipca.json"), t)
}

# Contas anuais. Duas rotas:
#  finbra: arquivos baixados à mão no site do Siconfi (14 arquivos na configuração padrão)
#  api:    uma chamada por município, ano e anexo (horas, sem intervenção)
arquivo_finbra <- function(cfg, tipo, ano) {
  f <- file.path(cfg$dir$raw, "finbra", paste0(tipo, "_", ano, c(".zip", ".csv")))
  f <- f[file.exists(f)]
  if (length(f)) f[1] else NA_character_
}

caminho_dca <- function(cfg, ano, ente, anexo)
  arquivo_consulta(file.path(cfg$dir$raw, "dca", ano, paste0(ente, "_", gsub("[^A-Z]", "", anexo), ".rds")))

baixar_dca <- function(cfg, ano, ente, anexo) {
  dest <- caminho_dca(cfg, ano, ente, anexo)
  if (file.exists(dest) && !(isTRUE(cfg$rever) && consulta_vazia(dest))) return(FALSE)
  itens <- list(); offset <- 0
  repeat {
    url <- sprintf("%s/dca?an_exercicio=%d&no_anexo=%s&id_ente=%d%s",
                   cfg$download$urls$siconfi, ano,
                   utils::URLencode(paste0("DCA-Anexo ", anexo), reserved = TRUE), ente, if(offset==0) "" else paste0("&offset=", offset))
    tmp <- tempfile(fileext = ".json")
    baixar(url, tmp, cfg$download$tentativas, timeout = 120)
    j <- jsonlite::fromJSON(tmp); unlink(tmp)
    if (is.null(j$items)) stop("Resposta inesperada da API do Siconfi: ", url)
    if (length(j$items) && NROW(j$items)) {
      z <- as.data.table(j$items)
      exigir_colunas(z,c("cod_ibge","exercicio","anexo","conta","coluna","valor"),url)
      if (!all(z$cod_ibge==ente & z$exercicio==ano & z$anexo==paste0("DCA-Anexo ",anexo)))
        stop("A DCA devolveu outro ente, exercício ou anexo.")
      itens[[length(itens)+1L]] <- z
    }
    Sys.sleep(cfg$download$intervalo_api)
    if (!isTRUE(j$hasMore)) break
    if (!isTRUE(j$limit > 0)) stop("Paginação inválida na DCA.")
    offset <- offset + j$limit
  }
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  # Uma resposta vazia não prova ausência de declaração. Reconsultar com --rever-vazios.
  gravar_itens(itens, dest)
  TRUE
}

baixar_contas <- function(cfg) {
  anos <- cfg$anos; fonte <- cfg$download$fonte_contas
  tem <- !is.na(vapply(anos, function(a) arquivo_finbra(cfg, "receitas", a), "")) &
         !is.na(vapply(anos, function(a) arquivo_finbra(cfg, "despesas", a), ""))
  if (fonte == "finbra" && !all(tem))
    stop("Faltam arquivos do Finbra em data/raw/finbra para: ",
         paste(anos[!tem], collapse = ", "), ". Veja o README.")
  if (any(tem)) msg("Finbra: usando arquivos locais para ", paste(anos[tem], collapse = ", "))
  faltam <- if (fonte == "api") anos else anos[!tem]
  if (!length(faltam)) return(invisible())
  ids <- municipios_janela(cfg)
  fila <- CJ(ano = faltam, ente = ids, anexo = c("I-C", "I-D"))
  fila[, destino := caminho_dca(cfg, ano, ente, anexo)]
  fila <- fila[!file.exists(destino) | (isTRUE(cfg$rever) & consulta_vazia(destino))]
  msg(sprintf("Siconfi: %d municípios, %d chamadas pendentes, no mínimo %.1f h", length(ids),
              nrow(fila), nrow(fila) * cfg$download$intervalo_api / 3600))
  falhas <- character()
  for (i in seq_len(nrow(fila))) {
    r <- tryCatch(baixar_dca(cfg, fila$ano[i], fila$ente[i], fila$anexo[i]), error = identity)
    if (inherits(r, "error")) {
      falhas <- c(falhas, paste(fila$ano[i], fila$ente[i], fila$anexo[i], conditionMessage(r)))
      if (length(falhas) >= 10 && length(falhas) == i)
        stop("As 10 primeiras chamadas à API falharam. Última: ", tail(falhas, 1))
    }
    if (i==1L || i %% 50 == 0 || i==nrow(fila)) {
      msg("DCA • ",i," de ",nrow(fila))
      fwrite(data.table(processadas=i,pendentes_no_inicio=nrow(fila),falhas=length(falhas)),file.path(cfg$dir$out,"progresso_dca.csv"))
    }
  }
  dir.create(file.path(cfg$dir$raw, "dca"), recursive = TRUE, showWarnings = FALSE)
  arq <- file.path(cfg$dir$raw, "dca", "falhas.txt")
  if (length(falhas)) {
    writeLines(falhas, arq)
    stop(length(falhas), " chamadas falharam (lista em ", arq, "). Rode de novo para completar.")
  }
  unlink(arq)
}

baixar_transferegov <- function(cfg) {
  for (a in c("siconv_proposta", "siconv_convenio", "siconv_desembolso")) {
    msg("Transferegov: ", a)
    baixar(paste0(cfg$download$urls$transferegov, "/", a, ".zip"),
           file.path(cfg$dir$raw, "transferegov", paste0(a, ".zip")), cfg$download$tentativas)
  }
}

baixar_tse <- function(cfg, anos = c(2012, 2016)) {
  d <- file.path(cfg$dir$raw, "tse")
  for (a in anos) {
    msg("TSE: candidaturas ", a)
    baixar(sprintf("%s/consulta_cand_%d.zip", cfg$download$urls$tse, a),
           file.path(d, sprintf("consulta_cand_%d.zip", a)), cfg$download$tentativas)
  }
  baixar(cfg$download$urls$tse_ibge, file.path(d, "municipio_tse_ibge.zip"), cfg$download$tentativas)
}

passo_baixar <- function(cfg) {
  if(usar_agregados(cfg)) {
    nomes <- c("pop_ipca","instrumentos",if(isTRUE(cfg$download$baixar_tse)) "politica_2016")
    if(!all(file.exists(base_csv(nomes)))) stop("Faltam agregados. Restaure data/base ou use --perfil=atualizar.")
    msg("IBGE, Transferegov e política local conforme os agregados de data/base.")
  } else {
    baixar_ibge(cfg)
    baixar_transferegov(cfg)
  }
  if (!usar_agregados(cfg) && isTRUE(cfg$download$baixar_tse)) {
    r <- tryCatch(baixar_tse(cfg), error = identity)
    if (inherits(r, "error"))
      warning("TSE indisponível; a tabela de heterogeneidade será pulada.\n", conditionMessage(r),
              call. = FALSE, immediate. = TRUE)
  }
  baixar_contas(cfg)
  arqs <- list.files(cfg$dir$raw, recursive = TRUE, full.names = TRUE)
  arqs <- arqs[!grepl("/(dca|rgf|rreo|resumos_siconfi)/", arqs)]
  if(usar_agregados(cfg)) arqs <- c(arqs,base_csv(nomes))
  fwrite(data.table(arquivo = sub(paste0(cfg$dir$raw, "/"), "", arqs, fixed = TRUE),
                    bytes = file.size(arqs), modificado = format(file.mtime(arqs)),
                    md5 = unname(tools::md5sum(arqs))),
         file.path(cfg$dir$out, "manifesto_dados.csv"))
}
