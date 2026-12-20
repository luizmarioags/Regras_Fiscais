# Funções de apoio: caminhos, log, HTTP com cache, leitura e limpeza de texto.

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})

iniciar_ambiente <- function(config = "config.yml", simulado = FALSE, raiz = getwd()) {
  arq <- file.path(raiz, config)
  if (!file.exists(arq)) stop("config.yml não encontrado. Rode a partir da raiz do projeto.")
  cfg <- yaml::read_yaml(arq)
  suf <- if (simulado) "_simulado" else ""
  cfg$simulado <- simulado
  cfg$dir <- list(
    raw     = file.path(raiz, paste0("data", suf), "raw"),
    proc    = file.path(raiz, paste0("data", suf), "processed"),
    tabelas = file.path(raiz, paste0("outputs", suf), "tabelas"),
    figuras = file.path(raiz, paste0("outputs", suf), "figuras"),
    thread  = file.path(raiz, paste0("outputs", suf), "thread"),
    out     = file.path(raiz, paste0("outputs", suf))
  )
  for (d in cfg$dir) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d <- cfg$desenho
  cfg$anos <- sort(unique(c(d$anos_pre, d$anos_pos, d$anos_extensao)))
  # A população precisa caber na janela de qualquer banda ou placebo.
  maior <- max(unlist(cfg$estimacao$bandas_cv), cfg$estimacao$banda_fixa)
  if (cfg$amostra$janela < maior)
    stop("amostra$janela (", cfg$amostra$janela, ") é menor que a maior banda (", maior, ").")
  cfg
}

msg <- function(...) message(format(Sys.time(), "[%H:%M:%S] "), ...)

# --- HTTP --------------------------------------------------------------------

# Baixa `url` para `destino`. Grava em arquivo temporário e só renomeia no fim,
# para que uma queda de conexão não deixe um arquivo truncado no cache.
baixar <- function(url, destino, tentativas = 5, timeout = 1800, forcar = FALSE) {
  if (file.exists(destino) && file.size(destino) > 0 && !forcar) return(invisible(destino))
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(destino, ".parcial")
  on.exit(unlink(tmp), add = TRUE)
  erro <- NULL
  for (k in seq_len(tentativas)) {
    h <- curl::new_handle(followlocation = TRUE, connecttimeout = 30, timeout = timeout,
                          useragent = "regras-fiscais-br (pesquisa academica)")
    ca <- Sys.getenv("SSL_CERT_FILE")
    if (nzchar(ca) && file.exists(ca)) curl::handle_setopt(h, cainfo=ca)
    r <- tryCatch(curl::curl_fetch_disk(url, tmp, handle = h), error = identity)
    if (!inherits(r, "error")) {
      if (r$status_code == 200 && file.size(tmp) > 0) {
        if (grepl("[.](zip|xlsx)$", destino, ignore.case=TRUE) &&
            !identical(readBin(tmp,"raw",2L), charToRaw("PK")))
          stop("O servidor não retornou um arquivo ZIP/XLSX válido em ",url)
        if (grepl("[.]json$",destino) && !jsonlite::validate(paste(readLines(tmp,warn=FALSE),collapse=" ")))
          stop("JSON inválido em ",url)
        if (!file.rename(tmp, destino)) stop("Não consegui gravar ", destino)
        return(invisible(destino))
      }
      erro <- paste("HTTP", r$status_code)
      # 4xx não melhora com insistência (exceto 408 e 429)
      if (r$status_code %in% 400:499 && !r$status_code %in% c(408, 429)) break
    } else erro <- conditionMessage(r)
    if (k < tentativas) Sys.sleep(min(60, 2^k))
  }
  stop("Falha ao baixar ", url, " (", erro, ").\n",
       "Se preferir, baixe pelo navegador e salve em: ", destino, call. = FALSE)
}

# --- texto e números ---------------------------------------------------------

sem_acento <- function(x) {
  x <- enc2utf8(as.character(x))
  de   <- "ÁÀÂÃÄÉÈÊËÍÌÎÏÓÒÔÕÖÚÙÛÜÇÑáàâãäéèêëíìîïóòôõöúùûüçñ"
  para <- "AAAAAEEEEIIIIOOOOOUUUUCNaaaaaeeeeiiiiooooouuuucn"
  chartr(de, para, x)
}

normalizar <- function(x) trimws(gsub("[^a-z0-9]+", " ", tolower(sem_acento(x))))

# "1.234.567,89" -> 1234567.89; aceita também "1234567.89" e números.
num_br <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- trimws(as.character(x))
  x[x %in% c("", "-", "NA")] <- NA
  virg <- grepl(",", x, fixed = TRUE)
  x[virg] <- sub(",", ".", gsub(".", "", x[virg], fixed = TRUE), fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

exigir_colunas <- function(dt, cols, fonte) {
  falta <- setdiff(cols, names(dt))
  if (length(falta))
    stop(fonte, ": faltam as colunas ", paste(falta, collapse = ", "),
         ".\nColunas no arquivo: ", paste(names(dt), collapse = ", "),
         "\nO layout da fonte pode ter mudado; ajuste R/02_tratar.R.", call. = FALSE)
  invisible(TRUE)
}

# Lê os CSV dentro de um zip. `padrao` escolhe os arquivos.
ler_zip <- function(zip, padrao = "\\.csv$", preferir = NULL, ...) {
  lst <- grep(padrao, utils::unzip(zip, list = TRUE)$Name, value = TRUE, ignore.case = TRUE)
  if (!length(lst)) stop("Nenhum arquivo ", padrao, " em ", zip)
  if (!is.null(preferir)) {
    p <- grep(preferir, lst, value = TRUE, ignore.case = TRUE)
    if (length(p)) lst <- p
  }
  tmp <- tempfile("zip"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(zip, files = lst, exdir = tmp, junkpaths = TRUE)
  rbindlist(lapply(file.path(tmp, basename(lst)), fread, ...), fill = TRUE)
}

winsorizar <- function(x, p) {
  if (p <= 0) return(x)
  q <- quantile(x, c(p, 1 - p), na.rm = TRUE, names = FALSE)
  pmin(pmax(x, q[1]), q[2])
}

# --- IBGE (JSON dos agregados) ----------------------------------------------

ler_agregado_ibge <- function(arq) {
  j <- jsonlite::fromJSON(arq, simplifyVector = FALSE)
  if (!length(j)) stop("Resposta vazia do IBGE em ", arq)
  series <- j[[1]]$resultados[[1]]$series
  rbindlist(lapply(series, function(s) {
    data.table(id = s$localidade$id, nome = s$localidade$nome,
               periodo = names(s$serie), valor = num_br(unlist(s$serie)))
  }))
}

# Municípios da janela (pela população do ano-base).
usar_agregados <- function(cfg) !isTRUE(cfg$simulado) && isTRUE(cfg$download$usar_agregados)

pop_principal <- function(cfg) {
  if(!usar_agregados(cfg)) return(ler_agregado_ibge(file.path(cfg$dir$raw,"ibge","populacao.json")))
  p <- ler_base("pop_ipca")[ano %in% cfg$anos]
  if(!setequal(p$ano,cfg$anos)) stop("Anos ausentes em pop_ipca.csv.")
  p[,.(periodo=as.character(ano),id=cod_ibge,nome=municipio,valor=pop)]
}

municipios_janela <- function(cfg) {
  pop <- pop_principal(cfg)
  base <- pop[periodo == as.character(cfg$desenho$ano_populacao) & !is.na(valor)]
  if (!nrow(base)) stop("Sem população para ", cfg$desenho$ano_populacao)
  base[abs(valor - cfg$desenho$corte) <= cfg$amostra$janela, as.integer(id)]
}
