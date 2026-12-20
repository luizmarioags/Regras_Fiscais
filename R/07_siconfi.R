# Relatórios de encerramento. A periodicidade semestral é alternativa, nunca somada.
relatorio <- function(cfg, ano, id, tipo, periodicidade = "Q", parcial = FALSE) {
  rgf <- tipo == "rgf"
  if (!rgf) periodicidade <- "B"
  nr <- if (rgf) (if (periodicidade=="Q") 3L else 2L) else 6L
  if (parcial) nr <- nr - 1L
  anexo <- if (rgf) "RGF-Anexo%2001" else "RREO-Anexo%2006"
  url <- paste0(cfg$download$urls$siconfi,"/",tipo,"?an_exercicio=",ano,
                if (rgf) paste0("&in_periodicidade=",periodicidade) else "",
                "&nr_periodo=",nr,"&co_tipo_demonstrativo=",toupper(tipo),
                "&no_anexo=",anexo,if(rgf) "&co_poder=E" else "","&id_ente=",id)
  arq <- arquivo_consulta(file.path(cfg$dir$raw,tipo,ano,paste0(id,"_",periodicidade,nr,".rds")))
  if (!file.exists(arq) || (isTRUE(cfg$rever) && consulta_vazia(arq))) {
    dir.create(dirname(arq),recursive=TRUE,showWarnings=FALSE)
    itens <- list()
    offset <- 0
    tmp <- tempfile()
    on.exit(unlink(tmp))
    repeat {
      link <- if(offset==0) url else paste0(url,"&offset=",offset)
      baixar(link,tmp,cfg$download$tentativas,120,forcar=TRUE)
      j <- jsonlite::fromJSON(tmp)
      Sys.sleep(cfg$download$intervalo_api)
      if(is.null(j$items)) stop("Resposta sem items em ",link)
      if(NROW(j$items)) {
        d <- as.data.table(j$items)
        exigir_colunas(d,c("cod_ibge","exercicio","periodo","periodicidade","cod_conta","valor","coluna"),link)
        if(!all(d$cod_ibge==id & d$exercicio==ano & d$periodo==nr & d$periodicidade==periodicidade))
          stop("Resposta de outro ente ou período em ",link)
        if(rgf && !all(d$co_poder=="E")) stop("Poder inesperado em ",link)
        itens[[length(itens)+1L]] <- d
      }
      if(!isTRUE(j$hasMore)) break
      if(!isTRUE(j$limit>0)) stop("Paginação inválida.")
      offset <- offset+j$limit
    }
    gravar_itens(itens,arq)
  }
  ler_consulta(arq)
}

campo_relatorio <- function(x, codigo, coluna="valor") {
  if (!nrow(x)) return(NA_real_)
  v <- unique(num_br(x$valor[x$cod_conta %in% codigo & normalizar(x$coluna) %in% coluna]))
  v <- v[is.finite(v)]
  if (length(v)>1L) warning("Rubrica ambígua ",codigo,". Valor omitido.")
  if (length(v)==1L) v else NA_real_
}

indicadores_pessoal <- function(x) {
  dtp <- campo_relatorio(x,"DespesaComPessoalTotal")
  rcl <- campo_relatorio(x,"ReceitaCorrenteLiquidaAjustada")
  publicado <- campo_relatorio(x,"DespesaComPessoalTotal",c("sobre a rcl ajustada","sobre a rcl"))
  # A razão sem arredondamento evita classificar 54,004% como 54%.
  data.table(dtp=dtp,rcl_ajustada=rcl,percentual_publicado=publicado,
    dtp_pct=if(isTRUE(rcl>0)&&is.finite(dtp)) 100*dtp/rcl else publicado,
    periodicidade=if(nrow(x)) x$periodicidade[1] else NA_character_)
}

linha_siconfi <- function(cfg,id,a,parcial=FALSE) {
  anexos <- cfg$extensoes$anexos
  d <- data.table(cod_ibge=id, ano=a, parcial=parcial)
  if("rgf" %in% anexos) {
    x <- relatorio(cfg,a,id,"rgf","Q",parcial)
    if (!nrow(x)) x <- relatorio(cfg,a,id,"rgf","S",parcial)
    d <- cbind(d,indicadores_pessoal(x))
  }
  if("rreo" %in% anexos) {
    x <- relatorio(cfg,a,id,"rreo",parcial=parcial)
    d[, `:=`(primario_layout_anterior=campo_relatorio(x,"RREO6ResultadoPrimarioEstadosMunicipios",c("valor","valor incorrido")),
              primario_sem_rpps=campo_relatorio(x,"ResultadoPrimarioSemRPPSAcimaDaLinha"),
              primario_com_rpps=campo_relatorio(x,"ResultadoPrimarioComRPPSAcimaDaLinha"),
              meta_primario=campo_relatorio(x,"RREO6MetaDeResultadoPrimarioFixadaNoAnexoDeMetasFiscaisDaLDOParaOExercicioDeReferencia","valor corrente"))]
  }
  if (!parcial) {
    for (t in intersect(anexos,c("receita","despesa"))) {
      an <- if(t=="receita") "I-C" else "I-D"
      baixar_dca(cfg,a,id,an)
      x <- ler_dca(cfg,a,an,id)
      if(nrow(x)) {
        if(!all(x$cod_ibge==id)) stop("Código divergente na DCA.")
        z <- if(t=="receita") receitas_mun(x) else despesas_mun(x)
        d <- merge(d,z,by="cod_ibge",all.x=TRUE)
      }
    }
  }
  d
}

ajuste_pessoal <- function(x,limite=54) {
  base <- x[ano==2021 & !parcial,.(cod_ibge,pct_2021=dtp_pct)]
  if(anyDuplicated(base$cod_ibge)) stop("Mais de uma referência em 2021.")
  z <- merge(x,base,by="cod_ibge",all.x=TRUE)
  z[, `:=`(distancia_pp=pct_2021-limite,acima_2021=as.integer(pct_2021>limite))]
  z[, referencia_pct:=fifelse(ano>=2023 & !parcial & acima_2021==1,
    limite + distancia_pp*pmax(0,1-(ano-2022)/10),NA_real_)]
  z[, desvio_pp:=dtp_pct-referencia_pct]
  z
}

coleta_siconfi <- function(cfg,out) {
  e <- cfg$extensoes
  ids <- if(identical(e$entes,"todos")) ler_base("municipios_2022_2026")[!ibge %in% c(5300108,2605459),ibge] else as.integer(e$entes)
  stopifnot(length(ids)>0,all(ids>=1000000 & ids<=9999999),!anyDuplicated(ids))
  if(!all(e$anexos %in% c("rgf","rreo","receita","despesa"))) stop("Anexo desconhecido")
  anos <- sort(unique(e$anos_pessoal))
  stopifnot(max(anos)<=2025)
  if (isTRUE(e$incluir_parcial_2026)) anos <- c(anos,2026L)
  msg("Coleta de ",length(ids)," ente(s), ",length(anos)," exercícios. Cache por consulta.")
  falhas <- list()
  linhas <- vector("list",length(ids))
  cache <- file.path(cfg$dir$raw,"resumos_siconfi")
  dir.create(cache,showWarnings=FALSE,recursive=TRUE)
  versao <- list(anos=anos,anexos=sort(e$anexos),url=cfg$download$urls$siconfi,
      rotinas=unname(tools::md5sum(file.path("R",c("01_baixar.R","02_tratar.R","07_siconfi.R")))))
  for(i in seq_along(ids)) {
    arq <- file.path(cache,paste0(ids[i],".rds"))
    feito <- if(file.exists(arq) && !isTRUE(cfg$rever)) tryCatch(readRDS(arq),error=function(e) NULL)
    if(!is.null(feito) && identical(feito$versao,versao)) {
      linhas[[i]] <- feito$dados
    } else {
    antes <- length(falhas)
    linhas[[i]] <- rbindlist(lapply(anos,function(a) {
      tryCatch(linha_siconfi(cfg,ids[i],a,a==2026),error=function(err){
        falhas[[length(falhas)+1L]] <<- data.table(cod_ibge=ids[i],ano=a,erro=conditionMessage(err))
        data.table(cod_ibge=ids[i],ano=a,parcial=a==2026)
      })
    }),fill=TRUE)
    if(length(falhas)==antes) {
      saveRDS(list(versao=versao,dados=linhas[[i]]),paste0(arq,".parcial"))
      if(!file.rename(paste0(arq,".parcial"),arq)) stop("Falha no cache do ente ",ids[i])
    } else fwrite(rbindlist(falhas),file.path(out,"falhas.csv"))
    }
    if(i==1L || i%%5L==0L || i==length(ids)) {
      msg("Siconfi • ",i," de ",length(ids)," • último código ",ids[i]," • falhas ",length(falhas))
      fwrite(data.table(entidade=ids[i],processados=i,total=length(ids),falhas=length(falhas)),file.path(out,"progresso.csv"))
    }
    if(i==1L && length(falhas)==length(anos)) break
  }
  x <- rbindlist(linhas,fill=TRUE)
  medidas <- setdiff(names(x),c("cod_ibge","ano","parcial","periodicidade"))
  if(length(medidas)) fwrite(x[,lapply(.SD,function(v)sum(is.finite(v))),by=.(ano,parcial),.SDcols=medidas],file.path(out,"cobertura.csv"))
  if(all(c("receita","despesa") %in% names(x))) x[,deficit:=despesa-receita]
  if("dtp_pct" %in% names(x)) {
    x <- ajuste_pessoal(x,e$limite_pessoal)
    j <- rbindlist(lapply(e$bandas_pessoal,function(h)
      x[ano==2021 & abs(distancia_pp)<=h,.(h_pp=h,abaixo_ou_igual=sum(acima_2021==0),acima=sum(acima_2021==1))]))
    fwrite(j,file.path(out,"janelas_lc178.csv"))
    if (nrow(x) && 2021 %in% x$ano) {
      # Mantém o exercício-base fora da comparação de resultados.
      a <- x[parcial==FALSE & !is.na(acima_2021)]
      a[, `:=`(s=acima_2021,x=distancia_pp*1000)]
      v <- intersect(c("dtp_pct","despesa","investimento","deficit"),names(a))
      pre <- intersect(2018:2020,anos)
      pos <- intersect(2023:2025,anos)
      if(length(pre) && length(pos) && length(v)) {
        r <- analise_local(a,pre,pos,v,1000*e$bandas_pessoal,out,"lc178")
        r[,banda:=banda/1000]
        setnames(r,"banda","banda_pp")
        gravar(r,out,"lc178")
      }
    }
  }
  fwrite(x[parcial==FALSE],file.path(out,"anuais.csv"))
  fwrite(x[parcial==TRUE],file.path(out,"parciais.csv"))
  erros <- file.path(out,"falhas.csv")
  if(length(falhas)) {
    fwrite(rbindlist(falhas),erros)
    stop("Coleta incompleta. Confira ",erros," e repita o comando. As consultas concluídas ficam no cache.")
  }
  unlink(erros)
  invisible(x)
}
