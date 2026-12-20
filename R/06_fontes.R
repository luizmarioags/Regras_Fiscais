# Fontes nacionais. O material de data/base é uma fotografia reproduzível,
# separada do cache usado nas simulações e da coleta por município.
base_csv <- function(nome) file.path("data", "base", paste0(nome, ".csv"))
ler_base <- function(nome) fread(base_csv(nome), encoding = "UTF-8", na.strings = "")
salvar_base <- function(x, nome) {
  if (!nrow(x)) stop("Extração sem observações em ", nome)
  dir.create("data/base",showWarnings=FALSE,recursive=TRUE)
  dest <- base_csv(nome)
  tmp <- paste0(dest,".parcial")
  fwrite(x,tmp)
  if(!file.rename(tmp,dest)) stop("Falha ao gravar ",dest)
}

arquivo_consulta <- function(nome) {
  antigo <- sub("[.]rds$", ".json",nome)
  ifelse(!file.exists(nome) & file.exists(antigo),antigo,nome)
}
ler_consulta <- function(f) {
  if(endsWith(f,".json")) return(as.data.table(jsonlite::fromJSON(f)))
  z <- readRDS(f)
  if(is.null(z)) return(data.table())
  setDT(z)
  z
}
consulta_vazia <- function(f) {
  tam <- file.size(f)
  !is.na(tam) & tam < ifelse(endsWith(f,".json"),6,80)
}
gravar_itens <- function(itens,dest) {
  temp <- paste0(dest,".parcial")
  on.exit(unlink(temp))
  z <- if(length(itens)) rbindlist(itens,fill=TRUE) else NULL
  if(endsWith(dest,".json")) {
    if(is.null(z)) writeLines("[]",temp) else jsonlite::write_json(z,temp,digits=NA,na="null")
  } else saveRDS(z,temp,compress="gzip")
  if(!file.rename(temp,dest)) stop("Não consegui atualizar ",dest)
}
fonte <- function(cfg, nome, url) {
  f <- file.path(cfg$dir$raw, "extensoes", nome)
  baixar(url, f, cfg$download$tentativas)
  f
}

# O Censo 2022 entra explicitamente. Para 2023 o usuário pode preferir
# omitir o denominador, em vez de aceitar o valor censitário de referência.
pop_serie <- function(cfg) {
  u <- cfg$download$urls
  x <- rbindlist(lapply(2014:cfg$extensoes$ano_final, function(a) {
    censo <- a %in% 2022:2023
    url <- paste0(u$sidra, if (censo) "/t/4709/n6/all/v/93/p/2022" else
                   paste0("/t/6579/n6/all/v/9324/p/", a))
    f <- fonte(cfg, if (censo) "censo22.json" else paste0("pop",a,".json"),url)
    j <- as.data.table(jsonlite::fromJSON(f))[-1]
    if (nrow(j)<5000 || !all(j$D3C == if (censo) "2022" else as.character(a)))
      stop("Verifique a cobertura do SIDRA em ", a)
    j[, .(cod_ibge = as.integer(D1C), municipio = D1N, ano = a, pop = num_br(V),
          fonte_pop = if (a==2023) "proxy_censo_2022" else if (censo) "censo_2022" else "estimativa")]
  }))
  # IPCA. Encaixe anual pelo nível médio mensal, sem somar percentuais.
  f <- fonte(cfg, "ipca.json", u$ipca_bcb)
  i <- as.data.table(jsonlite::fromJSON(f))
  i[, mes := as.IDate(data, "%d/%m/%Y")]
  setorder(i, mes)
  i <- i[year(mes) %in% unique(x$ano)]
  if (anyDuplicated(i$mes) || nrow(i)!=12*uniqueN(x$ano) || anyNA(num_br(i$valor)))
    stop("IPCA incompleto para a série anual")
  i[, indice := cumprod(1 + num_br(valor)/100)]
  x <- merge(x, i[, .(ipca = mean(indice)), by=.(ano=year(mes))], by="ano")
  stopifnot(!anyDuplicated(x, by=c("cod_ibge","ano")))
  salvar_base(x,"pop_ipca")
  x
}

# A aba Datalake usa as rubricas originais sem as fórmulas de classificação.
capag_serie <- function(cfg) {
  if (!requireNamespace("readxl",quietly=TRUE)) stop("Instale readxl.")
  f <- fonte(cfg, "capag_2026_09.xlsx", cfg$download$urls$capag)
  x <- as.data.table(readxl::read_excel(f, sheet="Datalake", .name_repair="minimal"))
  col <- grep("^[0-9]{4}DO3.*Despesas Empenhadas3.*Despesas Correntes$",names(x),value=TRUE)
  if (!setequal(substr(col,1,4),as.character(2021:2025)) || length(col)!=5)
    stop("Verifique o leiaute da CAPAG e os cinco anos da aba Datalake.")
  z <- rbindlist(lapply(col, function(n)
    x[!is.na(ID_ENTE),.(cod_ibge=as.integer(ID_ENTE), ano=as.integer(substr(n,1,4)),
                         corrente_empenhada=num_br(get(n)))]))
  stopifnot(!anyDuplicated(z,by=c("cod_ibge","ano")))
  salvar_base(z,"correntes")
}

atualizar_nacionais <- function(cfg) {
  dir.create("data/base",recursive=TRUE,showWarnings=FALSE)
  p <- pop_serie(cfg)
  ids <- unique(p[ano == 2017L,cod_ibge])
  baixar_transferegov(cfg)
  cfg$anos <- sort(unique(p$ano))
  v <- montar_convenios(cfg,ids)
  if (!all(v[,sum(n_convenios)>0 && sum(vl_desembolso)>0,by=ano]$V1))
    stop("Pelo menos um exercício sem convênios ou desembolsos. Confira a extração.")
  salvar_base(v,"instrumentos")
  if (isTRUE(cfg$download$baixar_tse)) {
    a <- cfg$extensoes$eleicoes
    baixar_tse(cfg,a)
    for(y in a[(a-4L) %in% a]) {
      pol <- montar_politica(cfg,ids,y)
      salvar_base(pol,paste0("politica_",y))
    }
  }
  atualizar_capag(cfg)
  fonte(cfg, "rtn.xlsx", cfg$download$urls$rtn)
  invisible(NULL)
}

# Acesso aos agregados públicos. Nenhum microdado individual é necessário.
setores_censo <- function(cfg) {
  campos <- list(Basico=c("code_muni","V0001"),Pessoas=c("code_muni",
    paste0("demografia_V",c("01006","01031","01032","01033","01040","01041"))))
  x <- tryCatch({
    if(!requireNamespace("censobr",quietly=TRUE) || packageVersion("censobr")<"1.0.0" ||
       !requireNamespace("arrow",quietly=TRUE)) stop("censobr com Arrow indisponível")
    lapply(names(campos),function(nome){
      v <- campos[[nome]]
      a <- censobr::read_tracts(year=2022,dataset=nome,as_data_frame=FALSE)
      a |> dplyr::select(dplyr::all_of(v)) |> dplyr::collect() |> as.data.table()
    })
  },error=function(e) {
    msg(conditionMessage(e)," • lendo diretamente os Parquets do censobr 1.0.0")
    cat_c <- fread("docs/fontes_recentes.csv",encoding="UTF-8")
    lapply(names(campos),function(nome){
      chave <- paste0(tolower(nome),".parquet")
      u <- cat_c[arquivo==chave,url]
      stopifnot(length(u)==1L)
      as.data.table(nanoparquet::read_parquet(fonte(cfg,chave,u),col_select=campos[[nome]]))
    }) |> structure(leitor="Parquets do censobr 1.0.0 via nanoparquet")
  })
  leitor <- attr(x,"leitor")
  if(is.null(leitor)) leitor <- paste("censobr::read_tracts",packageVersion("censobr"))
  b <- x[[1]]
  p <- x[[2]]
  pop <- b[!is.na(code_muni),.(pop2022_setores=sum(as.numeric(V0001),na.rm=TRUE),
                                     setores2022=.N),by=code_muni]
  p <- p[complete.cases(p)]
  idade <- p[,.(n_idade=sum(demografia_V01006),
     n_jovens=sum(demografia_V01031+demografia_V01032+demografia_V01033),
     n_idosos=sum(demografia_V01040+demografia_V01041)),by=code_muni]
  z <- merge(pop,idade,by="code_muni",all.x=TRUE)
  z[,ibge:=as.integer(code_muni)]
  z[,code_muni:=NULL]
  stopifnot(nrow(z)>5500,!anyDuplicated(z$ibge),sum(z$n_idade,na.rm=TRUE)>1e8)
  writeLines(leitor,file.path(cfg$dir$out,"origem_censo.txt"))
  z
}

atualizar_censo <- function(cfg) {
  if(!file.exists(base_csv("municipios_2022_2026"))) atualizar_capag(cfg)
  x <- setores_censo(cfg)
  m <- ler_base("municipios_2022_2026")
  antigos <- c("pop2022_setores","setores2022","n_idade","n_jovens","n_idosos")
  m <- m[,setdiff(names(m),antigos),with=FALSE]
  m <- merge(m,x,by="ibge",all.x=TRUE)
  if (m[!is.na(pop2022_sidra) & (is.na(pop2022_setores)|pop2022_sidra!=pop2022_setores),.N])
    stop("Agregação divergente do SIDRA. Base anterior preservada.")
  m[, `:=`(pct_0_14_obs=100*n_jovens/n_idade,pct_60mais_obs=100*n_idosos/n_idade,
           cobertura_idade_pct=100*n_idade/pop2022_sidra)]
  salvar_base(m,"municipios_2022_2026")
}

atualizar_capag <- function(cfg) {
  capag_serie(cfg)
  f <- fonte(cfg,"capag_2026_09.xlsx",cfg$download$urls$capag)
  p <- fonte(cfg,"pop2026.xlsx",cfg$download$urls$ibge2026)
  m <- as.data.table(readxl::read_excel(p,sheet="MUNICÍPIOS",skip=2,col_names=FALSE,
                       col_types="text",.name_repair="minimal"))[,1:5]
  setnames(m,c("uf","u","m","municipio","pop2026"))
  m <- m[grepl("^[0-9]{2}$",u) & grepl("^[0-9]{1,5}$",m)]
  m[,ibge:=as.integer(u)*100000L+as.integer(m)]
  m[,pop2026:=num_br(pop2026)]
  m <- m[,.(ibge,uf,municipio,pop2026)]
  z <- as.data.table(readxl::read_excel(f,sheet="CAPAG Ano Base 2025",skip=3,
                        .name_repair="minimal",col_types="text"))
  stopifnot(names(z)[1]=="Código Município Completo",names(z)[70]=="CAPAG",
            grepl("Dívida Consolidada",names(z)[4]),grepl("Receita Corrente Líquida",names(z)[5]))
  z <- z[,c(1,4,5,70),with=FALSE]
  setnames(z,c("ibge","divida_consolidada2025","rcl2025","capag_previa2025"))
  z[, `:=`(ibge=as.integer(ibge),divida_consolidada2025=num_br(divida_consolidada2025),
           rcl2025=num_br(rcl2025))]
  for (tipo in c("DCA","RGF","RREO")) {
    ids <- readxl::read_excel(f,sheet=paste0(tipo,"_Ultimo_Exercicio"))[[1]]
    m[, (paste0(tolower(tipo),"_lista")):=as.integer(ibge %in% ids)]
  }
  j <- as.data.table(jsonlite::fromJSON(fonte(cfg,"censo22.json",paste0(cfg$download$urls$sidra,"/t/4709/n6/all/v/93/p/2022"))))[-1]
  dem <- j[,.(ibge=as.integer(D1C),pop2022_sidra=num_br(V))]
  stopifnot(nrow(dem)>5500,!anyDuplicated(dem$ibge))
  if(file.exists(base_csv("municipios_2022_2026"))) {
    anterior <- ler_base("municipios_2022_2026")
    manter <- intersect(names(anterior),c("ibge","pop2022_setores","setores2022","n_idade",
                     "n_jovens","n_idosos","cobertura_idade_pct","pct_0_14_obs","pct_60mais_obs"))
    dem <- merge(dem,anterior[,..manter],by="ibge",all.x=TRUE)
  }
  m <- merge(merge(m,dem,by="ibge",all.x=TRUE),z,by="ibge",all.x=TRUE)
  stopifnot(!anyDuplicated(m$ibge),nrow(m)>5500,all(m$pop2026>0),sum(!is.na(m$rcl2025))>5000)
  m[,rcl_positiva:=as.integer(!is.na(rcl2025) & rcl2025>0)]
  salvar_base(m,"municipios_2022_2026")
}

baixar_historico <- function(cfg,out) {
  fontes <- fread("docs/fontes_historicas.csv",encoding="UTF-8")
  fontes <- fontes[grepl("^fin[0-9]{4}[.]zip$",arquivo)]
  stopifnot(nrow(fontes)==15)
  for(i in seq_len(nrow(fontes))) {
    f <- fonte(cfg,file.path("finbra_historico",fontes$arquivo[i]),fontes$url[i])
    z <- unzip(f,list=TRUE)
    if(!any(grepl("[.](accdb|mdb)$",z$Name,ignore.case=TRUE))) stop("ZIP sem base Access em ", f)
    fontes[i, bytes_locais:=file.size(f)]
  }
  fwrite(fontes,file.path(out,"arquivos.csv"))
}
