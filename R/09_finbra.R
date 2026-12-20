# Extração do item em caminho temporário sem depender da codificação de nomes do ZIP.
conteudo_zip <- function(f,ext) {
  lista <- unzip(f,list=TRUE)
  k <- grep(paste0("[.](",ext,")$"),lista$Name,ignore.case=TRUE,useBytes=TRUE)[1]
  if(is.na(k)) stop("Formato ausente em ",f)
  con <- unz(f,lista$Name[k],"rb")
  on.exit(close(con))
  nome <- tempfile(fileext=sub("^.*([.][A-Za-z]+)$","\\1",lista$Name[k],useBytes=TRUE))
  writeBin(readBin(con,"raw",n=lista$Length[k]),nome)
  stopifnot(file.size(nome)==lista$Length[k])
  nome
}

fiscal_antigo <- function(f,y) {
  db <- conteudo_zip(f,"mdb|accdb")
  on.exit(unlink(db))
  campos <- c(receita="Rec Orçamentária",tributaria="Rec Tributária",impostos="Impostos",
    iptu="IPTU",iss=if(y<2002) "ISS" else "ISSQN",taxas="Taxas",fpm="Cota FPM",
    transf_corr="Rec Transf Correntes",transf_cap="Rec Transf de Capital",
    despesa="Despesas Orçamentárias",corrente="Desp Correntes",capital="Despesas de Capital",
    investimento="Investimentos",pessoal=if(y<2002) "Desp de Pessoal" else "Pessoal e Encarg Soc_PES",
    juros=if(y<2002) "Juros e Encargos da Dívida" else if(y<=2003) "Juros e Encargos Dívida" else "Juros e Encargos Dívida_JED",
    amortizacao=if(y<2002) "Amortizações" else "Amortização da Dívida")
  ler <- function(nome) {
    z <- as.data.table(mdbr::read_mdb(db,nome))
    z[,ibge6:=as.integer(CD_UF)*10000L+as.integer(CD_MUN)]
    stopifnot(!anyDuplicated(z$ibge6),!anyNA(z$ibge6))
    z[,intersect(c("ibge6",unname(campos)),names(z)),with=FALSE]
  }
  z <- if(y %in% 2002:2003) ler("RecDesp") else merge(ler("Receita"),ler("Despesa"),by="ibge6",all=TRUE)
  exigir_colunas(z,unname(campos),basename(db))
  setnames(z,unname(campos),names(campos))
  z[, (names(campos)):=lapply(.SD,as.numeric),.SDcols=names(campos)]
  z[, c("ibge6",names(campos)),with=FALSE]
}

pop_antiga <- function(f,y) {
  if(y %in% c(2000,2010)) {
    j <- as.data.table(jsonlite::fromJSON(f))[-1]
    j[,v:=num_br(V)]
    z <- j[,.(ibge6=as.integer(D1C[1])%/%10L,municipio=sub(" - ..$","",D1N[1]),
      uf=substr(D1N[1],nchar(D1N[1])-1,nchar(D1N[1])),pop=v[D6C=="0"][1],
      pct_0_14=round(100*sum(v[D6C!="0"])/v[D6C=="0"][1],4)),by=D1C]
    z[,D1C:=NULL]
  } else {
    if(y!=2007) {
      f <- conteudo_zip(f,"xls")
      on.exit(unlink(f))
    }
    a <- as.data.table(readxl::read_xls(f,col_names=FALSE,col_types="text",.name_repair="minimal"))[,1:5]
    setnames(a,c("uf","u","m","municipio","p"))
    z <- a[grepl("^[0-9]{1,2}$",u) & grepl("^[0-9]+$",m),
      .(uf,municipio,ibge6=as.integer(u)*10000L+as.integer(m)%/%(if(y>=2007)10L else 1L),
        pop=as.numeric(gsub("[^0-9]","",p)),pct_0_14=NA_real_)]
  }
  stopifnot(nrow(z)>5000,!anyDuplicated(z$ibge6),all(z$pop>0,na.rm=TRUE))
  z
}

reconstruir_historico <- function(cfg,out) {
  dir.create("data/base",recursive=TRUE,showWarnings=FALSE)
  baixar_historico(cfg,out)
  cat_f <- fread("docs/fontes_historicas.csv",encoding="UTF-8")
  obter <- function(nome) {
    u <- cat_f[arquivo==nome,url]
    stopifnot(length(u)==1L)
    fonte(cfg,file.path("finbra_historico",nome),u)
  }
  i <- as.data.table(jsonlite::fromJSON(fonte(cfg,"ipca.json",cfg$download$urls$ipca_bcb)))
  i[,mes:=as.IDate(data,"%d/%m/%Y")]
  i <- i[year(mes) %in% 1998:2012][order(mes)]
  stopifnot(nrow(i)==180,!anyDuplicated(i$mes))
  i[,nivel:=cumprod(1+num_br(valor)/100)]
  ip <- i[,.(nivel=mean(nivel)),by=.(ano=year(mes))]
  p <- rbindlist(lapply(1998:2012,function(y) {
    msg("Reconstruindo FINBRA e IBGE de ",y)
    arq <- switch(as.character(y),"2000"="age00","2010"="age10","2007"="pop2007.xls",
                  "2012"="pop2012b.zip",paste0("pop",y,".zip"))
    a <- pop_antiga(obter(arq),y)
    b <- fiscal_antigo(obter(paste0("fin",y,".zip")),y)
    z <- merge(a,b,by="ibge6",all=TRUE)
    fator <- round(ip[ano==2012,nivel]/ip[ano==y,nivel],10)
    z[, `:=`(ano=y,fator_ipca_2012=fator,deficit=round(despesa-receita,2),
      totais_positivos=as.integer(!is.na(receita) & !is.na(despesa) & receita>0 & despesa>0))]
    z[,deficit_pc_2012:=round(deficit*fator/pop,2)]
    z
  }),use.names=TRUE)
  stopifnot(!anyDuplicated(p,by=c("ibge6","ano")),sum(is.finite(p$deficit_pc_2012))>70000)
  setorder(p,ibge6,ano)
  setcolorder(p,c("ano","ibge6","uf","municipio","pop","pct_0_14"))
  salvar_base(p,"painel_finbra_ibge")
}
