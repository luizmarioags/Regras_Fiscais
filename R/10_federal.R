resultado_tesouro <- function(cfg,out) {
  f <- fonte(cfg,"rtn.xlsx",cfg$download$urls$rtn)
  a <- readxl::read_excel(f,sheet="1.1-A",col_names=FALSE,col_types="text",.name_repair="minimal")
  rotulos <- normalizar(a[[1]])
  pos <- c(29L,38L,39L,65L,66L)
  validar <- c("transf por reparticao","receita liquida","despesa total","despesas discricionarias","resultado primario governo central")
  if(!all(mapply(function(k,v) grepl(v,rotulos[k],fixed=TRUE),pos,validar))) stop("Rever a aba 1.1-A do RTN.")
  linha <- function(k) as.numeric(unlist(a[k,-1],use.names=FALSE))
  z <- data.table(mes=as.IDate(linha(5),origin="1899-12-30"),reparticao=linha(29),
    receita_liquida=linha(38),despesa=linha(39),discricionarias=linha(65),primario=linha(66))
  z <- z[year(mes)>=2014 & !is.na(mes)]
  stopifnot(!anyDuplicated(z$mes),nrow(z)>=144,all(is.finite(z$primario)),
            max(abs(z$receita_liquida-z$despesa-z$primario))<0.1)
  z[,ano:=year(mes)]
  gravar(z,out,"rtn_mensal")
  v <- c("reparticao","receita_liquida","despesa","discricionarias","primario")
  anual <- z[,c(list(meses=.N),lapply(.SD,sum)),by=ano,.SDcols=v]
  anual[,parcial:=meses!=12]
  gravar(anual,out,"rtn_anual")
  writeLines(a[[1]][3],file.path(out,"unidade_rtn.txt"))
  g <- ggplot(anual[parcial==FALSE],aes(ano,primario/1000))+
    geom_col(fill="#166777")+geom_hline(yintercept=0,color="gray30")+
    geom_vline(xintercept=2023.5,linetype=2,color="#bd5429")+
    labs(title="Resultado primário do Governo Central",subtitle="Acima da linha, exercícios completos",
         x=NULL,y="R$ bilhões",caption=paste("RTN, tabela 1.1-A •",a[[1]][3]))+theme_minimal()
  ggsave(file.path(out,"primario_federal.png"),g,width=9,height=5,dpi=170)
}

complementares <- function(cfg,out) {
  a <- fread("docs/fontes_historicas.csv",encoding="UTF-8")
  b <- fread("docs/fontes_recentes.csv",encoding="UTF-8")
  obter <- function(nome,arq=nome,origem=a) {
    u <- origem[arquivo==nome,url]
    stopifnot(length(u)==1L)
    fonte(cfg,file.path("complementares",arq),u)
  }
  ler <- function(nome,ext) {
    tmp <- conteudo_zip(obter(nome,paste0(nome,".zip")),ext)
    on.exit(unlink(tmp))
    n <- normalizar(names(readxl::read_excel(tmp,n_max=0,.name_repair="minimal")))
    sel <- c(which(n=="ano"),which(n=="codigo do municipio"),grep("produto interno bruto per capita",n))
    stopifnot(length(sel)==3L)
    tipos <- rep("skip",length(n))
    tipos[sel] <- "numeric"
    x <- as.data.table(readxl::read_excel(tmp,col_types=tipos,.name_repair="minimal"))
    setnames(x,c("ano","cod_ibge","pib_pc_nominal"))
    x[!is.na(cod_ibge)&!is.na(ano)]
  }
  pib <- rbind(ler("pib00","xls"),ler("pib","xlsx"))
  stopifnot(setequal(pib$ano,2002:2021),!anyDuplicated(pib,by=c("ano","cod_ibge")))
  salvar_base(pib,"pib_municipal")
  gravar(pib[,.(municipios=.N,disponiveis=sum(is.finite(pib_pc_nominal)),
          mediana_nominal=median(pib_pc_nominal,na.rm=TRUE)),by=ano],out,"pib_cobertura")
  for(nome in c("fpm2004.pdf","fpm2006.pdf"))
    stopifnot(identical(readBin(obter(nome),"raw",4L),charToRaw("%PDF")))
  dic <- obter("dict.xlsx",origem=b)
  stopifnot("ResponsavelRenda" %in% readxl::excel_sheets(dic))
  renda <- as.data.table(nanoparquet::read_parquet(obter("responsavelrenda.parquet",origem=b),
               col_select=c("code_muni","V06004")))
  gravar(renda[!is.na(code_muni),.(setores=.N,com_rendimento_publicado=sum(is.finite(V06004))),
         by=.(cod_ibge=code_muni)],out,"cobertura_renda2022")
  if(isTRUE(cfg$download$baixar_tse)) {
    baixar_tse(cfg,seq(1996,2012,4))
    ids <- unique(c(ler_base("pop_ipca")$cod_ibge,pib$cod_ibge))
    pol <- rbindlist(lapply(seq(2000,2012,4),function(y) {
      z <- montar_politica(cfg,ids,y)
      stopifnot(nrow(z)>5000)
      z[,ano:=y]
      z
    }))
    salvar_base(pol,"politica_historica")
    gravar(pol[,.(municipios=.N,comparaveis=sum(!is.na(limite_mandato)),
             reeleitos=sum(limite_mandato,na.rm=TRUE)),by=ano],out,"eleicoes_historicas")
  }
}
