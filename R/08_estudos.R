# Perfis suplementares. As tabelas ficam em diretórios próprios para que os
# exercícios descritivos não alterem a amostra condicional às contas do CAUC.
gravar <- function(x,out,arquivo) fwrite(x,file.path(out,paste0(arquivo,".csv")))

analise_local <- function(dt,pre,pos,variaveis,bandas,out,rotulo) {
  tab <- rbindlist(lapply(variaveis,function(v) {
    z <- copy(dt[ano %in% c(pre,pos) & is.finite(get(v))])
    z[, `:=`(y=get(v),t=as.integer(ano %in% pos))]
    z <- z[, if(uniqueN(ano)==length(c(pre,pos))) .SD, by=cod_ibge]
    if(!nrow(z)) return(data.table(desfecho=v,banda=bandas,tratados=0L,comparacao=0L,
        n_obs=0L,b=NA_real_,ep=NA_real_,ic_inf=NA_real_,ic_sup=NA_real_,p=NA_real_))
    rbindlist(lapply(bandas,function(h) {
      r <- diff_in_disc(z,h)
      data.table(desfecho=v,banda=h,tratados=r$n_trat,comparacao=r$n_mun-r$n_trat,
        n_obs=r$n_obs,b=r$b,ep=r$ep,ic_inf=r$ic_inf,ic_sup=r$ic_sup,p=r$p)
    }))
  }))
  gravar(tab,out,rotulo)
  invisible(tab)
}

historico <- function(cfg,out) {
  x <- ler_base("painel_finbra_ibge")
  stopifnot(!anyDuplicated(x,by=c("ibge6","ano")))
  gravar(x[,.(linhas=.N,com_contas=sum(totais_positivos),com_pop_e_contas=sum(is.finite(deficit_pc_2012))),ano],
         out,"cobertura")
  for(ref in c(2004,2010)) {
    # A LRF usa estritamente menos de 50 mil. Na transparência, excluir
    # eventuais casos exatamente no ponto de sobreposição da redação legal.
    b <- x[ano==ref & between(pop,40000,60000),.(ibge6,x=pop-50000)]
    z <- merge(x[totais_positivos==1 & pop>0],b,by="ibge6")
    z <- z[!is.na(x) & (ref==2004 | x!=0)]
    z[, `:=`(cod_ibge=ibge6,s=as.integer(x<0),tributaria_pc_2012=tributaria*fator_ipca_2012/pop,
             investimento_pc_2012=investimento*fator_ipca_2012/pop)]
    if(ref==2004) {
      pre <- 2002:2004; pos <- 2006:2008; nome <- "lrf_planejamento"
    } else {
      # Efeito de ter mais prazo. Apenas 2012 é um ano inteiro de contraste.
      pre <- 2008:2010; pos <- 2012; nome <- "lc131_prazo"
    }
    analise_local(z,pre,pos,c("deficit_pc_2012","tributaria_pc_2012","investimento_pc_2012"),
                  cfg$extensoes$bandas_pop,out,nome)
  }
}

painel_nacional <- function(cfg) {
  p <- ler_base("pop_ipca")
  a <- cfg$extensoes$ano_final
  ind <- unique(p[ano==a,ipca])
  stopifnot(length(ind)==1L)
  z <- merge(p,ler_base("instrumentos"),by=c("cod_ibge","ano"))
  z <- z[ano<=a & !cod_ibge %in% c(2605459L,5300108L) & is.finite(pop) & pop>0]
  z <- merge(z,ler_base("correntes"),by=c("cod_ibge","ano"),all.x=TRUE)
  z[, deflator:=ind/ipca]
  for (v in c("vl_convenios","vl_desembolso","corrente_empenhada"))
    z[, (paste0(v,"_pc")):=get(v)*deflator/pop]
  z[corrente_empenhada<=0,corrente_empenhada_pc:=NA_real_]
  stopifnot(!anyDuplicated(z,by=c("cod_ibge","ano")))
  z
}

convenios <- function(cfg,out) {
  d <- cfg$desenho
  z <- painel_nacional(cfg)
  b <- z[ano==d$ano_populacao & abs(pop-d$corte)<=cfg$amostra$janela,.(cod_ibge,x=pop-d$corte)]
  z <- merge(z[ano %in% cfg$anos],b,by="cod_ibge")
  z[,s:=as.integer(x<=0)]
  if(file.exists(base_csv("politica_2016")))
    z <- merge(z,ler_base("politica_2016"),by="cod_ibge",all.x=TRUE)
  gravar(z,out,"painel_instrumentos")
  analise_local(z,d$anos_pre,d$anos_pos,PRIMEIRO_ESTAGIO,cfg$extensoes$bandas_pop,out,"primeiro_estagio")
}

recente <- function(cfg,out) {
  m <- ler_base("municipios_2022_2026")
  stopifnot(!anyDuplicated(m$ibge))
  m[,completo:=dca_lista==1 & rgf_lista==1 & rreo_lista==1 & rcl_positiva==1]
  m[,divida_rcl_pct:=fifelse(rcl2025>0,100*divida_consolidada2025/rcl2025,NA_real_)]
  if(file.exists(base_csv("politica_2024")))
    m <- merge(m,ler_base("politica_2024"),by.x="ibge",by.y="cod_ibge",all.x=TRUE)
  gravar(m,out,"base_recente")
  j <- rbindlist(lapply(c(50000,65000),function(corte)
    rbindlist(lapply(cfg$extensoes$bandas_pop,function(h)
      m[completo==TRUE & abs(pop2026-corte)<=h,
        .(limiar=corte,banda=h,ate=sum(pop2026<=corte),acima=sum(pop2026>corte),n=.N)]))))
  gravar(j,out,"janelas_descritivas")
  gravar(m[!is.na(capag_previa2025),.N,by=capag_previa2025],out,"capag")
}

arcabouco <- function(cfg,out) {
  z <- painel_nacional(cfg)
  pre <- cfg$extensoes$anos_exposicao
  if (any(pre>=2023)) stop("A exposição precisa anteceder a reforma.")
  exp <- z[ano %in% pre,.(exposicao_100=mean(vl_desembolso_pc)/100,n_pre=.N),by=cod_ibge]
  x <- merge(z[ano %in% c(2021,2022,2024,2025)],exp[n_pre==length(pre)],by="cod_ibge")
  dem <- ler_base("municipios_2022_2026")[,.(cod_ibge=ibge,pop2022_sidra,
     pct_0_14_obs,pct_60mais_obs,cobertura_idade_pct)]
  x <- merge(x,dem,by="cod_ibge",all.x=TRUE)
  x[,pos:=as.integer(ano>=2024)]
  # 2023 é transição. Desfechos monetários a preços do ano final.
  gravar(x,out,"painel_exposicao")
  tab <- rbindlist(lapply(c("corrente_empenhada_pc","vl_desembolso_pc","n_convenios"),function(v){
    s <- x[is.finite(get(v)),.(ano,cod_ibge,pos,exposicao_100,y=get(v))]
    s <- s[,if(.N==4) .SD,by=cod_ibge]
    if(nrow(s)==0) stop("Falta cobertura em 2021, 2022, 2024 e 2025.")
    rbindlist(lapply(c(FALSE,TRUE),function(placebo){
      u <- if(placebo) copy(s[ano<=2022])[,pos:=as.integer(ano==2022)] else s
      m <- feols(y ~ pos:exposicao_100 | cod_ibge + ano, data=u, cluster=~cod_ibge)
      ct <- coeftable(m)
      data.table(desfecho=v,placebo_2022=placebo,n_mun=uniqueN(u$cod_ibge),n_obs=nrow(u),
                 b=ct[1,1],ep=ct[1,2],p=ct[1,4])
    }))
  }))
  gravar(tab,out,"associacoes_exploratorias")
  # Mesma amostra nas duas colunas. As características de 2022 podem afetar
  # a mudança posterior, enquanto os efeitos fixos absorvem seus níveis.
  a <- x[is.finite(corrente_empenhada_pc) & pop2022_sidra>0 &
         is.finite(pct_0_14_obs) & is.finite(pct_60mais_obs) &
         is.finite(cobertura_idade_pct)]
  a <- a[,if(.N==4) .SD,by=cod_ibge]
  a[,log_pop:=log(pop2022_sidra)]
  sens <- rbindlist(lapply(c(FALSE,TRUE),function(ajuste){
    f <- if(ajuste) corrente_empenhada_pc ~ pos:exposicao_100 +
       pos:log_pop + pos:pct_0_14_obs + pos:pct_60mais_obs + pos:cobertura_idade_pct | cod_ibge + ano else
       corrente_empenhada_pc ~ pos:exposicao_100 | cod_ibge + ano
    ct <- coeftable(feols(f,data=a,cluster=~cod_ibge))
    k <- which(rownames(ct) %in% c("pos:exposicao_100","exposicao_100:pos"))
    stopifnot(length(k)==1L)
    data.table(ajuste_censo=ajuste,n_mun=uniqueN(a$cod_ibge),n_obs=nrow(a),
               b=ct[k,1],ep=ct[k,2],p=ct[k,4])
  }))
  gravar(sens,out,"sensibilidade_censo2022")
}

# As transferências da CGU são uma fonte complementar. A categoria ampla da
# CGU não identifica sozinha as transferências voluntárias nem as assinaturas.
coleta_cgu <- function(cfg,out) {
  u <- cfg$download$urls
  cw <- fread(fonte(cfg,"tabmun.csv",u$siafi),sep=";",header=FALSE,select=c(1,5),
              colClasses="character",encoding="Latin-1")
  setnames(cw,c("siafi","cod_ibge"))
  cw <- unique(cw[,.(siafi=as.integer(siafi),cod_ibge=as.integer(cod_ibge))])
  cw <- cw[!is.na(cod_ibge) & !is.na(siafi)]
  if (anyDuplicated(cw$siafi)) stop("Chave SIAFI ambígua")
  meses <- cfg$extensoes$meses_cgu
  if(identical(meses,"todos")) meses <- format(seq(as.Date("2014-01-01"),as.Date("2026-10-01"),by="month"),"%Y%m")
  a <- rbindlist(lapply(meses,function(mes){
    msg("CGU • ",mes)
    if(!grepl("^[0-9]{4}(0[1-9]|1[0-2])$",mes)) stop("Competência inválida.")
    f <- fonte(cfg,paste0(mes,".zip"),paste0(u$cgu,"/",mes))
    cache <- paste0(f,".municipios.rds")
    if(file.exists(cache) && file.mtime(cache)>=max(file.mtime(f),file.mtime(file.path(cfg$dir$raw,"extensoes","tabmun.csv")),file.mtime("R/08_estudos.R"))) return(readRDS(cache))
    x <- ler_zip(f,sep=";",encoding="Latin-1",colClasses="character")
    setnames(x,normalizar(names(x)))
    exigir_colunas(x,c("tipo favorecido","tipo transferencia","codigo municipio siafi","valor transferido"),mes)
    x <- x[normalizar(`tipo favorecido`)=="administracao publica municipal"]
    x[,siafi:=as.integer(`codigo municipio siafi`)]
    x <- merge(x,cw,by="siafi",all.x=TRUE)
    if (!nrow(x) || all(is.na(x$cod_ibge))) stop("Sem vínculos SIAFI para ",mes)
    z <- x[,.(valor=sum(num_br(`valor transferido`)),registros=.N),
      by=.(siafi,cod_ibge,tipo=enc2utf8(`tipo transferencia`))][,competencia:=mes]
    if(!all(is.finite(z$valor))) stop("Valores não numéricos da CGU em ",mes)
    saveRDS(z,paste0(cache,".parcial"))
    if(!file.rename(paste0(cache,".parcial"),cache)) stop("Erro no cache da CGU • ",mes)
    z
  }))
  gravar(a,out,"cgu_mensal")
  a[,ano:=as.integer(substr(competencia,1,4))]
  cob <- a[,.(meses=uniqueN(competencia),sem_codigo=sum(is.na(cod_ibge)),total=sum(valor),
           municipios=uniqueN(cod_ibge,na.rm=TRUE)),by=ano]
  cob[,parcial:=meses!=12]
  gravar(cob,out,"cgu_cobertura")
  res <- a[!is.na(cod_ibge),.(valor=sum(valor),registros=sum(registros)),by=.(ano,cod_ibge,tipo)]
  gravar(merge(res,cob[,.(ano,parcial)],by="ano"),out,"cgu_anual")
}

executar_perfil <- function(cfg,perfil) {
  op <- list(rtn=resultado_tesouro,complementares=complementares,finbra=reconstruir_historico,capag=function(cfg,out) atualizar_capag(cfg),historico=historico,recente=recente,convenios=convenios,arcabouco=arcabouco,
             cgu=coleta_cgu,siconfi=coleta_siconfi,censo=function(cfg,out) atualizar_censo(cfg),
             atualizar=function(cfg,out) atualizar_nacionais(cfg))
  nomes <- if(perfil=="offline") c("historico","recente","convenios","arcabouco") else perfil
  for(n in nomes) {
    if(!n %in% names(op)) stop("Perfil desconhecido: ",n)
    dir <- file.path(cfg$dir$out,n)
    dir.create(dir,recursive=TRUE,showWarnings=FALSE)
    msg("Estudo: ",n)
    op[[n]](cfg,dir)
    writeLines(capture.output(sessionInfo()),file.path(dir,"sessionInfo.txt"))
    msg("Concluído: ",dir)
  }
}
