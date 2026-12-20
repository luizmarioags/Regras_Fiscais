# Passo 6: teto de gastos, arcabouço, LRF, convênios e resultado federal.
# Na raiz do projeto: source("scripts/teto_arcabouco.R", encoding = "UTF-8")
# Não baixa DCA nem altera o painel dos passos 1 a 5.
local({
  if(!file.exists("config.yml") || !file.exists("R/08_estudos.R"))
    stop("Abra a pasta do projeto que contém run_all.R, config.yml e R/08_estudos.R.")
  for(f in sort(list.files("R",pattern="[.]R$",full.names=TRUE))) source(f,local=TRUE,encoding="UTF-8")
  cfg <- iniciar_ambiente()
  dirout <- function(nome) {
    p <- file.path(cfg$dir$out,nome)
    dir.create(p,showWarnings=FALSE,recursive=TRUE)
    p
  }
  arqs <- c("painel_finbra_ibge","instrumentos","pop_ipca","municipios_2022_2026","correntes")
  falta <- arqs[!file.exists(base_csv(arqs))]
  if(length(falta)) stop("Agregados ausentes em data/base • ",paste(falta,collapse=", "),". Use a pasta do projeto atualizado.")
  msg("Análises posteriores ao passo 5 • lendo os agregados já disponíveis")
  executar_perfil(cfg,"offline")
  z <- painel_nacional(cfg)
  # Todas as exposições estão em centenas de reais por habitante a preços de 2025.
  stopifnot(cfg$extensoes$ano_final==2025)
  exp14 <- z[ano==2014 & is.finite(vl_desembolso_pc),
             .(cod_ibge,exposicao_100=vl_desembolso_pc/100,log_pop=log(pop))]
  jovens <- ler_base("painel_finbra_ibge")[ano==2010,.(ibge6,jovens=pct_0_14)]
  exp14[,ibge6:=cod_ibge%/%10L]
  exp14 <- merge(exp14,jovens,by="ibge6",all.x=TRUE)
  exp14 <- exp14[is.finite(jovens) & is.finite(log_pop)]
  teto <- dirout("teto")
  arc <- dirout("arcabouco")
  gravar(exp14,teto,"exposicao_2014")
  msg("Teto de gastos • 2015–2016 contra 2017–2019, com exposição de 2014")
  nacional <- merge(z[ano %in% 2015:2019],exp14,by="cod_ibge")
  contas <- file.path(cfg$dir$proc,"painel.csv")
  fiscal <- NULL
  if(file.exists(contas)) {
    p <- fread(contas,encoding="UTF-8",na.strings="")
    exigir_colunas(p,c("ano","cod_ibge","conta_valida","despesa_pc","investimento_pc","deficit_pc","hiato_pc"),"painel.csv")
    stopifnot(!anyDuplicated(p,by=c("cod_ibge","ano")))
    fiscal <- merge(p[ano %in% 2015:2019 & conta_valida==TRUE,
          .(cod_ibge,ano,despesa_pc,investimento_pc,deficit_pc,hiato_pc)],exp14,by="cod_ibge")
    msg("Painel local lido • ",nrow(p)," linhas. Somente as contas válidas entram em cada estimação.")
  } else msg("Painel fiscal local ausente. Serão produzidos os resultados nacionais com os agregados disponíveis.")

  # Uma única diferença por município. Em painel balanceado o coeficiente equivale
  # ao modelo com efeitos fixos de município e ano e pós × exposição.
  estimar <- function(base,v,amostra,pre,pos,controles,unidade,regra) {
    anos <- c(pre,pos)
    stopifnot(!anyDuplicated(base,by=c("ano","cod_ibge")))
    b <- base[ano %in% anos & is.finite(get(v)),c("cod_ibge","ano","exposicao_100",controles,v),with=FALSE]
    b <- b[complete.cases(b)]
    b <- b[,if(.N==length(anos)) .SD,by=cod_ibge]
    if(uniqueN(b$cod_ibge)<15L || uniqueN(b$exposicao_100)<2L) {
      warning("Amostra insuficiente para ",v)
      return(NULL)
    }
    setnames(b,v,"y")
    contrastes <- list(principal=list(pre,pos),placebo=list(pre[1],pre[2]))
    if(regra=="Teto") contrastes$somente_2017 <- list(pre,2017L)
    for(a in setdiff(anos,max(pre))) contrastes[[paste0("ano_",a)]] <- list(max(pre),a)
    rbindlist(lapply(names(contrastes),function(nome) {
      pares <- contrastes[[nome]]
      delta <- b[,.(dy=mean(y[ano %in% pares[[2]]])-mean(y[ano %in% pares[[1]]])),
                 by=c("cod_ibge","exposicao_100",controles)]
      stopifnot(nrow(delta)==uniqueN(b$cod_ibge))
      rbindlist(lapply(c(FALSE,TRUE),function(ajuste) {
        f <- reformulate(c("exposicao_100",if(ajuste) controles),response="dy")
        m <- fixest::feols(f,data=delta,vcov="hetero")
        co <- fixest::coeftable(m)
        if(!"exposicao_100" %in% rownames(co)) return(NULL)
        r <- co["exposicao_100",]
        ic <- confint(m,parm="exposicao_100",level=.95)
        data.table(regra=regra,amostra=amostra,desfecho=v,unidade=unidade,teste=nome,
          antes=paste(pares[[1]],collapse=","),depois=paste(pares[[2]],collapse=","),
          ajuste=ajuste,n_mun=nrow(delta),b=unname(r[1]),ep=unname(r[2]),p=unname(r[4]),
          ic_inf=ic[1,1],ic_sup=ic[1,2])
      }))
    }))
  }
  teto_nac <- rbindlist(lapply(c("vl_desembolso_pc","n_convenios"),function(v)
    estimar(nacional,v,"Brasil",2015:2016,2017:2019,c("log_pop","jovens"),
            if(v=="n_convenios") "instrumentos" else "R$ 2025/hab.","Teto")))
  teto_fisc <- if(!is.null(fiscal)) rbindlist(lapply(c("despesa_pc","investimento_pc","deficit_pc","hiato_pc"),function(v)
    estimar(fiscal,v,"Janela do CAUC",2015:2016,2017:2019,c("log_pop","jovens"),
      paste0("R$ ",max(cfg$desenho$anos_pos),"/hab."),"Teto")))
  t <- rbindlist(list(teto_nac,teto_fisc),fill=TRUE)
  if(!nrow(t)) stop("Sem amostra para o teto de gastos.")
  gravar(t,teto,"estimativas")
  gravar(t[teste %in% c("principal","placebo","somente_2017")],teto,"principal_e_placebos")
  msg("Arcabouço • exposição anterior, controles do Censo 2022 e contrastes anuais")
  u <- fread(file.path(arc,"painel_exposicao.csv"))
  u[,log_pop:=log(pop2022_sidra)]
  a <- rbindlist(lapply(c("corrente_empenhada_pc","vl_desembolso_pc","n_convenios"),function(v)
    estimar(u,v,"Brasil",2021:2022,2024:2025,c("log_pop","pct_0_14_obs","pct_60mais_obs","cobertura_idade_pct"),
       if(v=="n_convenios") "instrumentos" else "R$ 2025/hab.","Arcabouço")))
  gravar(a,arc,"estimativas_comparaveis")
  tabela <- rbind(t,a)
  raiz <- dirout("pos_05")
  gravar(tabela,raiz,"todos_os_contrastes")
  gravar(tabela[teste=="principal"],raiz,"resultados_principais")
  rotulos <- c(vl_desembolso_pc="Desembolsos por habitante",n_convenios="Instrumentos assinados",
    despesa_pc="Despesa por habitante",deficit_pc="Déficit por habitante",investimento_pc="Investimento por habitante",
    hiato_pc="Hiato fiscal por habitante",corrente_empenhada_pc="Despesa corrente por habitante")
  for(reg in unique(tabela$regra)) {
    d <- copy(tabela[regra==reg & startsWith(teste,"ano_") & ajuste==TRUE])
    d[, `:=`(periodo=as.numeric(depois),titulo=paste0(rotulos[desfecho],"\n",amostra," • ",unidade))]
    g <- ggplot(d,aes(x=periodo,y=b))+
      geom_hline(yintercept=0,colour="grey55")+
      geom_vline(xintercept=if(reg=="Teto")2016.5 else 2023,linetype=2,colour="#ac5126")+
      geom_errorbar(aes(ymin=ic_inf,ymax=ic_sup),width=.14,colour="#125a74")+
      geom_point(size=2.6,colour="#125a74")+
      scale_x_continuous(breaks=sort(unique(d$periodo)))+
      facet_wrap(~titulo,scales="free_y",ncol=2)+
      labs(title=paste(reg,"• mudança associada à exposição prévia"),x=NULL,y="Coeficiente com IC de 95%",
           subtitle=paste0("Por R$ 100 adicionais por habitante de exposição. Ano de referência ",if(reg=="Teto")2016 else 2022,"."),
           caption="Ajuste demográfico. As associações não identificam um efeito causal.")+
      theme_minimal(base_size=11)+theme(panel.grid.minor=element_blank(),strip.text=element_text(face="bold"))
    ggsave(file.path(if(reg=="Teto") teto else arc,"contrastes_anuais.png"),g,width=10,height=3.1*ceiling(uniqueN(d$titulo)/2)+1.2,dpi=160)
  }
  # A planilha federal é independente dos resultados municipais.
  federal <- dirout("rtn")
  rtn_status <- tryCatch({
    if(!file.exists(base_csv("rtn_mensal")) || file.exists(file.path(cfg$dir$raw,"extensoes","rtn.xlsx"))) {
      if(!requireNamespace("readxl",quietly=TRUE)) install.packages("readxl",repos="https://cloud.r-project.org")
      if(exists("resultado_tesouro",mode="function")) {
        resultado_tesouro(cfg,federal)
        r <- fread(file.path(federal,"rtn_mensal.csv"))
      } else {
        f <- fonte(cfg,"rtn.xlsx",cfg$download$urls$rtn)
        plan <- readxl::read_excel(f,sheet="1.1-A",col_names=FALSE,col_types="text",.name_repair="minimal")
        linha <- function(k) as.numeric(unlist(plan[k,-1],use.names=FALSE))
        stopifnot(grepl("resultado primario",normalizar(plan[[1]][66])))
        r <- data.table(mes=as.IDate(linha(5),origin="1899-12-30"),reparticao=linha(29),receita_liquida=linha(38),
          despesa=linha(39),discricionarias=linha(65),primario=linha(66))
        r[,ano:=year(mes)]
        r <- r[ano>=2014]
      }
    } else r <- ler_base("rtn_mensal")
    stopifnot(nrow(r)>=144,!anyDuplicated(r$mes),all(is.finite(r$primario)),
              max(abs(r$receita_liquida-r$despesa-r$primario))<.1)
    gravar(r,federal,"rtn_mensal")
    anual <- r[,c(list(meses=.N),lapply(.SD,sum)),by=ano,.SDcols=c("receita_liquida","despesa","discricionarias","primario","reparticao")]
    anual[,regime:=fcase(ano<=2016,"Antes do teto",ano<=2019,"Teto inicial",ano<=2022,"Teto de 2020 a 2022",
                    ano==2023,"Transição",default="Arcabouço")]
    anual[,parcial:=meses!=12]
    gravar(anual,federal,"rtn_anual")
    gravar(anual[parcial==FALSE,.(anos=.N,primario_medio=mean(primario),despesa_media=mean(despesa),
         receita_liquida_media=mean(receita_liquida),discricionarias_media=mean(discricionarias)),by=regime],federal,"medias_regime")
    g <- ggplot(anual[parcial==FALSE],aes(ano,primario/1000))+geom_col(fill="#156670")+
      geom_hline(yintercept=0)+geom_vline(xintercept=c(2016.5,2023.5),linetype=2,colour="#a54520")+
      labs(title="Resultado primário do Governo Central",subtitle="Acima da linha • anos completos",x=NULL,
      y="R$ bilhões de outubro de 2026",caption="Tesouro Nacional • RTN 1.1-A")+theme_minimal()
    ggsave(file.path(federal,"primario_federal.png"),g,width=9,height=5,dpi=160)
    "Série do RTN disponível em ../rtn. As médias por regime incluem apenas anos completos. Valores em milhões de reais de outubro de 2026."
  },error=function(e) paste("RTN pendente.",conditionMessage(e)))
  txt <- function(x) formatC(x,digits=3,format="f",decimal.mark=",")
  linhas <- tabela[teste=="principal",sprintf("| %s | %s | %s | %s | %d | %s | [%s, %s] | %s |",
     regra,amostra,rotulos[desfecho],ifelse(ajuste,"Sim","Não"),n_mun,txt(b),txt(ic_inf),txt(ic_sup),txt(p))]
  writeLines(enc2utf8(c("# Teto e arcabouço fiscal","",
    "As regras são federais. A análise municipal mede associação com exposição prévia aos desembolsos do Transferegov. Cada coeficiente mostra a mudança associada a R$ 100 adicionais por habitante de exposição a preços de 2025. A medida inclui recursos de naturezas distintas e não isola transferências discricionárias.","",
    "## Teto de gastos","",
    "Exposição de 2014. Comparam-se 2015–2016 e 2017–2019. O ajuste usa o log da população de 2014 e a parcela de jovens em 2010. O teste restrito a 2017 antecede a alteração do CAUC de 2018. A seleção da janela do CAUC usa população de 2017, já sob o teto. A análise nacional de instrumentos evita essa seleção.",
    if(is.null(fiscal)) "Painel local ausente. Rode novamente nesta pasta depois do passo 2 para incluir contas municipais." else
      "Os indicadores fiscais municipais usam o painel local, em reais por habitante a preços do último ano da janela principal do CAUC.","",
    "## Arcabouço fiscal","",
    "Exposição média de 2017–2019. Comparam-se 2021–2022 e 2024–2025, excluindo a transição de 2023. O ajuste usa população, idade e cobertura etária de 2022. Os valores monetários nacionais usam reais de 2025 por habitante.","",
    "| Regra | Amostra | Desfecho | Ajuste | Municípios | Coef. | IC 95% | p |","|---|---|---|---|---:|---:|---:|---:|",linhas,"",
    "O arquivo todos_os_contrastes.csv inclui o placebo anterior e as diferenças por ano. Cada regressão usa um painel balanceado por desfecho e erros robustos sobre uma diferença por município. Os intervalos são individuais. A existência de tendências anteriores ou sensibilidade aos controles limita a interpretação. Estas comparações não demonstram causalidade nem aferem o cumprimento legal do limite federal.","",
    rtn_status,"","A LRF, o primeiro estágio dos convênios e a cobertura recente estão nas pastas historico, convenios e recente.")),
    file.path(raiz,"resumo.md"),useBytes=TRUE)
  msg(rtn_status)
  msg("Resultados • ",file.path(raiz,"resumo.md"))
})
