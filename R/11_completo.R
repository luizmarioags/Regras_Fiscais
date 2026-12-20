plano_completo <- function(cfg) {
  perfil <- function(n,saida) {
    force(n)
    list(rodar=function() executar_perfil(cfg,n),saida=saida)
  }
  list(finbra=perfil("finbra",base_csv("painel_finbra_ibge")),
    nacionais=perfil("atualizar",base_csv(c("pop_ipca","instrumentos","municipios_2022_2026","correntes"))),
    censo=perfil("censo","outputs/origem_censo.txt"),
    dca_principal=list(rodar=function() passo_baixar(cfg),saida="outputs/manifesto_dados.csv"),
    tratamento=list(rodar=function() passo_tratar(cfg),saida="data/processed/painel.csv"),
    estimacao=list(rodar=function() passo_estimar(cfg),saida="data/processed/resultados.rds"),
    tabelas=list(rodar=function() passo_tabelas(cfg),saida="outputs/resumo.md"),
    figuras=list(rodar=function() passo_figuras(cfg),saida="outputs/figuras/f1_distribuicao.png"),
    pos_05=list(rodar=function() source("scripts/teto_arcabouco.R",local=TRUE,encoding="UTF-8"),
        saida=c("outputs/pos_05/resumo.md","outputs/teto/estimativas.csv","outputs/arcabouco/estimativas_comparaveis.csv")),
    rtn=perfil("rtn","outputs/rtn/rtn_anual.csv"),
    complementares=perfil("complementares","outputs/complementares/pib_cobertura.csv"),
    cgu=perfil("cgu","outputs/cgu/cgu_anual.csv"),
    siconfi=perfil("siconfi",c("outputs/siconfi/anuais.csv","outputs/siconfi/cobertura.csv")),
    graficos_rdd=list(rodar=function() source("scripts/graficos_rdd.R",local=TRUE,encoding="UTF-8"),
        saida="outputs/rdd/graficos_rdd.pdf"))
}
executar_completo <- function(cfg,plano=plano_completo(cfg)) {
  arq <- file.path(cfg$dir$out,"retomada.rds")
  log <- file.path(cfg$dir$out,"execucao.log")
  registrar <- function(...) {
    texto <- paste(format(Sys.time(),"%Y-%m-%d %H:%M:%S"),paste0(...,collapse=""))
    message(texto)
    cat(texto,"\n",file=log,append=TRUE)
  }
  marca <- tools::md5sum(c("config.yml",list.files(c("R","scripts"),"[.]R$",full.names=TRUE),
                             list.files("docs","[.]csv$",full.names=TRUE)))
  estado <- if(file.exists(arq)) tryCatch(readRDS(arq),error=function(e) NULL)
  if(is.null(estado) || !identical(estado$marca,marca) || !identical(estado$t$etapa,names(plano)) ||
     isTRUE(cfg$rever) || all(estado$t$situacao=="concluida")) {
    estado <- list(t=data.table(etapa=names(plano),situacao="pendente",inicio="",fim="",detalhe=""))
  }
  t <- as.data.table(estado$t)
  salvar <- function() {
    temp <- paste0(arq,".parcial")
    saveRDS(list(marca=marca,t=t),temp)
    if(!file.rename(temp,arq)) stop("Erro ao salvar retomada")
    fwrite(t,file.path(cfg$dir$out,"progresso.csv"),bom=TRUE)
  }
  registrar("Coleta nacional • pode levar vários dias. Execute scripts/coleta_completa.R outra vez para retomar.")
  feito <- function(x) all(file.exists(x) & file.size(x)>0)
  retomar <- TRUE
  for(i in seq_along(plano)) {
    item <- plano[[i]]
    rotulo <- paste0("[",i,"/",length(plano),"] ",names(plano)[i])
    if(retomar && t$situacao[i]=="concluida" && feito(item$saida)) {
      registrar(rotulo," • já concluída")
      next
    }
    if(retomar) t[i:nrow(t),situacao:="pendente"]
    retomar <- FALSE
    t[i,`:=`(situacao="executando",inicio=as.character(Sys.time()),fim="",detalhe="")]
    salvar()
    registrar(rotulo," • iniciada")
    set.seed(20161)
    problema <- tryCatch({
      item$rodar()
      if(!feito(item$saida)) stop("Faltou uma saída • ",paste(item$saida,collapse=", "))
      NULL
    },error=function(e) conditionMessage(e),interrupt=function(e) "Execução interrompida")
    t[i,fim:=as.character(Sys.time())]
    if(!is.null(problema)) {
      t[i,`:=`(situacao="pendente",detalhe=problema)]
      salvar()
      registrar(rotulo," • ",problema)
      stop("Etapa pendente • ",rotulo,". ",problema,call.=FALSE)
    }
    t[i,situacao:="concluida"]
    salvar()
    registrar(rotulo," • concluída")
    gc(verbose=FALSE)
  }
  writeLines(capture.output(sessionInfo()),file.path(cfg$dir$out,"sessionInfo.txt"))
  registrar("Resultados em outputs/resumo.md e outputs/pos_05/resumo.md")
  invisible(t)
}
