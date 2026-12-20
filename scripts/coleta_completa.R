# Reconstrói tudo a partir das fontes, com coletas nacionais longas (vários dias).
# Na raiz do projeto: source("scripts/coleta_completa.R", encoding = "UTF-8")
# Para refazer só as análises com os dados incluídos: Rscript run_all.R --de=3
local({
  if(!file.exists("config.yml")) stop("Abra a pasta que contém run_all.R no RStudio ou no Positron.")
  options(timeout=max(1800,getOption("timeout",60)))
  if(!length(getOption("repos")) || any(getOption("repos")=="@CRAN@")) options(repos=c(CRAN="https://cloud.r-project.org"))
  if(file.access(.libPaths()[1],2L)!=0L) {
    pasta <- strsplit(Sys.getenv("R_LIBS_USER"),.Platform$path.sep,fixed=TRUE)[[1]][1]
    if(is.na(pasta)||!nzchar(pasta)) pasta <- file.path(path.expand("~"),"R","library")
    dir.create(pasta,recursive=TRUE,showWarnings=FALSE)
    .libPaths(c(pasta,.libPaths()))
  }
  instalar <- function(p) {
    falta <- setdiff(p,rownames(installed.packages()))
    for(n in intersect(p,c("mdbr","censobr"))) {
      min_v <- if(n=="mdbr") "0.4.0" else "1.0.0"
      if(!n %in% falta && packageVersion(n)<min_v) falta <- c(falta,n)
    }
    if(length(falta)) install.packages(falta,lib=.libPaths()[1],dependencies=NA)
  }
  instalar(c("data.table","fixest","ggplot2","curl","jsonlite","yaml","readxl","mdbr","nanoparquet","rdrobust","rddensity"))
  tryCatch(instalar(c("censobr","dplyr","arrow")),error=function(e) message(conditionMessage(e)))
  for(f in sort(list.files("R","[.]R$",full.names=TRUE))) source(f,local=TRUE,encoding="UTF-8")
  cfg <- iniciar_ambiente()
  cfg$rever <- FALSE
  executar_completo(cfg)
})
