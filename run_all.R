# Roda o exercício inteiro. Na raiz do projeto:
#   Rscript run_all.R                  baixa, trata, estima, tabelas e figuras
#   Rscript run_all.R --simulado       teste rápido com dados inventados (pastas *_simulado)
#   Rscript run_all.R --de=2           pula o download (2 tratar, 3 estimar, 4 tabelas, 5 figuras,
#                                      6 teto e arcabouço, 7 gráficos de descontinuidade)
#   Rscript run_all.R --ate=1          só baixa
# No RStudio: defina `ARGS <- c("--simulado")` e use source("run_all.R").

if (!isTRUE(l10n_info()[["UTF-8"]]))
  for (l in c("C.UTF-8", "pt_BR.UTF-8", "en_US.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", l)))) break

args <- if (exists("ARGS")) ARGS else commandArgs(trailingOnly = TRUE)
desconhecidos <- args[!grepl("^--(simulado|perfil=[a-z0-9]+|rever-vazios|de=[1-7]|ate=[1-7])$", args)]
if (length(desconhecidos)) stop("Argumento não reconhecido: ", paste(desconhecidos, collapse = " "))
opc <- function(n, padrao) { a <- grep(paste0("^--", n, "="), args, value = TRUE); if (length(a)) as.integer(sub(".*=", "", a[1])) else padrao }

falta <- setdiff(c("data.table", "fixest", "ggplot2", "curl", "jsonlite", "yaml"), rownames(installed.packages()))
if (length(falta)) stop("Instale antes: install.packages(c(", paste0('"', falta, '"', collapse = ", "), "))")

for (f in sort(list.files("R", "\\.R$", full.names = TRUE))) source(f, encoding = "UTF-8")
cfg <- iniciar_ambiente(simulado = "--simulado" %in% args)
set.seed(20161)

cfg$rever <- "--rever-vazios" %in% args
perfil <- sub("^--perfil=", "", grep("^--perfil=",args,value=TRUE))
if(length(perfil)) {
  if(length(perfil)!=1L || cfg$simulado || any(grepl("^--(de|ate)=",args)))
    stop("Use um só perfil e não combine com --simulado, --de ou --ate.")
  if(perfil=="posterior") source("scripts/teto_arcabouco.R",local=TRUE,encoding="UTF-8") else executar_perfil(cfg,perfil)
} else {
ultimo <- if(cfg$simulado) 5L else 7L
if(opc("ate",ultimo)>ultimo) stop("As etapas 6 e 7 requerem dados reais.")
if(opc("de",1)>opc("ate",ultimo)) stop("--de deve ser menor ou igual a --ate.")
passos <- list(passo_baixar, passo_tratar, passo_estimar, passo_tabelas, passo_figuras,
               function(cfg) source("scripts/teto_arcabouco.R",local=TRUE,encoding="UTF-8"),
               function(cfg) source("scripts/graficos_rdd.R",local=TRUE,encoding="UTF-8"))
if (cfg$simulado) {
  source("simulacao/simular.R", encoding = "UTF-8")
  passos[[1]] <- simular_dados
}
for (i in seq(opc("de", 1), opc("ate", ultimo))) {
  msg("=== Passo ", i, " ===")
  passos[[i]](cfg)
}
writeLines(capture.output(sessionInfo()), file.path(cfg$dir$out, "sessionInfo.txt"))
msg("Fim. Resultados em ",cfg$dir$out," (comece por resumo.md)")

}
