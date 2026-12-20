if (!isTRUE(l10n_info()[["UTF-8"]])) for (l in c("C.UTF-8", "pt_BR.UTF-8", "en_US.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", l)))) break
# Execute na raiz do projeto, sem rede.
library(testthat)
for (f in sort(list.files("R","[.]R$",full.names=TRUE))) source(f,encoding="UTF-8")
cfg <- iniciar_ambiente()
test_that("a regra de pessoal preserva a precisão e a referência de 2021", {
  r <- data.table(cod_conta=c("DespesaComPessoalTotal","ReceitaCorrenteLiquidaAjustada","DespesaComPessoalTotal"),
                  coluna=c("Valor","Valor","Sobre a RCL Ajustada"),valor=c(54004,100000,54),periodicidade="S")
  expect_equal(indicadores_pessoal(r)$dtp_pct,54.004)
  expect_true(is.na(campo_relatorio(r,"ausente")))
  x <- CJ(cod_ibge=1:3,ano=c(2021L,2023L,2026L,2032L))
  x[, `:=`(dtp_pct=c(54,56,NA_real_)[cod_ibge],parcial=ano==2026)]
  z <- ajuste_pessoal(x)
  expect_equal(z[ano==2021,acima_2021],c(0L,1L,NA_integer_))
  expect_equal(z[cod_ibge==2 & ano==2023,referencia_pct],55.8)
  expect_equal(z[cod_ibge==2 & ano==2032,referencia_pct],54)
  expect_true(all(is.na(z[parcial==TRUE | cod_ibge!=2,referencia_pct])))
})
test_that("o desenho principal encontra os agregados e mantém a janela", {
  expect_true(usar_agregados(cfg))
  ids <- municipios_janela(cfg)
  expect_gt(length(ids),100L)
  z <- ler_base("instrumentos")[cod_ibge %in% ids & ano %in% cfg$anos]
  expect_equal(nrow(z),length(ids)*length(cfg$anos))
  expect_false(anyDuplicated(z,by=c("cod_ibge","ano"))>0)
  expect_true(all(z$algum_convenio==(z$n_convenios>0)))
  expect_true(all(ler_base("pop_ipca")[ano==2023,fonte_pop]=="proxy_censo_2022"))
  expect_equal(cfg$desenho$corte_fpm,50941)
})
test_that("as somas populacionais são compatíveis com o SIDRA", {
  m <- ler_base("municipios_2022_2026")
  expect_equal(anyDuplicated(m$ibge),0L)
  expect_gt(m[!is.na(pop2022_sidra),.N],5500)
  expect_true(m[!is.na(pop2022_sidra),all(pop2022_setores==pop2022_sidra)])
  expect_true(all(m$n_jovens+m$n_idosos<=m$n_idade,na.rm=TRUE))
})
test_that("as URLs dos arquivos do Transferegov apontam para ZIPs atuais", {
  caixa <- new.env(parent=environment(baixar_transferegov))
  caixa$links <- character()
  caixa$baixar <- function(url,...) caixa$links <- c(caixa$links,url)
  coleta <- baixar_transferegov
  environment(coleta) <- caixa
  coleta(cfg)
  expect_equal(length(caixa$links),3L)
  expect_true(all(grepl("/dadosgov/siconv_(proposta|convenio|desembolso)[.]zip$",caixa$links)))
})
test_that("o painel do arcabouço exclui a transição e isola o placebo", {
  d <- tempfile()
  dir.create(d)
  arcabouco(cfg,d)
  p <- fread(file.path(d,"painel_exposicao.csv"))
  expect_equal(sort(unique(p$ano)),c(2021L,2022L,2024L,2025L))
  expect_true(all(p$pos==(p$ano>=2024)))
  expect_true(all(p[,uniqueN(exposicao_100),by=cod_ibge]$V1==1))
  z <- fread(file.path(d,"associacoes_exploratorias.csv"))
  expect_true(all(z$n_obs==z$n_mun*ifelse(z$placebo_2022,2,4)))
  unlink(d,recursive=TRUE)
})

test_that("o contraste do arcabouço coincide com a regressão das médias em diferenças",{
  out <- tempfile()
  dir.create(out)
  arcabouco(cfg,out)
  a <- fread(file.path(out,"painel_exposicao.csv"))
  z <- a[is.finite(corrente_empenhada_pc) & pop2022_sidra>0 &
         is.finite(pct_0_14_obs) & is.finite(pct_60mais_obs) & is.finite(cobertura_idade_pct),
         if(.N==4) .(dy=mean(corrente_empenhada_pc[pos==1])-mean(corrente_empenhada_pc[pos==0]),
              exp100=first(exposicao_100), lp=log(first(pop2022_sidra)),j=first(pct_0_14_obs),
              i=first(pct_60mais_obs),cob=first(cobertura_idade_pct)),by=cod_ibge]
  s <- fread(file.path(out,"sensibilidade_censo2022.csv"))
  expect_equal(s$n_mun,rep(nrow(z),2))
  expect_equal(s$b,unname(c(coef(lm(dy~exp100,z))[2],coef(lm(dy~exp100+lp+j+i+cob,z))[2])),tolerance=1e-6)
  unlink(out,recursive=TRUE)
})
