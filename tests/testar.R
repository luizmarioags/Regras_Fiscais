# Testes do pacote. Na raiz: Rscript tests/testar.R  (cerca de 1 minuto, sem internet)
if (!isTRUE(l10n_info()[["UTF-8"]])) for (l in c("C.UTF-8", "pt_BR.UTF-8", "en_US.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", l)))) break
library(testthat)
for (f in sort(list.files("R", "\\.R$", full.names = TRUE))) source(f, encoding = "UTF-8")
cfg <- iniciar_ambiente(simulado = TRUE, raiz = { d <- tempfile("proj"); dir.create(d); file.copy("config.yml", d); d })

test_that("números brasileiros", {
  expect_equal(num_br(c("1.234.567,89", "-3,5", "10.5", "", "0,00")), c(1234567.89, -3.5, 10.5, NA, 0))
})

test_that("raiz das contas vale nos dois ementários", {
  expect_equal(raiz_conta(c("1.0.0.0.00.00.00 - Receitas Correntes", "1.0.0.0.00.0.0 - Receitas Correntes",
    "1.7.0.0.00.00.00 - Transf", "3.0.00.00.00 - Despesas Correntes", "Total Receitas")), c("1", "1", "17", "3", NA))
  expect_equal(raiz_conta("Receitas Correntes", "RO1.0.0.0.00.0.0"), "1")
})

test_that("receita é líquida de deduções e o déficit fecha", {
  x <- data.table(cod_ibge = 1L, cod_conta = "", coluna = c("Receitas Brutas Realizadas", "Deduções - FUNDEB", "Receitas Brutas Realizadas"),
    conta = c("1.0.0.0.00.0.0 - Receitas Correntes", "1.0.0.0.00.0.0 - Receitas Correntes", "2.0.0.0.00.0.0 - Receitas de Capital"), valor = c(100, 20, 5))
  expect_equal(receitas_mun(x)$receita, 85)
  x[2, valor := -20]; expect_equal(receitas_mun(x)$receita, 85)   # dedução informada com sinal negativo
  g <- data.table(cod_ibge = 1L, cod_conta = "", coluna = c("Despesas Empenhadas", "Despesas Pagas", "Despesas Empenhadas"),
    conta = c("3.0.00.00.00 - Despesas Correntes", "3.0.00.00.00 - Despesas Correntes", "4.0.00.00.00 - Despesas de Capital"), valor = c(80, 70, 10))
  expect_equal(despesas_mun(g)$despesa, 90)
})

# painel simples para testar o estimador
painel <- function(n = 400, b = 0, conf = 50, dp = 100) {
  m <- data.table(cod_ibge = seq_len(n), x = round(runif(n, -10000, 10000)))[, s := as.integer(x <= 0)]
  p <- CJ(cod_ibge = m$cod_ibge, ano = 2014:2019)[m, on = "cod_ibge"][, t := as.integer(ano >= 2018)]
  p[, y := 200 + conf * s + 0.004 * x + rnorm(n, 0, 80)[cod_ibge] + 20 * t + b * s * t + rnorm(.N, 0, dp)][]
}

test_that("o diff-in-disc é igual ao RD na diferença quando o painel é completo", {
  set.seed(1); z <- painel(b = 60)
  a <- diff_in_disc(z, 10000)$b
  d <- em_diferenca(z); expect_equal(a, unname(coef(lm(dy ~ s * x, d))["s"]), tolerance = 1e-8)
  expect_equal(a, diff_in_disc(z, 10000, ef_municipio = TRUE)$b, tolerance = 1e-6)
})

test_that("recupera o efeito verdadeiro, ignora o confundidor fixo e cobre perto de 95%", {
  set.seed(2)
  r <- rbindlist(lapply(1:400, function(i) as.data.table(diff_in_disc(painel(b = 60), 10000)[c("b", "ep", "ic_inf", "ic_sup")])))
  expect_lt(abs(mean(r$b) - 60), 4 * sd(r$b) / 20)
  expect_gt(mean(r$ic_inf < 60 & r$ic_sup > 60), 0.91)
  expect_lt(abs(mean(r$ep) / sd(r$b) - 1), 0.12)
})

test_that("corte falso não mistura os dois lados do corte verdadeiro", {
  set.seed(3); z <- painel(n = 2000, b = 500)
  r <- placebo_corte(z, 45000, 50000, 4000); expect_lt(abs(r$b), 4 * r$ep)
})

test_that("do arquivo bruto ao resultado, com efeito conhecido", {
  source("simulacao/simular.R", encoding = "UTF-8", local = TRUE)
  simular_dados(cfg, n = 4000)
  dt <- passo_tratar(cfg)
  expect_false(any(dt$n_convenios > 60))              # OSCs não entram
  expect_true(all(dt[pop_base == 50000, s] == 1))     # 50.000 exatos é tratado
  a <- diff_in_disc(preparar(dt, "n_convenios", cfg), 10000); expect_lt(abs(a$b - EFEITO_CONVENIOS), 3.5 * a$ep)
  b <- diff_in_disc(preparar(dt, "deficit_pc", cfg), 10000);  expect_lt(abs(b$b - EFEITO_DEFICIT), 3.5 * b$ep)
  expect_gt(b$b / b$ep, 3)
})

test_that("coluna que sumiu da fonte gera erro claro", {
  expect_error(exigir_colunas(data.table(a = 1), "b", "fonte"), "faltam as colunas b")
})
cat("\nTodos os testes passaram.\n")
