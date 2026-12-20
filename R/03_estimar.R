# Passo 3: estimadores. Grembi, Nannicini e Troiano (2016), eq. (1):
#   Y = d0 + d1 X + S(g0 + g1 X) + T[a0 + a1 X + S(b0 + b1 X)] + e,  |X| <= h
# X = população - corte, S = 1 abaixo do corte, T = 1 depois da mudança.
# b0 é o efeito de afrouxar a regra. Erros-padrão agrupados por município.

suppressPackageStartupMessages(library(fixest))
setFixest_notes(FALSE)

DESFECHOS <- c(
  algum_convenio   = "Assinou convênio (0/1)",
  n_convenios      = "Convênios assinados (nº)",
  vl_convenios_pc  = "Convênios assinados (R$ pc)",
  vl_desembolso_pc = "Desembolso recebido (R$ pc)",
  deficit_pc       = "Déficit (R$ pc)",
  deficit_fin_pc   = "Déficit sem oper. de crédito e amortização (R$ pc)",
  hiato_pc         = "Hiato fiscal (R$ pc)",
  despesa_pc       = "Despesa total (R$ pc)",
  investimento_pc  = "Investimento (R$ pc)",
  pessoal_pc       = "Pessoal (R$ pc)",
  tributos_pc      = "Receita tributária (R$ pc)",
  iptu_pc          = "IPTU (R$ pc)",
  iss_pc           = "ISS (R$ pc)",
  transf_pc        = "Transferências (R$ pc)"
)
PRIMEIRO_ESTAGIO <- c("algum_convenio", "n_convenios", "vl_convenios_pc", "vl_desembolso_pc")
CONTAS <- setdiff(names(DESFECHOS), PRIMEIRO_ESTAGIO)

# Amostra de um desfecho: anos pedidos, municípios com anos suficientes, winsorização.
# A exigência de contas válidas vale também para convênios, para que o primeiro
# estágio e o resultado fiscal usem os mesmos municípios.
preparar <- function(dt, y, cfg, anos_pre = cfg$desenho$anos_pre, anos_pos = cfg$desenho$anos_pos,
                     winsor = cfg$amostra$winsor, min_pre = cfg$amostra$min_anos_pre,
                     min_pos = cfg$amostra$min_anos_pos) {
  z <- dt[ano %in% c(anos_pre, anos_pos) & conta_valida == TRUE]
  z[, `:=`(y = as.numeric(get(y)), t = as.integer(ano %in% anos_pos))]
  z <- z[is.finite(y)]
  z[, `:=`(n0 = sum(t == 0), n1 = sum(t == 1)), by = cod_ibge]
  z <- z[n0 >= min(min_pre, length(anos_pre)) & n1 >= min(min_pos, length(anos_pos))]
  if (winsor > 0 && uniqueN(z$y) > 2) z[, y := winsorizar(y, winsor), by = ano]
  z[]
}

diff_in_disc <- function(z, h, ef_municipio = FALSE, controle = NULL, triangular = FALSE, donut = 0) {
  a <- z[abs(x) <= h & abs(x) >= donut]
  a[, w := if (triangular) pmax(1 - abs(x) / h, 1e-6) else 1]
  vazio <- list(b = NA_real_, ep = NA_real_, p = NA_real_, ic_inf = NA_real_, ic_sup = NA_real_,
                n_mun = uniqueN(a$cod_ibge), n_trat = uniqueN(a[s == 1]$cod_ibge),
                n_obs = nrow(a), media = NA_real_, h = h)
  if (min(vazio$n_trat, vazio$n_mun - vazio$n_trat) < 10) return(vazio)
  a[, xk := x / 1000]
  ctl <- if (is.null(controle)) "" else paste0(" + ", controle)
  f <- if (ef_municipio) paste0("y ~ t:s + t:xk + t:s:xk", ctl, " | cod_ibge + ano")
       else paste0("y ~ s + xk + s:xk + t + t:s + t:xk + t:s:xk", ctl)
  if (uniqueN(a$y)<2L || any(a[,uniqueN(x),by=s]$V1<2L)) return(vazio)
  m <- feols(as.formula(f), a, cluster = ~cod_ibge, weights = ~w)
  ct <- coeftable(m); i <- which(rownames(ct) %in% c("s:t", "t:s"))
  if (length(i)!=1L) return(vazio)
  ic <- ct[i, 1] + c(-1, 1) * qt(0.975, vazio$n_mun - 1) * ct[i, 2]
  modifyList(vazio, list(b = ct[i, 1], ep = ct[i, 2], p = ct[i, 4], ic_inf = ic[1], ic_sup = ic[2],
                         media = a[s == 1 & t == 0, mean(y)]))
}

# Primeira diferença por município (média depois - média antes). Com população fixa,
# o diff-in-disc é um RDD comum sobre esta variável.
em_diferenca <- function(z) z[, .(dy = mean(y[t == 1]) - mean(y[t == 0]), x = x[1], s = s[1]), by = cod_ibge]

# Banda por validação cruzada (Ludwig e Miller, 2007). Cada município é previsto só por
# vizinhos do mesmo lado e mais longe do corte, como se ele próprio estivesse no corte.
banda_cv <- function(z, grade) {
  d <- em_diferenca(z)
  # avalia só perto do corte: metade mais próxima de cada lado, na maior banda
  d <- d[abs(x) <= 2 * max(grade)]
  avalia <- d[abs(x) <= max(grade), .(cod_ibge, lim = as.double(median(abs(x)))), by = s]
  alvo <- merge(d, avalia, by = c("cod_ibge", "s"))[abs(x) <= lim]
  prever <- function(x0, lado, h) {
    viz <- if (lado == 1) d[s == 1 & x < x0 & x >= x0 - h] else d[s == 0 & x > x0 & x <= x0 + h]
    if (nrow(viz) < 8) return(NA_real_)
    cf <- .lm.fit(cbind(1, viz$x - x0), viz$dy)$coefficients
    cf[1]
  }
  prev <- sapply(grade, function(h) mapply(prever, alvo$x, alvo$s, MoreArgs = list(h = h)))
  # compara as bandas nos mesmos municípios; bandas que preveem poucos pontos saem
  cobre <- colMeans(!is.na(prev)) >= 0.8
  if (!any(cobre)) return(list(h = max(grade), curva = data.table(h = grade, eqm = NA_real_)))
  comum <- rowSums(is.na(prev[, cobre, drop = FALSE])) == 0
  eqm <- rep(NA_real_, length(grade))
  eqm[cobre] <- colMeans((alvo$dy[comum] - prev[comum, cobre, drop = FALSE])^2)
  list(h = grade[which.min(eqm)], curva = data.table(h = grade, eqm = eqm))
}

# Banda ótima e intervalo robusto de Calonico, Cattaneo e Titiunik, se rdrobust existir.
rd_robusto <- function(z) {
  if (!requireNamespace("rdrobust", quietly = TRUE)) return(NULL)
  d <- em_diferenca(z)
  # rdrobust mede direita - esquerda; o tratado está à esquerda, então inverte o sinal de x.
  # Com população = corte tratada, desloca meio habitante.
  r <- tryCatch(rdrobust::rdrobust(d$dy, -(d$x - 0.5)), error = identity)
  if (inherits(r, "error")) { warning("rdrobust: ", conditionMessage(r), call. = FALSE); return(NULL) }
  list(b = r$coef[1, 1], ep = r$se[3, 1], p = r$pv[3, 1], ic_inf = r$ci[3, 1], ic_sup = r$ci[3, 2],
       h = r$bws[1, 1], n_mun = sum(r$N_h))
}

# Coeficiente ano a ano, com efeito fixo de município e 2017 como referência.
estudo_evento <- function(dt, y, cfg, h) {
  pos <- c(cfg$desenho$anos_pos, cfg$desenho$anos_extensao)
  z <- preparar(dt, y, cfg, anos_pos = pos)[abs(x) <= h]
  ref <- max(cfg$desenho$anos_pre)
  # dummies de ano x (s, x, s*x), exceto o ano de referência
  for (a in setdiff(unique(z$ano), ref)) {
    d <- as.integer(z$ano == a)
    set(z, j = paste0("s_", a), value = d * z$s)
    set(z, j = paste0("x_", a), value = d * z$x / 1000)
    set(z, j = paste0("sx_", a), value = d * z$s * z$x / 1000)
  }
  m <- feols(as.formula(paste("y ~", paste(grep("^(s|x|sx)_[0-9]{4}$", names(z), value = TRUE), collapse = " + "),
                              "| cod_ibge + ano")), z, cluster = ~cod_ibge)
  ct <- as.data.table(coeftable(m), keep.rownames = "termo")
  setnames(ct, 2:5, c("b", "ep", "tval", "p"))
  ct <- ct[grepl("^s_[0-9]{4}$", termo)][, ano := as.integer(gsub("\\D", "", termo))]
  q <- qt(0.975, uniqueN(z$cod_ibge) - 1)
  pre <- ct[ano < ref, termo]
  wp <- if (length(pre)) wald(m, paste0("^(", paste(pre, collapse = "|"), ")$"), print = FALSE)$p else NA_real_
  res <- rbind(ct[, .(ano, b, ic_inf = b - q * ep, ic_sup = b + q * ep)],
               data.table(ano = ref, b = 0, ic_inf = 0, ic_sup = 0))[order(ano)]
  list(coef = res, p_pre = wp)
}

# Corte falso: usa só municípios que estão do mesmo lado do corte verdadeiro.
placebo_corte <- function(z, falso, corte, h) {
  a <- copy(z); pop <- a$x + corte
  a <- a[if (falso < corte) pop <= corte else pop > corte]
  a[, x := x + corte - falso][, s := as.integer(x <= 0)]
  diff_in_disc(a, h)
}

linha <- function(r, ...) as.data.table(c(list(...), r[c("b", "ep", "p", "ic_inf", "ic_sup", "n_mun", "n_trat", "media", "h")]))

passo_estimar <- function(cfg, dt = fread(file.path(cfg$dir$proc, "painel.csv"))) {
  E <- cfg$estimacao; D <- cfg$desenho; res <- list()
  zs <- setNames(lapply(names(DESFECHOS), function(y) preparar(dt, y, cfg)), names(DESFECHOS))

  msg("Estimação: bandas por validação cruzada")
  hs <- lapply(zs, banda_cv, grade = E$bandas_cv)
  res$bandas <- rbindlist(lapply(hs, `[[`, "curva"), idcol = "desfecho")
  h1 <- vapply(hs, `[[`, 0, "h")

  msg("Estimação: resultados principais")
  res$principal <- rbindlist(lapply(names(zs), function(y) {
    rr <- rd_robusto(zs[[y]])
    rbindlist(list(
      linha(diff_in_disc(zs[[y]], h1[[y]]), desfecho = y, metodo = "cv"),
      linha(diff_in_disc(zs[[y]], E$banda_fixa), desfecho = y, metodo = "fixa"),
      if (!is.null(rr)) as.data.table(c(list(desfecho = y, metodo = "rdrobust"), rr))), fill = TRUE)
  }))

  msg("Estimação: ano a ano, placebos e robustez")
  alvo <- c("algum_convenio", "vl_convenios_pc", "deficit_pc", "hiato_pc")
  ev <- lapply(setNames(alvo, alvo), function(y) estudo_evento(dt, y, cfg, h1[[y]]))
  res$evento <- rbindlist(lapply(ev, `[[`, "coef"), idcol = "desfecho")
  res$p_pre <- data.table(desfecho = alvo, p_pre = vapply(ev, `[[`, 0, "p_pre"))

  np <- length(D$anos_pre); k <- floor(np / 2)
  res$placebo_tempo <- if (np >= 4) rbindlist(lapply(names(zs), function(y) {
    z <- preparar(dt, y, cfg, anos_pre = head(D$anos_pre, np - k), anos_pos = tail(D$anos_pre, k))
    linha(diff_in_disc(z, h1[[y]]), desfecho = y)
  }))
  res$placebo_corte <- rbindlist(lapply(alvo, function(y) rbind(
    linha(diff_in_disc(zs[[y]], E$banda_placebo), desfecho = y, corte = D$corte),
    rbindlist(lapply(E$placebos, function(cc)
      linha(placebo_corte(zs[[y]], cc, D$corte, E$banda_placebo), desfecho = y, corte = cc))))))

  res$sensibilidade <- rbindlist(lapply(alvo, function(y) rbindlist(lapply(
    seq(4000, max(E$bandas_cv), 1000), function(h) linha(diff_in_disc(zs[[y]], h), desfecho = y)))))

  res$robustez <- rbindlist(lapply(alvo, function(y) {
    z <- zs[[y]]; h <- h1[[y]]
    esp <- list(
      "Principal"                         = diff_in_disc(z, h),
      "Banda de 900 hab. antes do FPM"    = diff_in_disc(z,900),
      "Sem a faixa seguinte do FPM"       = diff_in_disc(z[x < D$corte_fpm - D$corte],h),
      "Efeito fixo de município"          = diff_in_disc(z, h, ef_municipio = TRUE),
      "Núcleo triangular"                 = diff_in_disc(z, h, triangular = TRUE),
      "Metade da banda"                   = diff_in_disc(z, h / 2),
      "Exclui até 500 hab. do corte"      = diff_in_disc(z, h, donut = 500),
      "Exclui até 1.000 hab. do corte"    = diff_in_disc(z, h, donut = 1000),
      "Controla FPM per capita"           = diff_in_disc(z, h, controle = "fpm_pc"),
      "Sem winsorização"                  = diff_in_disc(preparar(dt, y, cfg, winsor = 0), h),
      "Painel completo"                   = diff_in_disc(preparar(dt, y, cfg, min_pre = length(D$anos_pre),
                                                                  min_pos = length(D$anos_pos)), h))
    if (length(D$anos_pos) > 1) esp[[paste("Só", D$anos_pos[1])]] <-
        diff_in_disc(preparar(dt, y, cfg, anos_pos = D$anos_pos[1]), h)
    if (length(D$anos_extensao)) esp[[paste("Inclui", paste(D$anos_extensao, collapse = ", "))]] <-
        diff_in_disc(preparar(dt, y, cfg, anos_pos = c(D$anos_pos, D$anos_extensao)), h)
    rbindlist(lapply(names(esp), function(n) linha(esp[[n]], desfecho = y, especificacao = n)))
  }))

  # Heterogeneidade: diferença de b0 entre grupos (exploratória)
  grupos <- list(
    pct_0_14_2010 = list(rot = "Parcela de jovens em 2010 acima da mediana", f = function(v) v > median(v, na.rm=TRUE)),
    limite_mandato = list(rot = "Prefeito não pode se reeleger", f = function(v) v == 1),
    n_partidos     = list(rot = "Mais partidos que a mediana na câmara", f = function(v) v > median(v, na.rm = TRUE)),
    inadimplente   = list(rot = "Inadimplente no CAUC em 2017", f = function(v) v == 1))
  grupos <- grupos[names(grupos) %in% names(dt)]
  res$heterogeneidade <- rbindlist(lapply(names(grupos), function(g) rbindlist(lapply(alvo, function(y) {
    v <- unique(dt[, c("cod_ibge", g), with = FALSE]); v[, g1 := as.integer(grupos[[g]]$f(get(g)))]
    hy <- h1[[y]]
    z <- merge(zs[[y]], v[!is.na(g1), .(cod_ibge, g1)], by = "cod_ibge")[abs(x) <= hy]
    z[, xk := x / 1000]
    r0 <- diff_in_disc(z[g1 == 0], hy); r1 <- diff_in_disc(z[g1 == 1], hy)
    if (anyNA(c(r0$b, r1$b))) return(NULL)
    m <- feols(y ~ (s + xk + s:xk + t + t:s + t:xk + t:s:xk) * g1, z, cluster = ~cod_ibge)
    ct <- coeftable(m); i <- which(vapply(strsplit(rownames(ct), ":"), setequal, NA, y = c("s", "t", "g1")))
    if (length(i)!=1L) return(NULL)
    data.table(grupo = grupos[[g]]$rot, desfecho = y, b_nao = r0$b, ep_nao = r0$ep, b_sim = r1$b,
               ep_sim = r1$ep, dif = ct[i, 1], ep_dif = ct[i, 2], p_dif = ct[i, 4],
               n_nao = r0$n_mun, n_sim = r1$n_mun)
  }))))

  # Amostra por banda e efeito mínimo detectável (80% de poder, 5%): 2,8 x erro-padrão
  res$poder <- rbindlist(lapply(c(900, 2000, 5000, 7500, 10000, 15000), function(h) {
    f <- function(y) { r <- diff_in_disc(zs[[y]], h); c(r$n_mun, r$n_trat, 2.8 * r$ep) }
    a <- f("algum_convenio"); b <- f("deficit_pc")
    data.table(banda = h, n_abaixo = a[2], n_acima = a[1] - a[2], emd_algum_convenio = a[3], emd_deficit_pc = b[3])
  }))

  # Salto na densidade de municípios no corte
  bp <- unique(dt[, .(cod_ibge, x)])
  res$densidade <- rbindlist(lapply(c(1000, 2000, 3000), function(h) {
    k <- bp[abs(x) <= h, c(sum(x <= 0), .N)]
    data.table(janela = h, abaixo = k[1], acima = k[2] - k[1],
               p_binomial = if (k[2] > 0) binom.test(k[1], k[2])$p.value else NA_real_)
  }))
  if (requireNamespace("rddensity", quietly = TRUE)) {
    r <- tryCatch(rddensity::rddensity(bp$x - 0.5), error = identity)
    if (!inherits(r, "error")) res$densidade[, p_rddensity := r$test$p_jk]
  }
  res$h <- h1
  saveRDS(res, file.path(cfg$dir$proc, "resultados.rds"))
  invisible(res)
}
