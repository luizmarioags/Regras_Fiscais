# Passo 4: tabelas em CSV (valores cheios) e LaTeX (booktabs).

fmt <- function(v, d = 2) ifelse(is.na(v), "--", formatC(v, format = "f", digits = d, big.mark = ".", decimal.mark = ","))
fmt_p <- function(p) ifelse(is.na(p), "--", ifelse(p < .001, "<0,001", fmt(p, 3)))
fmt_n <- function(v) ifelse(is.na(v), "--", formatC(v, format = "d", big.mark = ".", decimal.mark = ","))
estrela <- function(p) ifelse(is.na(p), "", ifelse(p < .01, "***", ifelse(p < .05, "**", ifelse(p < .1, "*", ""))))
tex_esc <- function(x) gsub("([%&_#$])", "\\\\\\1", x)

# `m`: data.frame de texto já formatado. Sem dependências externas.
escrever_tex <- function(m, arq, titulo, rotulo, nota = NULL, simulado = FALSE) {
  m <- as.data.frame(m); m[] <- lapply(m, function(v) tex_esc(as.character(v)))
  if (simulado) titulo <- paste("[DADOS SIMULADOS]", titulo)
  linhas <- apply(m, 1, function(l) paste0(paste(l, collapse = " & "), " \\\\"))
  writeLines(c("% requer \\usepackage{booktabs}", "\\begin{table}[htbp]", "\\centering", "\\small",
    paste0("\\caption{", tex_esc(titulo), "}"), paste0("\\label{", rotulo, "}"),
    paste0("\\begin{tabular}{l", strrep("r", ncol(m) - 1), "}"), "\\toprule",
    paste0(paste(tex_esc(names(m)), collapse = " & "), " \\\\"), "\\midrule", linhas,
    "\\bottomrule", "\\end{tabular}",
    if (!is.null(nota)) c("", paste0("\\par\\medskip\\parbox{0.95\\linewidth}{\\footnotesize ", tex_esc(nota), "}")),
    "\\end{table}"), arq, useBytes = TRUE)
}

passo_tabelas <- function(cfg, dt = fread(file.path(cfg$dir$proc, "painel.csv")),
                          res = readRDS(file.path(cfg$dir$proc, "resultados.rds"))) {
  sim <- cfg$simulado; D <- cfg$desenho; d <- cfg$dir$tabelas
  salvar <- function(bruta, nome, bonita, titulo, nota = NULL) {
    fwrite(bruta, file.path(d, paste0(nome, ".csv")))
    escrever_tex(bonita, file.path(d, paste0(nome, ".tex")), titulo, paste0("tab:", nome), nota, sim)
  }
  rot <- function(y) unname(DESFECHOS[y])
  nota_ep <- "Erros-padrão agrupados por município entre parênteses. * p<0,10; ** p<0,05; *** p<0,01."
  precos <- paste0("Valores em reais de ", max(D$anos_pos), " (IPCA).")

  # 1. Descritivas: antes da mudança, na banda fixa
  h <- cfg$estimacao$banda_fixa
  t1 <- rbindlist(lapply(names(DESFECHOS), function(nome) {
    z <- preparar(dt, nome, cfg)[t == 0 & abs(x) <= h]
    z[, .(desfecho = nome, media_abaixo = mean(y[s == 1]), dp_abaixo = sd(y[s == 1]),
          media_acima = mean(y[s == 0]), dp_acima = sd(y[s == 0]),
          n_abaixo = uniqueN(cod_ibge[s == 1]), n_acima = uniqueN(cod_ibge[s == 0]))]
  }))
  salvar(t1, "t1_descritivas", t1[, .(Variável = rot(desfecho), `Média (até o corte)` = fmt(media_abaixo),
    DP = fmt(dp_abaixo), `Média (acima)` = fmt(media_acima), `DP ` = fmt(dp_acima))],
    "Médias antes da mudança", paste0("Municípios a até ", fmt_n(h), " habitantes do corte: ",
      t1$n_abaixo[1], " abaixo e ", t1$n_acima[1], " acima. ", min(D$anos_pre), "-", max(D$anos_pre), ". ", precos))

  # 2. Resultados principais
  P <- res$principal
  cel <- function(b, ep, p) ifelse(is.na(b), "--", paste0(fmt(b), estrela(p), " (", fmt(ep), ")"))
  w <- dcast(P[, .(desfecho, metodo, cel = cel(b, ep, p), hh = h, n_mun)], desfecho ~ metodo, value.var = c("cel", "hh", "n_mun"))
  w <- w[match(names(DESFECHOS), desfecho)]
  bon <- data.table(Desfecho = rot(w$desfecho), `Banda por VC` = w$cel_cv, h = fmt_n(as.integer(w$hh_cv)),
                    N = fmt_n(w$n_mun_cv), `Banda fixa` = w$cel_fixa, `N ` = fmt_n(w$n_mun_fixa))
  if ("cel_rdrobust" %in% names(w)) bon[, `CCT robusto` := w$cel_rdrobust]
  salvar(P, "t2_principal", bon, "Efeito de dispensar a regularidade no CAUC (diff-in-disc)",
    paste(nota_ep, precos, "N = municípios. Banda fixa de", fmt_n(h), "habitantes. Sinal positivo: aumenta abaixo do corte.",
          if ("cel_rdrobust" %in% names(w)) "CCT: p-valor e erro-padrão com correção de viés." else ""))

  # 3. Placebo no tempo
  if (!is.null(res$placebo_tempo)) {
    q <- merge(res$placebo_tempo, res$p_pre, by = "desfecho", all.x = TRUE)[match(names(DESFECHOS), desfecho)]
    salvar(q, "t3_placebo_tempo", q[, .(Desfecho = rot(desfecho), Coeficiente = cel(b, ep, p), `p-valor` = fmt_p(p),
      `p conjunto, anos pré` = fmt_p(p_pre))], "Placebo: mudança fictícia dentro do período anterior",
      paste(nota_ep, "O p conjunto testa se todos os coeficientes anteriores à mudança são zero no estudo de evento."))
  }

  # 4. Robustez
  R <- res$robustez; W <- dcast(R[, .(especificacao, desfecho, cel = cel(b, ep, p))], especificacao ~ desfecho, value.var = "cel")
  W <- W[match(unique(R$especificacao), especificacao)]
  salvar(R, "t4_robustez", setNames(W[, c("especificacao", "algum_convenio", "vl_convenios_pc", "deficit_pc", "hiato_pc"), with = FALSE],
    c("Especificação", "Convênio (0/1)", "Convênios R$ pc", "Déficit R$ pc", "Hiato R$ pc")), "Robustez", paste(nota_ep, precos))

  # 5. Heterogeneidade
  H <- res$heterogeneidade
  if (NROW(H)) salvar(H, "t5_heterogeneidade", H[, .(Grupo = grupo, Desfecho = rot(desfecho), Não = cel(b_nao, ep_nao, NA),
    Sim = cel(b_sim, ep_sim, NA), Diferença = cel(dif, ep_dif, p_dif))], "Heterogeneidade política (exploratória)",
    paste(nota_ep, "Características não são aleatórias; a diferença não tem leitura causal direta."))

  # 6. Amostra e poder
  K <- res$poder
  salvar(K, "t6_amostra_poder", K[, .(Banda = fmt_n(as.integer(banda)), `N até o corte` = fmt_n(as.integer(n_abaixo)), `N acima` = fmt_n(as.integer(n_acima)),
    `EMD convênio (0/1)` = fmt(emd_algum_convenio), `EMD déficit (R$ pc)` = fmt(emd_deficit_pc))], "Amostra e efeito mínimo detectável",
    "EMD: menor efeito verdadeiro detectado com 80% de poder a 5% (2,8 vezes o erro-padrão estimado).")
  fwrite(res$densidade, file.path(d, "t7_densidade.csv"))
  fwrite(res$bandas, file.path(d, "t8_validacao_cruzada.csv"))
  escrever_resumo(cfg, dt, res)
  msg("Tabelas em ", d)
}

# Leitura automática e conservadora: o que os números permitem dizer na thread.
escrever_resumo <- function(cfg, dt, res) {
  P <- res$principal[metodo == "cv"]; g <- function(y) P[desfecho == y]
  frase <- function(y) { r <- g(y); if (is.na(r$b)) return(paste0("- ", DESFECHOS[y], ": amostra insuficiente."))
    paste0("- ", DESFECHOS[y], ": ", fmt(r$b), " (IC 95%: ", fmt(r$ic_inf), " a ", fmt(r$ic_sup), "; p ", sub("^([0-9])", "= \\1", fmt_p(r$p)),
           "; banda ", fmt_n(as.integer(r$h)), "; ", r$n_mun, " municípios)") }
  sinal <- function(y) { r <- g(y); !is.na(r$p) && r$p < 0.05 && r$b > 0 }
  pe <- any(vapply(c("algum_convenio", "vl_convenios_pc"), sinal, NA))
  pl <- if (is.null(res$placebo_tempo)) NULL else res$placebo_tempo[desfecho %in% res$p_pre$desfecho & p < 0.05, desfecho]
  pt <- res$p_pre[p_pre < 0.05, desfecho]
  de <- res$densidade[janela == 2000, p_binomial]
  def <- g("deficit_pc")
  leitura <- if (!pe) "O primeiro estágio NÃO aparece: a dispensa não aumentou de forma detectável os convênios dos municípios pequenos. Não interprete o resultado do déficit como efeito da regra."
    else if (!is.na(def$p) && def$p < 0.05) paste0("O primeiro estágio aparece e o déficit ", if (def$b > 0) "aumenta" else "diminui", " de forma estatisticamente significativa.")
    else paste0("O primeiro estágio aparece, mas o efeito no déficit é indistinguível de zero. O intervalo vai de ", fmt(def$ic_inf), " a ", fmt(def$ic_sup), " reais por habitante: ausência de significância não é ausência de efeito.")
  alerta <- c(
    if (length(pl)) paste0("- Placebo no tempo significativo (p<0,05) em: ", paste(DESFECHOS[pl], collapse = "; "), "."),
    if (length(pt)) paste0("- Tendência prévia rejeitada (p<0,05) em: ", paste(DESFECHOS[pt], collapse = "; "), "."),
    if (length(de) && !is.na(de) && de < 0.05) "- Número de municípios desigual dos dois lados a até 2.000 habitantes do corte. Como há naturalmente mais municípios pequenos, confira a figura 1 e o rddensity.")
  writeLines(c(if (cfg$simulado) c("> **DADOS SIMULADOS.** Nada aqui é evidência sobre o Brasil.", ""),
    "# Resumo automático", "", leitura, "", "## Números", "",
    vapply(c("algum_convenio", "n_convenios", "vl_convenios_pc", "vl_desembolso_pc", "deficit_pc", "hiato_pc", "tributos_pc", "investimento_pc"), frase, ""),
    "", "## Alertas", "", if (length(alerta)) alerta else "- Nenhum dos testes automáticos acendeu alerta.",
    "", paste0("São ", nrow(P), " desfechos: ao nível de 5%, algum falso positivo é esperado."),
    "", "Antes de publicar, veja também t4_robustez (estabilidade) e t6_amostra_poder (o que a amostra consegue detectar)."),
    file.path(cfg$dir$out, "resumo.md"), useBytes = TRUE)
}
