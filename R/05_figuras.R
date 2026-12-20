# Passo 5: figuras. `figuras/` tem largura de página (18,3 cm); `thread/` é 16:9 com letra grande.

AZUL <- "#1F5A94"; CINZA <- "#6B6B6B"; LARANJA <- "#B5500B"

tema <- function(base = 9) theme_classic(base_size = base) + theme(
  plot.title = element_text(size = base, face = "plain"), plot.title.position = "plot",
  plot.subtitle = element_text(size = base - 1, colour = CINZA),
  plot.caption = element_text(size = base - 2, colour = CINZA, hjust = 0), plot.caption.position = "plot",
  axis.title = element_text(size = base), axis.text = element_text(size = base - 2, colour = "black"),
  strip.background = element_blank(), strip.text = element_text(size = base, hjust = 0),
  legend.position = "none", panel.spacing = unit(1.2, "lines"),
  plot.margin = margin(6, 12, 6, 6))

mil <- function(v) paste0(format(v / 1000, big.mark = ".", decimal.mark = ",", trim = TRUE), " mil")
virgula <- function(v) format(v, big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE)

passo_figuras <- function(cfg, dt = fread(file.path(cfg$dir$proc, "painel.csv")),
                          res = readRDS(file.path(cfg$dir$proc, "resultados.rds"))) {
  D <- cfg$desenho; corte <- D$corte
  periodo <- paste0("Antes: ", min(D$anos_pre), "-", max(D$anos_pre), ". Depois: ", paste(range(D$anos_pos), collapse = "-"), ".")
  rodape <- function(..., larg = 112) paste(strwrap(paste0(if (cfg$simulado) "DADOS SIMULADOS. ", ...,
    " Fontes: Siconfi, Transferegov e IBGE."), larg), collapse = "\n")
  salvar <- function(p, nome, larg = 7.2, alt = 3.6) {
    ggsave(file.path(cfg$dir$figuras, paste0(nome, ".png")), p, width = larg, height = alt, dpi = 300, bg = "white")
  }
  salvar_thread <- function(p, nome) ggsave(file.path(cfg$dir$thread, paste0(nome, ".png")),
    p + tema(20) + theme(plot.margin = margin(16, 28, 12, 16)), width = 13.33, height = 7.5, dpi = 120, bg = "white")
  ordem <- c("algum_convenio", "vl_convenios_pc", "deficit_pc", "hiato_pc")
  facet <- function(y) factor(DESFECHOS[y], levels = DESFECHOS[ordem])

  # 1. Municípios em torno do corte
  b <- unique(dt[, .(cod_ibge, pop_base, s)])
  p <- ggplot(b, aes(pop_base, fill = factor(s))) +
    geom_histogram(breaks = seq(corte - cfg$amostra$janela, corte + cfg$amostra$janela, 1000), colour = "white", linewidth = .2) +
    geom_vline(xintercept = corte, linewidth = .5) +
    geom_vline(xintercept = D$corte_fpm, linetype = "22", colour = CINZA) +
    scale_fill_manual(values = c("1" = AZUL, "0" = "#8C8C8C")) +
    scale_x_continuous(labels = mil) + scale_y_continuous(expand = expansion(c(0, .08))) +
    labs(title = "Municípios em torno do corte", x = paste("População em", D$ano_populacao), y = "Municípios por faixa de mil hab.",
         caption = rodape("Azul: até ", mil(corte), " (dispensados). Linha cheia: corte. Tracejada: mudança de faixa do FPM.")) + tema()
  salvar(p, "f1_distribuicao")

  # 2. RD na diferença depois - antes
  g_rd <- function(ys, h_plot, nb = 10, linha = .8, ponto = 3) {
    zz <- rbindlist(lapply(ys, function(y) em_diferenca(preparar(dt, y, cfg))[abs(x) <= h_plot][, desfecho := y]))
    zz[, pop := x + corte][, desf := facet(desfecho)]
    larg <- h_plot / nb; zz[, cx := ifelse(s == 1, -1, 1) * (pmin(floor(abs(x) / larg), nb - 1) + .5) * larg + corte]
    pt <- zz[, .(dy = mean(dy), n = .N), by = .(desf, s, cx)]
    ggplot(zz, aes(pop, dy, group = s, colour = factor(s))) +
      geom_hline(yintercept = 0, colour = "#CFCFCF", linewidth = .3) + geom_vline(xintercept = corte, linewidth = .4) +
      geom_smooth(method = "lm", formula = y ~ x, se = TRUE, fill = "#BBBBBB", alpha = .35, linewidth = linha) +
      geom_point(data = pt, aes(cx, dy, size = n)) + scale_size_area(max_size = ponto) +
      scale_colour_manual(values = c("1" = AZUL, "0" = CINZA)) + scale_x_continuous(labels = mil) + scale_y_continuous(labels = virgula)
  }
  hb <- cfg$estimacao$banda_fixa
  leg <- paste0("Pontos: médias por faixa, tamanho proporcional ao nº de municípios. Retas: regressão linear local, IC 95%. ", periodo)
  for (k in list(list(ys = ordem[1:2], n = "f2_primeiro_estagio", t = "Convênios: mudança entre os dois períodos"),
                 list(ys = ordem[3:4], n = "f3_resultado_fiscal", t = "Contas municipais: mudança entre os dois períodos"))) {
    p <- g_rd(k$ys, hb) + facet_wrap(~desf, scales = "free_y") +
      labs(title = k$t, x = paste("População em", D$ano_populacao), y = "Depois menos antes", caption = rodape(leg)) + tema()
    salvar(p, k$n)
  }

  # 3. Ano a ano
  e <- copy(res$evento)[, desf := facet(desfecho)]
  cor <- c("antes" = CINZA, "depois" = AZUL, "extensao" = LARANJA)
  e[, fase := fcase(ano %in% D$anos_pre, "antes", ano %in% D$anos_pos, "depois", default = "extensao")]
  g_ev <- function(e, tam = .5, pt = 1.8) ggplot(e, aes(ano, b, colour = fase, shape = fase)) + geom_hline(yintercept = 0, colour = "#CFCFCF", linewidth = .3) +
    geom_vline(xintercept = max(D$anos_pre) + .5, linetype = "22", colour = CINZA) +
    geom_linerange(aes(ymin = ic_inf, ymax = ic_sup), linewidth = tam) + geom_point(size = pt) +
    scale_colour_manual(values = cor) + scale_shape_manual(values = c("antes" = 16, "depois" = 17, "extensao" = 15)) +
    scale_x_continuous(breaks = cfg$anos) + scale_y_continuous(labels = virgula)
  nota_ev <- paste0("IC 95%. Referência: ", max(D$anos_pre), ". Círculo: antes; triângulo: depois",
                    if (length(D$anos_extensao)) "; quadrado: 2020, dispensa mais ampla e Covid" , ".")
  salvar(g_ev(e) + facet_wrap(~desf, scales = "free_y") + labs(title = "Diferença no corte, ano a ano", x = NULL,
    y = "Coeficiente", caption = rodape(nota_ev)) + tema(), "f4_ano_a_ano", alt = 5)

  # 4. Sensibilidade à banda
  q <- res$sensibilidade[!is.na(b)][, desf := facet(desfecho)]
  hv <- data.table(desf = facet(ordem), h = unname(res$h[ordem]))
  salvar(ggplot(q, aes(h, b)) + geom_hline(yintercept = 0, colour = "#CFCFCF", linewidth = .3) +
    geom_ribbon(aes(ymin = ic_inf, ymax = ic_sup), fill = AZUL, alpha = .18) + geom_line(colour = AZUL, linewidth = .7) +
    geom_point(colour = AZUL, size = 1.2) + geom_vline(data = hv, aes(xintercept = h), linetype = "22", colour = CINZA) +
    facet_wrap(~desf, scales = "free_y") + scale_x_continuous(labels = mil) + scale_y_continuous(labels = virgula) +
    labs(title = "O efeito muda com a banda escolhida?", x = "Banda (habitantes de cada lado)", y = "Coeficiente",
         caption = rodape("IC 95%. Tracejada: banda por validação cruzada. ", periodo)) + tema(), "f5_bandas", alt = 5)

  # 5. Cortes falsos
  pc <- res$placebo_corte[!is.na(b)][, desf := facet(desfecho)][, real := corte == D$corte]
  salvar(ggplot(pc, aes(factor(corte / 1000), b, colour = real, shape = real)) + geom_hline(yintercept = 0, colour = "#CFCFCF", linewidth = .3) +
    geom_linerange(aes(ymin = ic_inf, ymax = ic_sup), linewidth = .5) + geom_point(size = 2) +
    scale_colour_manual(values = c(`TRUE` = AZUL, `FALSE` = CINZA)) + scale_shape_manual(values = c(`TRUE` = 17, `FALSE` = 16)) +
    facet_wrap(~desf, scales = "free_y") + scale_y_continuous(labels = virgula) +
    labs(title = "O salto aparece só no corte verdadeiro?", x = "Corte (mil habitantes)", y = "Coeficiente",
         caption = rodape("IC 95%. Triângulo azul: corte da lei. Círculos: cortes falsos. ", periodo)) + tema(), "f6_cortes_falsos", alt = 5)

  # Versões para a thread
  um <- function(y, tit) g_rd(y, hb, linha = 1.8, ponto = 8) + labs(title = tit, x = paste("População em", D$ano_populacao), y = "Depois menos antes",
    caption = rodape("Pontos: médias por faixa. Faixa cinza: IC 95%. ", periodo, larg = 88)) 
  salvar_thread(um("vl_convenios_pc", "Convênios com a União por habitante (R$): mudança em torno do corte"), "thread_1_convenios")
  salvar_thread(um("deficit_pc", "Déficit municipal por habitante (R$): mudança em torno do corte"), "thread_2_deficit")
  salvar_thread(g_ev(e[desfecho == "deficit_pc"], 1.4, 5) + labs(title = "Déficit por habitante (R$): diferença no corte, ano a ano", x = NULL,
    y = "Coeficiente", caption = rodape(nota_ev, larg = 88)), "thread_3_ano_a_ano")
  msg("Figuras em ", cfg$dir$figuras, " e ", cfg$dir$thread)
}
