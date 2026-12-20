if (!isTRUE(l10n_info()[["UTF-8"]])) for (l in c("C.UTF-8", "pt_BR.UTF-8", "en_US.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", l)))) break
# Regressão para o erro de tipo que só aparece com x inteiro e grupos de paridade distinta.
for(f in sort(list.files("R","[.]R$",full.names=TRUE))) source(f,encoding="UTF-8")
for (n in c(30L,31L)) {
  x <- c(-seq_len(n),seq_len(61L-n))
  base <- data.table(cod_ibge=seq_along(x),x=x,s=as.integer(x<=0))
  z <- rbind(copy(base)[, `:=`(t=0L,y=0)],copy(base)[, `:=`(t=1L,y=sin(x))])
  h <- banda_cv(z,c(12,15,20,40))
  hd <- banda_cv(copy(z)[,x:=as.double(x)],c(12,15,20,40))
  stopifnot(isTRUE(all.equal(h,hd)),is.finite(h$h),any(is.finite(h$curva$eqm)))
}
cat("Regressão de banda_cv aprovada nas duas ordens de paridade.\n")
