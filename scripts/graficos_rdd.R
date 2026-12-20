# Passo 7: gráficos de descontinuidade.
# Na raiz do projeto: source("scripts/graficos_rdd.R", encoding = "UTF-8")
# Não requisita o Siconfi. Só consulta a planilha do RTN se a série local não existir.
local({
  if(!file.exists("config.yml") || !file.exists("R/08_estudos.R"))
    stop("Abra no RStudio ou no Positron a pasta que contém run_all.R e config.yml.")
  for(f in sort(list.files("R","[.]R$",full.names=TRUE))) source(f,local=TRUE,encoding="UTF-8")
  library(grid)
  cfg <- iniciar_ambiente()
  out <- file.path(cfg$dir$out,"rdd")
  dir.create(file.path(out,"png"),recursive=TRUE,showWarnings=FALSE)
  azul <- "#185990"; cobre <- "#B84C1A"; tinta <- "#142F42"; texto <- "#40596B"
  cor <- c(azul,cobre)
  num <- function(v,d=2) {
    q <- formatC(abs(v),format="f",digits=d,big.mark=".",decimal.mark=",")
    ifelse(v<0 & round(v,d)!=0,paste0("−",q),q)
  }
  curto <- function(v) {
    if(length(v)>1L) {
      d <- 0L
      while(d<5L && anyDuplicated(round(v,d))) d <- d+1L
    } else d <- 2L
    num(v,d)
  }
  intervalo <- function(x) paste(range(x),collapse="–")
  periodo <- function(x) if(length(x)==1L) as.character(x) else intervalo(x)
  rot <- function(x,y,lab,tam=11,col=tinta,negrito=FALSE,just="left")
    grid.text(lab,x=x,y=y,just=c(just,"centre"),gp=gpar(fontfamily="sans",fontsize=tam,
              fontface=if(negrito)"bold" else "plain",col=col,lineheight=1.2))
  linha <- function(x0,y0,x1,y1,col="#D8E2E8",lwd=1,lty=1)
    grid.lines(c(x0,x1),c(y0,y1),gp=gpar(col=col,lwd=lwd,lty=lty,lineend="butt"))
  bola <- function(x,y,mm,fill,borda=fill,lwd=1)
    grid.circle(x,y,r=unit(mm,"mm"),gp=gpar(fill=fill,col=borda,lwd=lwd))
  limites <- function(item) {
    r <- range(c(item$p$media,item$l$inf,item$l$sup),finite=TRUE)
    if(diff(r)<1e-9) r <- r+c(-1,1)
    r
  }
  desenhar <- function(pg,i,total) {
    grid.newpage()
    grid.rect(gp=gpar(fill="white",col=NA))
    rot(.048,.942,pg$tag,10,azul,TRUE)
    rot(.952,.942,sprintf("%02d   /   %02d",i,total),10,texto,TRUE,"right")
    rot(.046,.867,pg$titulo,21,tinta,TRUE)
    rot(.048,.806,pg$sub,11.5,texto)
    linha(.048,.765,.952,.765)
    k <- length(pg$paineis)
    faixa <- .928/k
    for(j in seq_len(k)) {
      p <- pg$paineis[[j]]
      esq <- .036+faixa*(j-1)
      ini <- esq+.055; fim <- esq+faixa-.019
      comp <- fim-ini
      rot(esq+.012,.718,p$nome,12,tinta,TRUE)
      rot(esq+.012,.671,paste0("Salto  ",num(p$b),"     IC 95%  [",num(p$lo)," a ",num(p$hi),"]"),
          if(k==2)10.6 else 9.2,texto)
      ran <- if(j<=2) range(limites(pg$paineis[[1]]),limites(pg$paineis[[2]])) else limites(p)
      rr <- ran+c(-1,1)*diff(ran)*.07
      ticks <- pretty(rr,n=4)
      ticks <- ticks[ticks>=rr[1] & ticks<=rr[2]]
      X <- function(x) ini+comp*(.5+.5*x/pg$h)
      Y <- function(y) .268+.355*(y-rr[1])/diff(rr)
      for(t in ticks) linha(ini,Y(t),fim,Y(t),if(t==0)"#BCCDD6" else "#E3EAEE",.95)
      rot(ini-.009,Y(ticks),curto(ticks),9,texto,FALSE,"right")
      linha(ini,.268,fim,.268,"#A4BAC6")
      linha(X(0),.268,X(0),.623,"#445D6C",1.1,"42")
      for(lado in 1:2) {
        l <- p$l[lado_id==lado]
        pts <- p$p[lado_id==lado]
        tonal <- cor[lado]
        grid.polygon(X(c(l$x,rev(l$x))),Y(c(l$inf,rev(l$sup))),
          gp=gpar(fill=adjustcolor(tonal,alpha.f=.14),col=NA))
        bola(X(pts$x),Y(pts$media),if(k==2)1.18 else 1.40,adjustcolor(tonal,alpha.f=.80),"white",.7)
        grid.lines(X(l$x),Y(l$fit),gp=gpar(col=tonal,lwd=2.35,lineend="butt"))
        bola(X(0),Y(l[x==0,fit]),1.32,"white",tonal,1.65)
      }
      rot(X(pg$marcas),.241,pg$legendas,9.2,texto,FALSE,"centre")
    }
    rot(.5,.188,pg$eixo,10.5,tinta,TRUE,"centre")
    linha(.048,.152,.952,.152)
    bola(.054,.118,1.3,azul)
    rot(.066,.118,pg$esq,10,azul,TRUE)
    bola(.355,.118,1.3,cobre)
    rot(.367,.118,pg$dir,10,cobre,TRUE)
    rot(.952,.118,pg$n,9.5,texto,FALSE,"right")
    rot(.048,.073,pg$nota,9.5,texto)
    rot(.048,.036,pg$fonte,9,texto)
  }

  paginas <- list()
  resumo <- pontos <- curvas <- sens <- list()
  avisos <- character()
  adicionar <- function(pg) {
    paginas[[pg$id]] <<- pg
    for(w in pg$paineis) {
      idx <- paste(pg$id,w$nome,sep="_")
      resumo[[idx]] <<- data.table(figura=pg$id,painel=w$nome,unidade=pg$unidade,
        banda=pg$h,n_esquerda=w$ne,n_direita=w$nd,salto=w$b,ep=w$ep,ic_inf=w$lo,ic_sup=w$hi,p=w$pv)
      pontos[[idx]] <<- copy(w$p)[,`:=`(figura=pg$id,painel=w$nome)]
      curvas[[idx]] <<- copy(w$l)[,`:=`(figura=pg$id,painel=w$nome)]
    }
  }
  # Para cada combinação de controles, avalia a média ajustada e a variância da predição.
  pred <- function(M,bet,V,q,xx,lado) {
    fit <- drop(M%*%bet)
    ep <- sqrt(pmax(0,rowSums((M%*%V)*M)))
    data.table(lado_id=lado,x=xx,fit=fit,inf=fit-q*ep,sup=fit+q*ep)
  }
  painel <- function(nome,p,l,contr,bet,V,q,gl,ne,nd) {
    b <- sum(contr*bet)
    ep <- sqrt(max(0,drop(contr%*%V%*%contr)))
    list(nome=nome,p=p,l=l,b=b,ep=ep,lo=b-q*ep,hi=b+q*ep,
      pv=if(ep>0) 2*pt(-abs(b/ep),df=gl) else NA_real_,ne=ne,nd=nd)
  }

  # RDD no tempo. O ponto zero é a virada do ano, entre dezembro e janeiro.
  ler_rtn <- function() {
    arqs <- c(file.path(cfg$dir$out,"rtn","rtn_mensal.csv"),base_csv("rtn_mensal"))
    if(any(file.exists(arqs))) return(fread(arqs[file.exists(arqs)][1]))
    if(!requireNamespace("readxl",quietly=TRUE)) install.packages("readxl",repos="https://cloud.r-project.org")
    f <- fonte(cfg,"rtn.xlsx",cfg$download$urls$rtn)
    a <- readxl::read_excel(f,sheet="1.1-A",col_names=FALSE,col_types="text",.name_repair="minimal")
    stopifnot(grepl("resultado primario",normalizar(a[[1]][66])))
    valor <- function(k) as.numeric(unlist(a[k,-1],use.names=FALSE))
    r <- data.table(mes=as.IDate(valor(5),origin="1899-12-30"),reparticao=valor(29),
             receita_liquida=valor(38),despesa=valor(39),discricionarias=valor(65),primario=valor(66))
    r[,ano:=year(mes)]
    r[ano>=2014]
  }
  r <- ler_rtn()
  r[,mes:=as.IDate(mes)]
  setorder(r,mes)
  stopifnot(!anyDuplicated(r$mes),all(is.finite(r$primario)),
            max(abs(r$receita_liquida-r$despesa-r$primario))<.1)
  # Newey-West, kernel de Bartlett, sem pré-branqueamento, com correção n/(n-k).
  hac <- function(m,lag=3L) {
    M <- model.matrix(m)
    A <- solve(crossprod(M))
    S <- M*residuals(m)
    B <- crossprod(S)
    n <- nrow(S)
    for(j in seq_len(lag)) {
      C <- crossprod(S[(j+1L):n,,drop=FALSE],S[1:(n-j),,drop=FALSE])
      B <- B+(1-j/(lag+1))*(C+t(C))
    }
    (n/df.residual(m))*A%*%B%*%A
  }
  temporal <- function(v,ano0,h,lag=3L,ajustar=TRUE) {
    d <- r[,.(mes,cal=month(mes),x=12*(year(mes)-ano0)+month(mes)-.5,y=get(v)/1000)]
    d <- d[abs(x)<=h]
    stopifnot(nrow(d)==2*h,all(diff(d$x)==1),all(is.finite(d$y)))
    d[,pos:=as.numeric(x>0)]
    m <- if(ajustar) lm(y~x*pos+factor(cal),d,contrasts=list("factor(cal)"="contr.treatment")) else lm(y~x*pos,d)
    bet <- coef(m)
    stopifnot(all(is.finite(bet)))
    V <- hac(m,lag)
    gl <- df.residual(m)
    q <- qt(.975,gl)
    # Média das doze estações do calendário, comum aos dois lados do corte.
    C <- model.matrix(m)
    linha <- function(x,periodo) {
      z <- matrix(0,length(x),ncol(C),dimnames=list(NULL,colnames(C)))
      z[,1] <- 1
      z[,"x"] <- x
      z[,"pos"] <- periodo
      z[,"x:pos"] <- x*periodo
      if(ajustar) z[,startsWith(colnames(C),"factor(cal)")] <- 1/12
      z
    }
    ajustado <- d$y-drop((C-linha(d$x,d$pos))%*%bet)
    pt <- d[,.(lado_id=as.integer(pos)+1L,x,media=ajustado,n=1L,mes=as.character(mes),bruto=y)]
    curva <- rbindlist(lapply(1:2,function(lado) {
      xx <- if(lado==1)seq(-h,0,length.out=101) else seq(0,h,length.out=101)
      pred(linha(xx,lado-1),bet,V,q,xx,lado)
    }))
    nome <- if(ano0==2017) "Teto de gastos   /   janeiro de 2017" else "Arcabouço fiscal   /   janeiro de 2024"
    painel(nome,pt,curva,drop(linha(0,1)-linha(0,0)),bet,V,q,gl,h,h)
  }
  fed <- c(primario="Resultado primário do Governo Central",despesa="Despesa total do Governo Central",
           discricionarias="Despesas discricionárias",receita_liquida="Receita líquida do Governo Central",
           reparticao="Transferências por repartição de receita")
  msg("Gráficos no tempo • séries mensais do Tesouro")
  for(v in names(fed)) {
    pp <- lapply(c(2017L,2024L),function(ano0) {
      for(h in c(18L,24L,30L)) for(aj in c(TRUE,FALSE)) for(lag in c(3L,6L)) {
        w <- temporal(v,ano0,h,lag,aj)
        sens[[length(sens)+1L]] <<- data.table(desfecho=v,corte=ano0,meses_por_lado=h,ajuste_sazonal=aj,
          lag=lag,salto=w$b,ep=w$ep,ic_inf=w$lo,ic_sup=w$hi,p=w$pv)
      }
      temporal(v,ano0,24)
    })
    adicionar(list(id=paste0("tempo_",v),tag="GOVERNO CENTRAL     /     DESCONTINUIDADE NO TEMPO",titulo=unname(fed[v]),
      sub="R$ bilhões de outubro de 2026 por mês   •   Valores ajustados pelo mês do ano   •   24 meses de cada lado",
      unidade="R$ bilhões de outubro de 2026",paineis=pp,h=24,marcas=seq(-24,24,12),legendas=c("−24","−12","0","+12","+24"),
      eixo="Meses em relação ao início do primeiro exercício da regra",esq="Antes da virada do ano",dir="Após a virada do ano",n="48 observações por painel",
      nota="Cada ponto representa um mês. As retas têm inclinações próprias. As faixas mostram IC de 95% com erros Newey–West de três defasagens.",
      fonte="Fonte • Tesouro Nacional, RTN 1.1-A. O salto mede depois menos antes. Outras mudanças simultâneas podem explicar a quebra."))
  }

  # Oito parâmetros saturam as retas por lado e período. O salto da
  # diferença equivale a b0 de diff_in_disc no painel balanceado.
  municipal <- function(base,v,id,tag,titulo,un,pre,pos,ref,h=10000,limiar=50000,
                        lado_tratado=1L,rot_esq="Abaixo de 50 mil",rot_dir="A partir de 50 mil",
                        fonte_g="FINBRA e IBGE",pessoal=FALSE) {
    if(!v %in% names(base)) return(invisible(NULL))
    msg("  ",id)
    anos_validos <- c(pre,pos)
    anos_pos <- pos
    z <- base[ano %in% anos_validos & abs(x)<=h & is.finite(get(v)) & !is.na(s),
              .(cod_ibge,ano,x,s,t=as.integer(ano %in% anos_pos),y=as.numeric(get(v)))]
    stopifnot(!anyDuplicated(z,by=c("cod_ibge","ano")))
    z <- z[,if(.N==length(anos_validos)) .SD,by=cod_ibge]
    if(!nrow(z)) {
      avisos <<- c(avisos,paste(id,"• sem painel balanceado suficiente. Figura omitida."))
      return(invisible(NULL))
    }
    z[,lado_id:=ifelse(s==1L,lado_tratado,3L-lado_tratado)]
    ne <- uniqueN(z[lado_id==1L,cod_ibge])
    nd <- uniqueN(z[lado_id==2L,cod_ibge])
    if(min(ne,nd)<10 || uniqueN(z$y)<2L || any(z[,uniqueN(x),by=lado_id]$V1<2L)) {
      avisos <<- c(avisos,paste(id,"• amostra ou variação insuficiente",ne,"à esquerda e",nd,"à direita."))
      return(invisible(NULL))
    }
    z[,xk:=x/1000]
    m <- fixest::feols(y~s+xk+s:xk+t+t:s+t:xk+t:s:xk,z,cluster=~cod_ibge)
    bet <- coef(m)
    V <- vcov(m)
    gl <- ne+nd-1L
    q <- qt(.975,gl)
    if(length(bet)!=8L) {
      avisos <<- c(avisos,paste(id,"• modelo sem posto completo."))
      return(invisible(NULL))
    }
    linha <- function(xx,trat,tempo) {
      a <- data.frame(xk=xx/1000,s=as.numeric(trat),t=as.numeric(tempo))
      model.matrix(~s+xk+s:xk+t+t:s+t:xk+t:s:xk,a)[,names(bet),drop=FALSE]
    }
    u <- z[,.(antes=mean(y[t==0]),depois=mean(y[t==1])),by=.(cod_ibge,x,lado_id)]
    u[,dif:=depois-antes]
    nb <- 10L
    u[,grupo:=pmin(nb-1L,floor(abs(x)/(h/nb)))]
    paineis <- lapply(1:3,function(j) {
      var <- c("antes","depois","dif")[j]
      g <- function(xx,lado) {
        a <- linha(xx,lado==lado_tratado,0)
        b <- linha(xx,lado==lado_tratado,1)
        switch(j,a,b,b-a)
      }
      curva <- rbindlist(lapply(1:2,function(lado) {
        xx <- if(lado==1)seq(-h,0,length.out=101) else seq(0,h,length.out=101)
        pred(g(xx,lado),bet,V,q,xx,lado)
      }))
      # A coordenada horizontal é a média observada em cada faixa e lado.
      pts <- u[,.(x=mean(x),media=mean(get(var)),n=.N),by=.(lado_id,grupo)]
      contraste <- drop(g(0,lado_tratado)-g(0,3L-lado_tratado))
      nome <- c(paste("Antes   /  ",periodo(pre)),paste("Depois   /  ",periodo(pos)),"Variação   /   depois menos antes")[j]
      painel(nome,pts,curva,contraste,bet,V,q,gl,ne,nd)
    })
    # Auditoria usando o estimador existente. Unidades de pessoal em pontos percentuais.
    teste <- diff_in_disc(copy(z),h)
    stopifnot(isTRUE(all.equal(unname(teste$b),unname(paineis[[3]]$b),tolerance=1e-6)))
    if(pessoal) {
      eixo <- "Despesa com pessoal do Executivo em 2021 (% da RCL ajustada)"
      legenda <- paste0(num(limiar+seq(-h,h,length.out=5),1),"%")
      direcao <- "direita menos esquerda"
      banda <- paste0(num(h,1)," p.p.")
    } else {
      eixo <- paste0("População em ",ref," (mil habitantes)")
      legenda <- curto((limiar+seq(-h,h,length.out=5))/1000)
      direcao <- "esquerda menos direita"
      banda <- paste0(num(h,0)," habitantes")
    }
    adicionar(list(id=id,tag=tag,titulo=titulo,unidade=un,paineis=paineis,h=h,marcas=seq(-h,h,length.out=5),
       legendas=legenda,eixo=eixo,esq=rot_esq,dir=rot_dir,
       n=paste0(num(ne,0)," à esquerda   /   ",num(nd,0)," à direita"),
       sub=paste0(un,"   •   Janela de ",banda," por lado   •   Salto de nível calculado como ",direcao),
       nota="Os pontos mostram médias por faixa. Retas ajustadas aos municípios, com IC de 95% agrupados por município. O último painel tem escala própria.",
       fonte=paste0("Fontes • ",fonte_g,". O último salto é a diferença entre as descontinuidades dos dois períodos.")))
  }

  msg("Gráficos municipais • LRF, transparência e convênios")
  xh <- ler_base("painel_finbra_ibge")
  for(ref in c(2004L,2010L)) {
    lrf <- ref==2004L
    pre <- if(lrf) 2002:2004 else 2008:2010
    pos <- if(lrf) 2006:2008 else 2012L
    b <- xh[ano==ref & between(pop,40000,60000),.(ibge6,x=pop-50000)]
    z <- merge(xh[totais_positivos==1 & pop>0],b,by="ibge6")
    z <- z[!is.na(x) & (lrf | x!=0)]
    z[,`:=`(cod_ibge=ibge6,s=as.integer(x<0),tributaria_pc_2012=tributaria*fator_ipca_2012/pop,
             investimento_pc_2012=investimento*fator_ipca_2012/pop)]
    itens <- c(deficit_pc_2012="Déficit orçamentário",tributaria_pc_2012="Receita tributária",
               investimento_pc_2012="Investimento municipal")
    for(v in names(itens)) municipal(z,v,paste0(if(lrf)"lrf_" else "lc131_",v),
      if(lrf)"LRF     /     PRAZO DE PLANEJAMENTO" else "LC 131     /     PRAZO DE TRANSPARÊNCIA",
      unname(itens[v]),"R$ de 2012 por habitante",pre,pos,ref,rot_dir=if(lrf)"A partir de 50 mil" else "Acima de 50 mil")
  }
  D <- cfg$desenho
  zz <- painel_nacional(cfg)
  zz <- merge(zz,zz[ano==D$ano_populacao,.(cod_ibge,x=pop-D$corte)],by="cod_ibge")
  zz[,s:=as.integer(x<=0)]
  itens <- c(algum_convenio="Municípios que assinaram instrumentos",n_convenios="Instrumentos assinados",
             vl_convenios_pc="Valor dos repasses previstos",vl_desembolso_pc="Desembolsos recebidos")
  for(v in names(itens)) municipal(zz,v,paste0("cauc_",v),"CONVÊNIOS     /     PRIMEIRO ESTÁGIO NACIONAL",
    unname(itens[v]),switch(v,algum_convenio="Proporção de municípios",n_convenios="Instrumentos por município",
      paste0("R$ de ",cfg$extensoes$ano_final," por habitante")),D$anos_pre,D$anos_pos,D$ano_populacao,
      h=cfg$estimacao$banda_fixa,limiar=D$corte,rot_esq=paste0("Até ",num(D$corte,0)),rot_dir=paste0("Acima de ",num(D$corte,0)),
      fonte_g="Transferegov e IBGE")
  local_csv <- file.path(cfg$dir$proc,"painel.csv")
  if(file.exists(local_csv)) {
    loc <- fread(local_csv,na.strings="")
    loc <- loc[conta_valida==TRUE]
    itens <- c(deficit_pc="Déficit orçamentário",hiato_pc="Hiato fiscal",investimento_pc="Investimento municipal",
               tributos_pc="Receita tributária",despesa_pc="Despesa municipal",pessoal_pc="Despesa com pessoal")
    for(v in names(itens)) municipal(loc,v,paste0("contas_",v),"CONVÊNIOS     /     CONTAS MUNICIPAIS BALANCEADAS",
      unname(itens[v]),paste0("R$ de ",max(D$anos_pos)," por habitante"),D$anos_pre,D$anos_pos,D$ano_populacao,
      h=cfg$estimacao$banda_fixa,limiar=D$corte,rot_esq=paste0("Até ",num(D$corte,0)),rot_dir=paste0("Acima de ",num(D$corte,0)),
      fonte_g="Siconfi e IBGE")
  } else avisos <- c(avisos,"Sem painel local do passo 2. O caderno omite as contas fiscais do CAUC.")
  rgf <- file.path(cfg$dir$out,"siconfi","anuais.csv")
  if(file.exists(rgf) && !file.exists(file.path(cfg$dir$out,"siconfi","falhas.csv"))) {
    u <- fread(rgf,na.strings="")
    if(all(c("ano","distancia_pp","acima_2021","dtp_pct") %in% names(u))) {
      u[,`:=`(x=distancia_pp,s=acima_2021)]
      li <- cfg$extensoes$limite_pessoal
      municipal(u,"dtp_pct","lc178_pessoal","LC 178     /     DESPESA COM PESSOAL","Pessoal em relação à RCL ajustada",
        "Pontos percentuais",2018:2020,2023:2025,2021,h=max(cfg$extensoes$bandas_pessoal),
        limiar=li,lado_tratado=2L,rot_esq=paste0("Até ",li,"%"),rot_dir=paste0("Acima de ",li,"%"),fonte_g="Siconfi, RGF do Executivo",pessoal=TRUE)
    } else avisos <- c(avisos,"Faltam as medidas de pessoal do RGF.")
  } else avisos <- c(avisos,"LC 178 depende de outputs/siconfi/anuais.csv, sem dados suficientes nesta execução.")

  # Renderização vetorial e imagens avulsas. Todas as figuras são recriadas dos dados.
  msg("Renderizando ",length(paginas)," páginas em PDF e PNG")
  salvar_paginas <- function() {
    dest <- file.path(out,"graficos_rdd.pdf")
    tmp <- paste0(dest,".tmp")
    if(capabilities("cairo")) cairo_pdf(tmp,width=12,height=7.2,onefile=TRUE,family="sans") else
       pdf(tmp,width=12,height=7.2,onefile=TRUE)
    tryCatch(for(i in seq_along(paginas)) desenhar(paginas[[i]],i,length(paginas)),finally=dev.off())
    if(!file.rename(tmp,dest)) stop("Feche o PDF e execute novamente.")
    for(i in seq_along(paginas)) {
      png(file.path(out,"png",paste0(names(paginas)[i],".png")),width=12,height=7.2,units="in",res=190)
      tryCatch(desenhar(paginas[[i]],i,length(paginas)),finally=dev.off())
    }
  }
  salvar_paginas()
  gravar(rbindlist(resumo),out,"estimativas")
  gravar(rbindlist(pontos,fill=TRUE),out,"pontos")
  gravar(rbindlist(curvas,fill=TRUE),out,"retas_e_intervalos")
  gravar(rbindlist(sens),out,"sensibilidade_tempo")
  writeLines(enc2utf8(c("# Gráficos de descontinuidade","",
    "Leia graficos_rdd.pdf. As imagens estão em png. Em pontos.csv e retas_e_intervalos.csv, x é a distância ao corte. O lado 1 está à esquerda e o 2 à direita. Os círculos vazados são as previsões no corte.","",
    "## Séries mensais","",
    "O RTN está em bilhões de reais de outubro de 2026. A posição zero fica entre dezembro e janeiro. Os pontos são observações mensais descontado o componente sazonal estimado, centrado na média dos doze meses. Cada par federal compartilha a escala vertical. As regressões incluem tendência linear, indicador de pós, interação e efeitos fixos de mês do ano. As bandas são pontuais. Erros Newey–West com kernel de Bartlett, três defasagens e correção de graus de liberdade. O arquivo sensibilidade_tempo.csv também traz janelas de 18 e 30 meses, seis defasagens e versões sem ajuste sazonal. A janela de 30 meses inclui parte de 2026 para o arcabouço.",
    "O corte marca o início do exercício orçamentário. A janela de 2024 inclui a transição de 2023. A quebra observada pode refletir outros choques, antecipação, calendário de pagamentos e reversão de valores atípicos. Não é uma estimativa causal isolada da regra nem uma auditoria dos limites legais.","",
    "## Municípios","",
    "Amostra balanceada por desfecho. Cada ponto representa as médias de x e do desfecho em uma de dez faixas por lado. A regressão usa as observações originais e peso uniforme na janela. As retas são separadas no corte. O salto da variação é o salto posterior menos o anterior. A incerteza vem da covariância conjunta agrupada por município. A amostra das contas locais pode diferir da tabela do passo 3, que usa filtros e winsorização próprios. A próxima faixa do FPM em 50.941 habitantes está dentro da janela ampla. Verifique a sensibilidade às bandas estreitas antes de atribuir efeitos.",
    "Na LC 178, o gasto inicial define o grupo. Regressão à média, arredondamentos e seleção exigem cautela. São exigidos ao menos dez municípios por lado e variação suficiente.","",
    "## Cobertura nesta execução","",if(length(avisos)) avisos else "Todas as séries previstas foram desenhadas.","",
    "## Referências","",
    "- https://www.planalto.gov.br/ccivil_03/constituicao/emendas/emc/emc95.htm",
    "- https://www.planalto.gov.br/ccivil_03/leis/lcp/lcp200.htm",
    "- https://www.nber.org/papers/w23602",
    paste0("- ",cfg$download$urls$rtn))),file.path(out,"LEIA-ME.md"),useBytes=TRUE)
  msg("Caderno disponível em ",file.path(out,"graficos_rdd.pdf"))
})
