# ==============================================================================
# SCRIPT:   cronologia_ganancia_perdida.R   [Fase 1 — Eje 4, complemento temporal]
# OBJETIVO: Descomponer la trayectoria en sus dos motores, en el TIEMPO:
#           (a) ¿CUÁNDO empezó a aparecer el manglar NUEVO (ganancia vs base 1985-87)
#               y cómo se acumula por zona?
#           (b) ¿La PÉRDIDA del manglar de 1985 se revierte o es permanente? (ZA)
#           Base fija = modal(1985-87)==5. Por año: ganancia = píxel manglar hoy que
#           NO era manglar en la base; pérdida = píxel base que hoy NO es manglar.
# OUTPUT:   08_OUTPUTS/cronologia_ganancia_perdida.csv · 09_FIGURES/cronologia_ganancia_perdida.png
# ==============================================================================
source("00_paths.R"); suppressPackageStartupMessages(library(terra))
r <- rast(file.path(PROJECT_DIR,"03_DATA_RAW/MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y",1985:2024); yrs <- 1985:2024
zona <- rast(file.path(OUT_DIR,"zonas_manglar.tif")); zonn<-zona; levels(zonn)<-NULL
csz  <- cellSize(r[[1]], unit="ha")
base <- modal(r[[paste0("y",1985:1987)]])==5                 # línea base de manglar

zid <- c(nucleo=1, ZA=2, fuera=3)
G <- L <- matrix(0, nrow=3, ncol=length(yrs), dimnames=list(names(zid), yrs))
for(i in seq_along(yrs)){
  m  <- r[[i]]==5
  gv <- zonal((!base & m)*csz, zonn, "sum", na.rm=TRUE)      # ganancia (manglar nuevo)
  lv <- zonal(( base & !m)*csz, zonn, "sum", na.rm=TRUE)     # pérdida del manglar de 1985
  G[,i] <- gv[match(zid, gv[,1]),2]; L[,i] <- lv[match(zid, lv[,1]),2]
}
# suavizado 3 años (amortigua el parpadeo mareal; la tendencia manda)
sm <- function(v){ s<-stats::filter(v, rep(1/3,3), sides=2); s[1]<-v[1]; s[length(v)]<-v[length(v)]; as.numeric(s) }
Gs <- t(apply(G,1,sm)); Ls <- t(apply(L,1,sm)); dimnames(Gs)<-dimnames(Ls)<-dimnames(G)

write.csv(data.frame(anio=rep(yrs,each=3), zona=rownames(G),
          ganancia_ha=round(as.vector(G),1), perdida_ha=round(as.vector(L),1)),
          file.path(OUT_DIR,"cronologia_ganancia_perdida.csv"), row.names=FALSE)
cat("=== Manglar NUEVO acumulado (ha) en años clave ===\n")
print(round(Gs[,as.character(c(1990,1997,2005,2015,2024))],0))
cat("\n=== Manglar de 1985 PERDIDO (ha) en años clave ===\n")
print(round(Ls[,as.character(c(1990,1997,2005,2015,2024))],0))

# --- Figura: cronología ganancia (izq) vs pérdida (der) por zona --------------
ZC <- c(nucleo="#1f8a3b", ZA="#e07e22", fuera="#c0392b")
hitos <- c(1988,1997,2016); hl <- c("creación\n1988","Ramsar\n1997","Biósfera\n2016")
out_f <- file.path(FIG_DIR,"cronologia_ganancia_perdida.png")
png(out_f, width=1780, height=780, res=140)
par(mfrow=c(1,2), mar=c(3.4,4.4,3.6,1), oma=c(1.6,0,0,0), mgp=c(2.7,0.7,0))
drawpanel <- function(M, main, ymax){
  matplot(yrs, t(M), type="l", lty=1, lwd=3, col=ZC, ylim=c(0,ymax), xlim=c(1986.5,2024),
          xlab="", ylab="ha respecto a la base 1985-87", main=main)
  abline(v=hitos, col="gray75", lty=3)
  text(hitos, ymax, hl, pos=1, offset=0.2, cex=.58, col="gray40")
  matpoints(yrs, t(M), pch=16, cex=.35, col=ZC)
}
ymax <- max(Gs, Ls)*1.08
drawpanel(Gs, "(a) Ganancia acumulada: manglar nuevo\n(respecto a la cobertura de 1985-87)", ymax)
legend(2003, ymax*0.99, legend=c("núcleo","ZA","fuera"), col=ZC, lwd=3, bty="n",
       cex=.85, title="zona")
drawpanel(Ls, "(b) Pérdida acumulada: manglar de 1985-87\n(¿se revierte o es permanente?)", ymax)
mtext("Curvas suavizadas a 3 años (amortiguan el parpadeo mareal) · ganancia y pérdida medidas contra la cobertura de 1985-87",
      side=1, outer=TRUE, line=-0.3, cex=.64, col="gray45")
dev.off(); cat("\n[OK] figura:", out_f, "\n")
