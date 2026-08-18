# ==============================================================================
# SCRIPT:   fragmentacion.R   [Fase 1 — dimensión de configuración / fragmentación]
# OBJETIVO: El manglar no solo pierde ÁREA: ¿pierde ESTRUCTURA? Métricas de
#           fragmentación (FRAGSTATS vía landscapemetrics) por época E0->E3 y zona:
#           nº parches, parche mayor (LPI), borde total/densidad, aislamiento (ENN),
#           área núcleo (core). Encaja en la tesis: ¿protege el ANP la configuración?
# NOTA:     Máscara de manglar modal por época, PROYECTADA a UTM 17S (EPSG:32717)
#           para que perímetro/área/ENN salgan en metros. Por zona se recorta la
#           máscara (parte parches en el límite de zona -> declarado en limitaciones).
# OUTPUT:   08_OUTPUTS/fragmentacion_epoca_zona.csv · 09_FIGURES/fragmentacion.png
# ==============================================================================
source("00_paths.R"); suppressPackageStartupMessages({library(terra); library(landscapemetrics)})
DR <- file.path(PROJECT_DIR,"03_DATA_RAW")
r <- rast(file.path(DR,"MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y",1985:2024)
zona <- rast(file.path(OUT_DIR,"zonas_manglar.tif")); zonn<-zona; levels(zonn)<-NULL
mod<-function(yy) modal(r[[paste0("y",yy)]])
E <- list(E0_1985_87=mod(1985:1987), E1_1996_98=mod(1996:1998),
          E2_2014_16=mod(2014:2016), E3_2022_24=mod(2022:2024))

# --- Proyección a UTM 17S (metros) --------------------------------------------
utm  <- "EPSG:32717"
tmpl <- project(rast(r[[1]]), utm, res=30)                 # grilla UTM 30 m
zU   <- project(zonn, tmpl, method="near")
mkmask <- function(mE) mask(ifel(mE==5,1,2), mE)           # 1=manglar, 2=resto, NA=fuera dominio
WHAT <- c("lsm_c_ca","lsm_c_np","lsm_c_area_mn","lsm_c_lpi",
          "lsm_c_te","lsm_c_ed","lsm_c_enn_mn","lsm_c_tca","lsm_c_cai_mn")
scopes <- list(dominio=NULL, nucleo=1, ZA=2, fuera=3)

rows <- list()
for(en in names(E)){
  mU <- project(mkmask(E[[en]]), tmpl, method="near")
  for(sn in names(scopes)){
    zv <- scopes[[sn]]
    lm <- if(is.null(zv)) mU else mask(mU, ifel(zU==zv,1,NA))
    met <- calculate_lsm(lm, what=WHAT, directions=8, edge_depth=3)  # core: 3 celdas ~90 m
    met <- met[met$class==1,]                                        # solo manglar
    v <- setNames(met$value, met$metric)
    rows[[paste(en,sn)]] <- data.frame(epoca=en, zona=sn,
      area_ha=round(unname(v["ca"]),0), n_parches=unname(v["np"]),
      parche_medio_ha=round(unname(v["area_mn"]),2), LPI_pct=round(unname(v["lpi"]),1),
      borde_total_km=round(unname(v["te"])/1000,1), densidad_borde=round(unname(v["ed"]),1),
      ENN_m=round(unname(v["enn_mn"]),0), core_ha=round(unname(v["tca"]),0),
      core_idx_pct=round(unname(v["cai_mn"]),1))
  }
}
frag <- do.call(rbind, rows); rownames(frag)<-NULL
write.csv(frag, file.path(OUT_DIR,"fragmentacion_epoca_zona.csv"), row.names=FALSE)
cat("=== Fragmentación por época y zona ===\n"); print(frag, row.names=FALSE)

# --- Figura: 6 lentes de configuración, curadas y guiadas (3 zonas) -----------
# Curación (v2): se quita 'dominio' (agregado, ruido) y la 'Densidad de borde'
# (contraintuitiva: el núcleo sale alto por sus caños internos, no en el relato).
# En su lugar el INTERIOR DE BOSQUE absoluto (TCA, ha): hace visible el -27% de la
# ZA que cita el texto. Fila 1 = los tres hallazgos; fila 2 = apoyo. Cada panel
# lleva su lectura y un aviso de si "más alto" es mejor o peor.
ep <- c(1986,1997,2015,2023); zn<-c("nucleo","ZA","fuera")
col<-c(nucleo="#1f8a3b",ZA="#e07e22",fuera="#c0392b"); znlab<-c("núcleo","ZA","fuera")
pick<-function(z,m) sapply(names(E), function(e) frag[frag$epoca==e & frag$zona==z, m])
panel<-function(m,ylab,main,lectura,ann=NULL){
  M<-sapply(zn,pick,m=m); yr<-range(M,na.rm=TRUE); pad<-diff(yr)*0.14
  matplot(ep, M, type="b", pch=19, lty=1, lwd=2.4, col=col, xaxt="n",
          xlab="", ylab=ylab, main="", ylim=c(yr[1]-pad, yr[2]+pad))
  axis(1, at=ep, labels=c("E0","E1","E2","E3"))
  title(main=main, line=1.95, cex.main=1.05)
  mtext(lectura, side=3, line=0.4, cex=0.58, col="gray35")
  if(!is.null(ann)) for(a in ann) text(a$x,a$y,a$t,col=a$col,cex=0.74,font=2,pos=a$pos)
}
out<-file.path(FIG_DIR,"fragmentacion.png")
png(out,width=1740,height=1090,res=140); par(mfrow=c(2,3), mar=c(3.4,4.3,3.9,1.2), mgp=c(2.6,0.7,0))
# --- Fila 1: los tres hallazgos ---
panel("LPI_pct","% del manglar","Parche mayor (LPI)",
      "el núcleo mantiene un bloque dominante · más alto = más compacto",
      ann=list(list(x=2015,y=22,t="núcleo ≈22% (estable)",col="#1f8a3b",pos=1)))
legend(2003, 10.5, znlab, col=col, lwd=2.4, bty="n", cex=0.92, title="zona")
panel("core_ha","ha","Interior de bosque (TCA)",
      "el interior de la ZA cae −27%, más que su área (−18%) · más alto = mejor",
      ann=list(list(x=2023,y=710,t="ZA −27%",col="#e07e22",pos=2)))
panel("ENN_m","m","Aislamiento entre parches (ENN)",
      "fuera del ANP los parches quedan más lejos · más alto = más aislado",
      ann=list(list(x=2023,y=153,t="fuera +34%",col="#c0392b",pos=2)))
# --- Fila 2: apoyo ---
panel("n_parches","nº parches","Nº de parches (NP)",
      "el núcleo = pocos parches; fuera se fragmenta · más alto = más fragmentado")
panel("parche_medio_ha","ha","Tamaño medio de parche",
      "parches del núcleo ~4× mayores que fuera · más alto = mejor")
panel("core_idx_pct","% del área","Interior por parche (CAI)",
      "en el núcleo casi todo parche tiene interior · más alto = mejor")
dev.off(); cat("\n[OK] figura:", out, "\n")
