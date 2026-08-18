# ==============================================================================
# MÓDULO:   categorias_mapbiomas.R
# OBJETIVO: Fuente única de verdad para agrupar las clases MapBiomas C3 en
#           super-categorías analíticas, CONSERVANDO el código/nombre original
#           para desglose interno (p. ej. Agricultura -> arroz/mosaico/otros).
# USO:      source("categorias_mapbiomas.R")  -> data.frame CAT y helper recat()
# ==============================================================================

# code   = valor de píxel MapBiomas · nombre = clase original (desglose interno)
# categoria = super-categoría analítica · cat_code = su código entero
# antropico = TRUE si es conversión de uso humano (para el indicador de efectividad)
CAT <- read.csv(text = "code,nombre,categoria,cat_code,antropico
5,Manglar,Manglar,1,FALSE
31,Acuicultura (langostineras),Acuicultura,2,TRUE
40,Arroz,Agricultura,3,TRUE
21,Mosaico agropecuario,Agricultura,3,TRUE
72,Otros cultivos,Agricultura,3,TRUE
18,Agricultura,Agricultura,3,TRUE
35,Palma aceitera,Agricultura,3,TRUE
15,Pasto,Agricultura,3,TRUE
9,Plantacion forestal,Agricultura,3,TRUE
24,Infraestructura urbana,Urbano,4,TRUE
30,Mineria,Urbano,4,TRUE
11,Zona pantanosa,Pantano_degradacion,5,FALSE
33,Rio/lago/oceano,Agua,6,FALSE
32,Salina costera,Salina,7,FALSE
61,Salar,Salina,7,FALSE
23,Playa,Sin_veg_natural,8,FALSE
25,Otra area sin veg.,Sin_veg_natural,8,FALSE
68,Otra area nat. sin veg.,Sin_veg_natural,8,FALSE
29,Afloramiento rocoso,Sin_veg_natural,8,FALSE
3,Bosque,Veg_natural_terrestre,9,FALSE
4,Bosque seco,Veg_natural_terrestre,9,FALSE
6,Bosque inundable,Veg_natural_terrestre,9,FALSE
12,Pastizal/herbazal,Veg_natural_terrestre,9,FALSE
13,Otra formacion no boscosa,Veg_natural_terrestre,9,FALSE
66,Matorral,Veg_natural_terrestre,9,FALSE
70,Loma costera,Veg_natural_terrestre,9,FALSE
34,Glaciar,Otro,10,FALSE
27,No observado,No_observado,11,FALSE
", stringsAsFactors = FALSE)

# Etiquetas y colores por super-categoría (para tablas/figuras)
CAT_LABELS <- c("1"="Manglar","2"="Acuicultura","3"="Agricultura","4"="Urbano",
                "5"="Pantano/degradacion","6"="Agua","7"="Salina",
                "8"="Sin veg. natural","9"="Veg. natural terrestre",
                "10"="Otro","11"="No observado")
CAT_COLS   <- c("1"="#04381d","2"="#6a0dad","3"="#f54ca9","4"="#af2a2a",
                "5"="#519799","6"="#2c7fff","7"="#fc8114","8"="#e0d0b0",
                "9"="#7dc975","10"="#93dfe6","11"="#dddddd")

# Categorías consideradas "conversión antrópica" (para efectividad)
CAT_ANTROPICO <- sort(unique(CAT$cat_code[CAT$antropico]))   # 2,3,4

# helper: reclasifica un ráster de códigos MapBiomas -> códigos de categoría
recat <- function(r) {
  suppressPackageStartupMessages(require(terra))
  out <- terra::classify(r, as.matrix(CAT[, c("code","cat_code")]), othersNA=TRUE)
  out
}
