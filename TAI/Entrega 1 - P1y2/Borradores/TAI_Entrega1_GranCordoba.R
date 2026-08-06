# ============================================================
# Trabajo de Aplicacion Integrador (TAI) - Probabilidad y Estadistica
# Primera entrega (Semana 3) - Consignas 1 y 2
# Aglomerado 13 - Gran Cordoba - EPH 1er Trimestre 2025
# ============================================================

# --- Paquetes ---
# install.packages("readxl")   # ejecutar una sola vez si no esta instalado
library(readxl)

# Redondeo simetrico a 4 decimales para todo el trabajo
options(digits = 10)
r4 <- function(x) round(x, 4)

# --- 1) Importacion del dataset ---
datos <- read_excel("TAI-aglomerado13.xlsx", sheet = "aglomerado 13")

n <- nrow(datos)          # cantidad de hogares
n                          # 330

ITF <- datos$ITF          # Ingreso Total Familiar (cuantitativa continua)
IV1 <- datos$IV1          # Tipo de vivienda (cualitativa nominal)

# ============================================================
# CONSIGNA 2.1 - Tabla de frecuencias de ITF (variable continua agrupada)
# ============================================================

# Cantidad optima de intervalos - Regla de Sturges
k_exacto <- 1 + 3.322 * log10(n)
k <- round(k_exacto)                 # 9,3665 -> 9 intervalos
k_exacto; k

minITF <- min(ITF)
maxITF <- max(ITF)
rango  <- maxITF - minITF
amplitud <- rango / k                 # 735000
minITF; maxITF; rango; amplitud

# Limites de los intervalos
limites <- minITF + amplitud * (0:k)

# Clasificacion de cada hogar en su intervalo
# right = TRUE -> intervalos (a, b]; include.lowest incorpora el minimo
clases <- cut(ITF, breaks = limites, include.lowest = TRUE, right = FALSE, dig.lab = 10)

# Frecuencias
fi  <- as.numeric(table(clases))      # frecuencia absoluta
Fi  <- cumsum(fi)                     # frecuencia absoluta acumulada
hi  <- r4(fi / n)                     # frecuencia relativa
Hi  <- r4(cumsum(fi) / n)             # frecuencia relativa acumulada
marca <- (head(limites, -1) + tail(limites, -1)) / 2   # marca de clase

tabla_ITF <- data.frame(
  Intervalo   = levels(clases),
  Marca_clase = marca,
  fi = fi,
  Fi = Fi,
  hi = hi,
  Hi = Hi,
  hi_pct = r4(hi * 100),
  Hi_pct = r4(Hi * 100)
)
print(tabla_ITF)

# ============================================================
# CONSIGNA 2.2 - Tabla de frecuencias de IV1 (variable categorica)
# ============================================================

etiquetas <- c("1" = "Casa",
               "2" = "Departamento",
               "3" = "Pieza en inquilinato",
               "4" = "Pieza (no inquilinato)",
               "5" = "Local no construido para habitacion")

fi_v  <- as.numeric(table(IV1))
cats  <- names(table(IV1))
hi_v  <- r4(fi_v / n)

tabla_IV1 <- data.frame(
  Codigo   = cats,
  Categoria = etiquetas[cats],
  fi = fi_v,
  Fi = cumsum(fi_v),
  hi = hi_v,
  Hi = r4(cumsum(fi_v) / n),
  hi_pct = r4(hi_v * 100)
)
print(tabla_IV1)

# ============================================================
# CONSIGNA 2.3 - Frecuencias del TERCER intervalo de ITF
# ============================================================
tabla_ITF[3, ]

# ============================================================
# CONSIGNA 2.4 - Frecuencias de la CATEGORIA 2 (Departamento) de IV1
# ============================================================
tabla_IV1[tabla_IV1$Codigo == "2", ]
