# ============================================================
# Trabajo de Aplicacion Integrador (TAI) - Probabilidad y Estadistica
# Primera entrega (Semana 3) - Preguntas 1 y 2
# Aglomerado 13 - Gran Cordoba - EPH 1er Trimestre 2025 (INDEC)
# Alumno: KADDOUR, FRANCO - Comision 11
# ============================================================
# El script se ejecuta de principio a fin sin errores.
# El dataset "TAI-aglomerado13.xlsx" debe estar en la misma carpeta
# que este archivo (o ajustar la ruta con setwd()).
# ============================================================

# --- Paquetes ---
# install.packages("readxl")   # ejecutar una sola vez si no esta instalado
library(readxl)

# Trabajamos con redondeo simetrico y 4 decimales de precision
r4 <- function(x) round(x, 4)

# --- 1) Importacion del dataset ---
datos <- read_excel("TAI-aglomerado13.xlsx", sheet = "aglomerado 13")

n <- nrow(datos)          # cantidad de hogares relevados
ITF <- datos$ITF          # Ingreso Total Familiar (cuantitativa continua)
IV1 <- datos$IV1          # Tipo de vivienda (cualitativa nominal)

# ============================================================
# CONTROL PREVIO - codigos especiales y valores de no respuesta
# La consigna pide revisar los datos antes de calcular.
# ============================================================
sum(is.na(ITF))           # valores faltantes en ITF -> 0
sum(ITF == 0)             # ITF sin ingresos declarados -> 0
sum(is.na(IV1))           # valores faltantes en IV1 -> 0
sort(unique(IV1))         # categorias presentes de IV1 -> 1, 2, 3
# Conclusion: no hay valores faltantes ni codigos especiales (9/99) en
# estas variables, por lo que se trabaja con los 330 registros completos.
# No se elimina ni se transforma ningun registro.

# ============================================================
# PREGUNTA 2.1 - Tabla de frecuencias de ITF (continua, agrupada)
# ============================================================

# Cantidad optima de intervalos - Regla de Sturges
k_exacto <- 1 + 3.322 * log10(n)     # 9,3665
k <- round(k_exacto)                 # -> 9 intervalos

minITF <- min(ITF)                   # 60000
maxITF <- max(ITF)                   # 6675000
rango  <- maxITF - minITF            # 6615000
amplitud <- rango / k                # 735000

# Limites de los 9 intervalos
limites <- minITF + amplitud * (0:k)

# Clasificacion de cada hogar en su intervalo [a, b); el ultimo cerrado
clases <- cut(ITF, breaks = limites, include.lowest = TRUE,
              right = FALSE, dig.lab = 10)

# Frecuencias
fi  <- as.numeric(table(clases))              # frecuencia absoluta
Fi  <- cumsum(fi)                             # frec. absoluta acumulada
hi  <- r4(fi / n)                             # frecuencia relativa
Hi  <- r4(cumsum(fi) / n)                     # frec. relativa acumulada
marca <- (head(limites, -1) + tail(limites, -1)) / 2   # marca de clase

tabla_ITF <- data.frame(
  Intervalo   = levels(clases),
  Marca_clase = marca,
  fi = fi, Fi = Fi,
  hi = hi, Hi = Hi,
  hi_porc = r4(hi * 100),
  Hi_porc = r4(Hi * 100)
)
print(tabla_ITF)

# ============================================================
# PREGUNTA 2.2 - Tabla de frecuencias de IV1 (categorica)
# ============================================================
etiquetas <- c("1" = "Casa",
               "2" = "Departamento",
               "3" = "Pieza en inquilinato",
               "4" = "Pieza (no inquilinato)",
               "5" = "Local no construido para habitacion")

fi_v <- as.numeric(table(IV1))
cats <- names(table(IV1))
hi_v <- r4(fi_v / n)

tabla_IV1 <- data.frame(
  Codigo    = cats,
  Categoria = etiquetas[cats],
  fi = fi_v,
  Fi = cumsum(fi_v),
  hi = hi_v,
  hi_porc = r4(hi_v * 100)
)
print(tabla_IV1)

# ============================================================
# PREGUNTA 2.3 - Frecuencias del TERCER intervalo de ITF
# ============================================================
print(tabla_ITF[3, ])
# fi=59  -> 59 hogares con ITF entre $1.530.000 y $2.265.000
# Fi=283 -> 283 hogares con ITF menor a $2.265.000
# hi=0,1788 -> 17,88% de los hogares en ese rango
# Hi=0,8576 -> 85,76% de los hogares con ITF por debajo de $2.265.000

# ============================================================
# PREGUNTA 2.4 - Frecuencias de la CATEGORIA 2 (Departamento) de IV1
# ============================================================
print(tabla_IV1[tabla_IV1$Codigo == "2", ])
# fi=118 -> 118 hogares habitan en departamento
# hi=0,3576 -> 35,76% de los hogares vive en departamento
# Las frecuencias acumuladas no corresponden: IV1 es cualitativa nominal
# (sus categorias no tienen orden, acumularlas no tiene interpretacion).
