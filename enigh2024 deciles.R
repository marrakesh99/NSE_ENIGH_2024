library(survey)

# =========================================================
# 1) Lectura de archivos
# =========================================================

VIVIENDAS <- read.csv("viviendas.csv", stringsAsFactors = FALSE)
HOGARES <- read.csv("hogares.csv", stringsAsFactors = FALSE)
CONCENTRADO <- read.csv("concentradohogar.csv", stringsAsFactors = FALSE)

# =========================================================
# 2) Uniones
# =========================================================

FULL_H <- merge(
  HOGARES,
  CONCENTRADO,
  by = c("folioviv", "foliohog"),
  all.x = TRUE
)

BD <- merge(
  FULL_H,
  VIVIENDAS,
  by = "folioviv",
  all.x = TRUE
)

# =========================================================
# 3) Unificar variables de diseño muestral
# =========================================================

BD$upm_diseno <- ifelse(
  !is.na(BD$upm.x), BD$upm.x,
  ifelse(!is.na(BD$upm.y), BD$upm.y, BD$upm)
)

BD$est_dis_diseno <- ifelse(
  !is.na(BD$est_dis.x), BD$est_dis.x,
  ifelse(!is.na(BD$est_dis.y), BD$est_dis.y, BD$est_dis)
)

BD$factor_diseno <- ifelse(
  !is.na(BD$factor.x), BD$factor.x,
  ifelse(!is.na(BD$factor.y), BD$factor.y, BD$factor)
)

# =========================================================
# 4) Diseño muestral
# =========================================================

design.ENIGH <- svydesign(
  id = ~upm_diseno,
  strata = ~est_dis_diseno,
  weights = ~factor_diseno,
  data = BD
)

# =========================================================
# 5) Cortes ponderados de deciles de ingreso
# =========================================================

q_obj <- svyquantile(
  ~ing_cor,
  design.ENIGH,
  quantiles = seq(0.1, 0.9, by = 0.1),
  na.rm = TRUE,
  ci = FALSE
)

cortes_deciles <- as.numeric(q_obj[[1]])
cortes_deciles <- unique(cortes_deciles)

cat("Cortes internos de deciles trimestrales:\n")
print(cortes_deciles)
cat("Número de cortes internos:", length(cortes_deciles), "\n")

# =========================================================
# 6) Crear variable de decil
# =========================================================

breaks_decil <- c(-Inf, cortes_deciles, Inf)
n_grupos <- length(breaks_decil) - 1

BD$DECIL <- cut(
  BD$ing_cor,
  breaks = breaks_decil,
  labels = paste0("Decil_", seq_len(n_grupos)),
  include.lowest = TRUE,
  right = TRUE
)

BD$DECIL <- factor(
  BD$DECIL,
  levels = paste0("Decil_", seq_len(n_grupos))
)

design.ENIGH <- update(design.ENIGH, DECIL = BD$DECIL)

cat("Distribución porcentual ponderada por decil:\n")
print(svytable(~DECIL, design.ENIGH, Ntotal = 100))

# =========================================================
# 7) Promedio ponderado de ingreso por decil
# =========================================================

promedio_decil <- svyby(
  ~ing_cor,
  ~DECIL,
  design.ENIGH,
  svymean,
  na.rm = TRUE,
  keep.var = FALSE
)

col_promedio <- setdiff(names(promedio_decil), "DECIL")[1]

promedio_decil <- promedio_decil[, c("DECIL", col_promedio)]
names(promedio_decil) <- c("Decil", "Promedio")

# =========================================================
# 8) Límites reales de cada decil
# =========================================================

limites_decil <- data.frame(
  Decil = paste0("Decil_", seq_len(n_grupos)),
  Min = c(0, cortes_deciles),
  Max = c(cortes_deciles, NA)
)

# =========================================================
# 9) Tabla final
# =========================================================

tabla_deciles <- merge(
  limites_decil,
  promedio_decil,
  by = "Decil",
  all.x = TRUE
)

# Convertir ingreso trimestral a mensual
tabla_deciles$Min <- tabla_deciles$Min / 3
tabla_deciles$Max <- tabla_deciles$Max / 3
tabla_deciles$Promedio <- tabla_deciles$Promedio / 3

# Redondear a centenas
tabla_deciles$Min <- round(tabla_deciles$Min, -2)
tabla_deciles$Max <- round(tabla_deciles$Max, -2)
tabla_deciles$Promedio <- round(tabla_deciles$Promedio, -2)

# Para el último decil, el máximo real es abierto
tabla_deciles$Max[tabla_deciles$Decil == paste0("Decil_", n_grupos)] <- NA

# Ordenar deciles
tabla_deciles$Decil <- factor(
  tabla_deciles$Decil,
  levels = paste0("Decil_", seq_len(n_grupos))
)

tabla_deciles <- tabla_deciles[order(tabla_deciles$Decil), ]

# Renombrar columnas para cliente
names(tabla_deciles) <- c("Decil", "Desde", "Hasta", "Promedio")

cat("Tabla final mensual por decil:\n")
print(tabla_deciles)

# =========================================================
# 10) Exportar tabla final
# =========================================================

write.csv(
  tabla_deciles,
  "tabla_ingresos_por_decil_enigh_2024.csv",
  row.names = FALSE
)