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
# 4) Variables auxiliares
# =========================================================

BD$autos <- BD$num_auto + BD$num_van + BD$num_pick
BD$internet <- as.numeric(BD$conex_inte == 1)

# educa_jefe viene numérica (1 a 11), se convierte a texto con dos dígitos
BD$educa_jefe_chr <- sprintf("%02d", BD$educa_jefe)

BD$edu_jefe <- factor(
  BD$educa_jefe_chr,
  levels = c("01","02","03","04","05","06","07","08","09","10","11"),
  labels = c(
    "Sin instrucción",
    "Preescolar",
    "Primaria incompleta",
    "Primaria completa",
    "Secundaria incompleta",
    "Secundaria completa",
    "Preparatoria incompleta",
    "Preparatoria completa",
    "Profesional incompleta",
    "Profesional completa",
    "Posgrado"
  )
)

BD$ln_ing <- log(BD$ing_cor + 1)

# =========================================================
# 5) Puntajes NSE AMAI 2024
# =========================================================

# Educación
BD$puntos_educa <- 0
BD$puntos_educa[is.na(BD$educa_jefe)] <- NA
BD$puntos_educa[BD$educa_jefe == 3]  <- 6
BD$puntos_educa[BD$educa_jefe == 4]  <- 11
BD$puntos_educa[BD$educa_jefe == 5]  <- 12
BD$puntos_educa[BD$educa_jefe == 6]  <- 18
BD$puntos_educa[BD$educa_jefe == 7]  <- 23
BD$puntos_educa[BD$educa_jefe == 8]  <- 27
BD$puntos_educa[BD$educa_jefe == 9]  <- 36
BD$puntos_educa[BD$educa_jefe == 10] <- 59
BD$puntos_educa[BD$educa_jefe == 11] <- 85

# Baños
BD$puntos_bano <- 47
BD$puntos_bano[is.na(BD$bano_comp)] <- NA
BD$puntos_bano[BD$bano_comp == 0] <- 0
BD$puntos_bano[BD$bano_comp == 1] <- 24

# Autos
BD$puntos_autos <- 43
BD$puntos_autos[is.na(BD$autos)] <- NA
BD$puntos_autos[BD$autos == 0] <- 0
BD$puntos_autos[BD$autos == 1] <- 22

# Internet
BD$puntos_internet <- 0
BD$puntos_internet[is.na(BD$conex_inte)] <- NA
BD$puntos_internet[BD$conex_inte == 1] <- 32

# Ocupados
BD$puntos_ocupados <- 61
BD$puntos_ocupados[is.na(BD$ocupados)] <- NA
BD$puntos_ocupados[BD$ocupados == 0] <- 0
BD$puntos_ocupados[BD$ocupados == 1] <- 15
BD$puntos_ocupados[BD$ocupados == 2] <- 31
BD$puntos_ocupados[BD$ocupados == 3] <- 46

# Cuartos para dormir
BD$puntos_cuartos <- 32
BD$puntos_cuartos[is.na(BD$cuart_dorm)] <- NA
BD$puntos_cuartos[BD$cuart_dorm == 0] <- 0
BD$puntos_cuartos[BD$cuart_dorm == 1] <- 8
BD$puntos_cuartos[BD$cuart_dorm == 2] <- 16
BD$puntos_cuartos[BD$cuart_dorm == 3] <- 24

# =========================================================
# 6) Cálculo del NSE
# =========================================================

BD$puntos_NSE_NUEVO <- BD$puntos_educa +
  BD$puntos_bano +
  BD$puntos_autos +
  BD$puntos_internet +
  BD$puntos_ocupados +
  BD$puntos_cuartos

BD$NSE_NUEVO <- cut(
  BD$puntos_NSE_NUEVO,
  breaks = c(0, 47, 94, 115, 140, 167, 201, 300)
)

BD$NSE_NUEVO <- factor(
  BD$NSE_NUEVO,
  levels = c("(0,47]", "(47,94]", "(94,115]", "(115,140]", "(140,167]", "(167,201]", "(201,300]"),
  labels = c("E", "D", "D+", "C-", "C", "C+", "A/B")
)

# =========================================================
# 7) Diseño muestral
# =========================================================

design.ENIGH <- svydesign(
  id = ~upm_diseno,
  strata = ~est_dis_diseno,
  weights = ~factor_diseno,
  data = BD
)

# =========================================================
# 8) Resultados NSE
# =========================================================

dist_nse <- svytable(
  ~NSE_NUEVO,
  design.ENIGH,
  Ntotal = 100,
  na.action = na.pass,
  exclude = NULL
)

print(dist_nse)

# =========================================================
# 9) Modelo AMAI 2024
# =========================================================

modelo.AMAI.2024 <- svyglm(
  ln_ing ~ cuart_dorm + bano_comp + autos + internet + ocupados + edu_jefe + tot_integ,
  design = design.ENIGH,
  subset = (ing_cor < 1000000)
)

print(summary(modelo.AMAI.2024))

# AIC (puede salir NA en svyglm)
print(modelo.AMAI.2024$aic)

# Predichos vs reales
plot(
  fitted(modelo.AMAI.2024),
  modelo.AMAI.2024$y,
  col = "#a39f96",
  main = "Predichos vs Reales",
  xlab = "Ing Cor Predicho",
  ylab = "Ing Cor (Escala Log)"
)

# Correlación
print(cor(fitted(modelo.AMAI.2024), modelo.AMAI.2024$y))

# Pseudo R2
R2 <- 1 - modelo.AMAI.2024$deviance / modelo.AMAI.2024$null.deviance
print(R2)

# =========================================================
# 10) Chequeos útiles
# =========================================================

print(table(BD$edu_jefe, useNA = "ifany"))
print(summary(BD$puntos_NSE_NUEVO))

# =========================================================
# 11) Cuantiles de ingreso por NSE
# =========================================================

niveles <- levels(BD$NSE_NUEVO)

rangos_nse <- lapply(niveles, function(n) {
  subdesign <- subset(design.ENIGH, NSE_NUEVO == n)
  q <- svyquantile(
    ~ing_cor,
    subdesign,
    quantiles = c(0.25, 0.5, 0.75),
    na.rm = TRUE
  )
  
  data.frame(
    NSE = n,
    p25 = as.numeric(q[[1]][1]),
    p50 = as.numeric(q[[1]][2]),
    p75 = as.numeric(q[[1]][3])
  )
})

rangos_nse <- do.call(rbind, rangos_nse)
print(rangos_nse)

# =========================================================
# 12) Promedio de ingreso por NSE
# =========================================================

promedio_nse <- svyby(
  ~ing_cor,
  ~NSE_NUEVO,
  design.ENIGH,
  svymean,
  na.rm = TRUE,
  keep.var = FALSE
)

col_promedio <- setdiff(names(promedio_nse), "NSE_NUEVO")[1]

promedio_nse <- promedio_nse[, c("NSE_NUEVO", col_promedio)]
names(promedio_nse) <- c("NSE_NUEVO", "ing_cor")

print(promedio_nse)

# =========================================================
# 13) Tabla final para cliente
# =========================================================

tabla_final <- merge(
  rangos_nse,
  promedio_nse,
  by.x = "NSE",
  by.y = "NSE_NUEVO"
)

# Convertir ingreso trimestral a mensual
tabla_final$p25 <- tabla_final$p25 / 3
tabla_final$p50 <- tabla_final$p50 / 3
tabla_final$p75 <- tabla_final$p75 / 3
tabla_final$ing_cor <- tabla_final$ing_cor / 3

# Renombrar columnas
names(tabla_final) <- c(
  "NSE",
  "Min_tipico",
  "Mediana",
  "Max_tipico",
  "Promedio"
)

# Redondear a centenas
tabla_final$Min_tipico <- round(tabla_final$Min_tipico, -2)
tabla_final$Mediana <- round(tabla_final$Mediana, -2)
tabla_final$Max_tipico <- round(tabla_final$Max_tipico, -2)
tabla_final$Promedio <- round(tabla_final$Promedio, -2)

# Agregar porcentaje poblacional
dist <- svytable(~NSE_NUEVO, design.ENIGH, Ntotal = 100)
tabla_final$Porcentaje <- as.numeric(dist[tabla_final$NSE])

# Orden final de columnas
tabla_final <- tabla_final[, c("NSE", "Porcentaje", "Min_tipico", "Mediana", "Promedio", "Max_tipico")]

# Ordenar NSE correctamente
tabla_final$NSE <- factor(
  tabla_final$NSE,
  levels = c("E", "D", "D+", "C-", "C", "C+", "A/B")
)

tabla_final <- tabla_final[order(tabla_final$NSE), ]

print(tabla_final)

# =========================================================
# 14) Exportar tabla final
# =========================================================

write.csv(tabla_final, "tabla_ingresos_por_nse_enigh_2024.csv", row.names = FALSE)


library(ggplot2)

# Asegurar orden correcto de NSE
tabla_final$NSE <- factor(
  tabla_final$NSE,
  levels = c("E", "D", "D+", "C-", "C", "C+", "A/B")
)

# Gráfica
ggplot(tabla_final, aes(x = NSE)) +
  
  # Rango (barra flotante)
  geom_linerange(
    aes(ymin = Min_tipico, ymax = Max_tipico),
    size = 4,
    color = "#a6bddb"
  ) +
  
  # Punto del promedio
  geom_point(
    aes(y = Promedio),
    size = 3,
    color = "#045a8d"
  ) +
  
  # Etiquetas de promedio (opcional)
  geom_text(
    aes(y = Promedio, label = scales::comma(Promedio)),
    vjust = -1,
    size = 3
  ) +
  
  # Formato eje Y
  scale_y_continuous(labels = scales::comma) +
  
  # Títulos
  labs(
    title = "Ingreso mensual por Nivel Socioeconómico",
    subtitle = "Rango típico (P25–P75) y promedio",
    x = "Nivel Socioeconómico",
    y = "Ingreso mensual (MXN)"
  ) +
  
  # Estilo limpio tipo consultoría
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

library(ggplot2)
library(scales)

# Asegurar orden correcto de NSE
tabla_final$NSE <- factor(
  tabla_final$NSE,
  levels = c("E", "D", "D+", "C-", "C", "C+", "A/B")
)

# Gráfica
p <- ggplot(tabla_final, aes(x = NSE)) +
  
  # Rango (P25–P75)
  geom_linerange(
    aes(ymin = Min_tipico, ymax = Max_tipico),
    size = 5,
    color = "#c6dbef"
  ) +
  
  # Punto del promedio
  geom_point(
    aes(y = Promedio),
    size = 3.5,
    color = "#08306b"
  ) +
  
  # Etiquetas de promedio
  geom_text(
    aes(y = Promedio, label = comma(Promedio)),
    hjust = -0.3,
    size = 3.5,
    color = "#08306b"
  ) +
  
  # Formato eje Y
  scale_y_continuous(
    labels = comma,
    expand = expansion(mult = c(0.05, 0.15))
  ) +
  
  # Títulos
  labs(
    title = "Ingreso mensual por Nivel Socioeconómico (ENIGH,2024)",
    subtitle = "Rango y promedio",
    x = "",
    y = "Ingreso mensual (MXN)"
  ) +
  
  # Voltear para formato horizontal (mejor en ppt)
  coord_flip() +
  
  # Tema limpio
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    axis.text.y = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank()
  )

# Mostrar
print(p)

library(gt)
library(scales)
library(dplyr)

# Asegurar orden
tabla_final$NSE <- factor(
  tabla_final$NSE,
  levels = c("E", "D", "D+", "C-", "C", "C+", "A/B")
)

tabla_nse_gt <- tabla_final %>%
  arrange(NSE) %>%
  mutate(
    Porcentaje = paste0(round(Porcentaje, 1), "%"),
    Min_tipico = dollar(Min_tipico, prefix = "$", big.mark = ",", accuracy = 1),
    Mediana = dollar(Mediana, prefix = "$", big.mark = ",", accuracy = 1),
    Promedio = dollar(Promedio, prefix = "$", big.mark = ",", accuracy = 1),
    Max_tipico = dollar(Max_tipico, prefix = "$", big.mark = ",", accuracy = 1)
  ) %>%
  gt() %>%
  tab_header(
    title = md("**Ingreso mensual por Nivel Socioeconómico**"),
    subtitle = "Rango típico, mediana y promedio estimados con ENIGH 2024"
  ) %>%
  cols_label(
    NSE = "NSE",
    Porcentaje = "% población",
    Min_tipico = "Mín. típico",
    Mediana = "Mediana",
    Promedio = "Promedio",
    Max_tipico = "Máx. típico"
  ) %>%
  tab_spanner(
    label = "Ingreso mensual del hogar",
    columns = c(Min_tipico, Mediana, Promedio, Max_tipico)
  ) %>%
  tab_style(
    style = cell_fill(color = "#08306b"),
    locations = cells_column_labels(everything())
  ) %>%
  tab_style(
    style = cell_text(color = "white", weight = "bold"),
    locations = cells_column_labels(everything())
  ) %>%
  tab_style(
    style = cell_fill(color = "#c6dbef"),
    locations = cells_body(rows = as.numeric(NSE) %% 2 == 0)
  ) %>%
  tab_style(
    style = cell_text(weight = "bold", color = "#08306b"),
    locations = cells_body(columns = NSE)
  ) %>%
  tab_options(
    table.font.names = "Arial",
    table.font.size = 13,
    heading.title.font.size = 18,
    heading.subtitle.font.size = 12,
    table.border.top.color = "#08306b",
    table.border.bottom.color = "#08306b",
    column_labels.background.color = "#08306b",
    data_row.padding = px(6)
  ) %>%
  tab_source_note(
    source_note = "Fuente: estimaciones propias con base en ENIGH 2024. Ingreso corriente trimestral convertido a mensual."
  )

tabla_nse_gt