#=================================================
# EVALUACIÓN FINAL MÓDULO IV - R STUDIO
# Alumno: GONZALES PAUCAR ZIDANE FIDEL
# Tema: Precios de combustibles de distribuidores minoristas (Perú, 2026)
# Fuente: OSINERGMIN - Plataforma Nacional de Datos Abiertos
#=================================================

# ==================== EXPLICACIÓN DEL TRABAJO ====================
# PROBLEMA / OPORTUNIDAD
# Los combustibles son un insumo clave del transporte y de los costos de
# muchas actividades económicas. Con los precios declarados por los
# distribuidores minoristas a OSINERGMIN (2026, 1,326 registros), se
# analiza si el precio es uniforme en el país o si hay diferencias según
# el tipo de combustible y la región. Un precio mayor fuera de Lima y
# Callao encarece los costos de quienes operan en el resto del país.
#
# PRIORIZACIÓN (análisis univariado y bivariado)
# El diésel S-50 concentra el 68.6% de los registros (910 de 1,326) y lo
# declaran 95 empresas distintas, por lo que es el segmento más relevante
# y representativo. Otros segmentos pesan menos: el petróleo industrial
# (19.6%) lo declaran solo 2 empresas, y el gasohol (0.9%) solo 1.
# El diésel B5/Diesel 2 tiene el mayor precio promedio (S/ 23.3) y la mayor
# brecha entre mínimo y máximo (S/ 2.92), pero apenas pesa el 10.9%.
#
# ANÁLISIS FINAL (segmento: diésel S-50)
# - Precio máximo promedio: S/ 21.4 en Lima y Callao frente a S/ 23.1 en
#   el resto del país (mediana: 21.3 vs. 24.0 soles por galón).
# - La diferencia es significativa según la prueba de Wilcoxon
#   (p < 0.001): el resto del país declara precios más altos.
# - La brecha promedio entre precio máximo y mínimo también es mayor fuera
#   de Lima y Callao (S/ 1.74 vs. S/ 1.22).
# - El precio mínimo y el máximo declarados están fuertemente relacionados
#   (correlación = 0.84).
#
# LIMITACIONES
# - Son precios declarados, no precios efectivamente pagados ni ventas.
# - Cada empresa puede tener varios registros, así que las observaciones
#   no son del todo independientes.
# - El análisis es descriptivo: muestra diferencias, no causas.
# ==================================================================

library(dplyr)
library(ggplot2)
library(scales)

rm(list = ls())

# 1) LECTURA ------------------------------------------------------
ruta <- "./Datos/CL-Registro-precios-DMIN.csv"
df <- read.csv(ruta, sep = ";", fileEncoding = "UTF-8", strip.white = TRUE)

# limpiar espacios sobrantes en textos (como en clase con gsub)
df <- df %>% mutate(across(where(is.character), ~ trimws(gsub(" {2,}", " ", .x))))
glimpse(df)

# 2) LIMPIEZA Y VARIABLES ----------------------------------------
d <- df %>%
  transmute(
    ruc          = RUC,
    departamento = DEPARTAMENTO,
    producto     = toupper(PRODUCTO),
    fecha        = as.Date(substr(FECHA_DE_REGISTRO, 1, 10), format = "%Y/%m/%d"),
    precio_min   = suppressWarnings(as.numeric(gsub(",", ".", PRECIO_MIN_SOLES))),
    precio_max   = suppressWarnings(as.numeric(gsub(",", ".", PRECIO_MAX_SOLES)))
  ) %>%
  mutate(
    # agrupamos los nombres de producto (estaban escritos de forma distinta)
    producto_grupo = case_when(
      grepl("GASOHOL", producto)    ~ "GASOHOL",
      grepl("INDUSTRIAL", producto) ~ "PETROLEO INDUSTRIAL",
      grepl("S-50", producto)       ~ "DIESEL S-50",
      TRUE                          ~ "DIESEL B5 / DIESEL 2"
    ),
    region = if_else(departamento %in% c("LIMA", "PROV. CONST. DEL CALLAO"),
                     "Lima y Callao", "Resto del pais"),
    brecha = precio_max - precio_min
  ) %>%
  # quitamos registros inconsistentes (sin precio, cero, o max < min)
  filter(!is.na(precio_min), !is.na(precio_max),
         precio_min > 0, precio_max >= precio_min)

cat("Registros originales:", nrow(df), "| validos:", nrow(d), "\n")
summary(d[, c("precio_min", "precio_max", "brecha")])

dir.create("imagenes", showWarnings = FALSE)

# 3) ANÁLISIS UNIVARIADO ------------------------------------------
# G1: distribución del precio máximo por tipo de combustible
g1 <- ggplot(d, aes(x = precio_max)) +
  geom_histogram(fill = "steelblue", col = "white", bins = 30) +
  facet_wrap(~producto_grupo, scales = "free") +
  labs(title = "Distribución del precio máximo declarado por combustible",
       subtitle = "Distribuidores minoristas, 2026",
       x = "Precio máximo (S/ por galón)", y = "Frecuencia",
       caption = "Fuente: OSINERGMIN. Elaboración propia") +
  theme_minimal()
g1
ggsave("imagenes/g1_histograma.png", g1, width = 9, height = 6, dpi = 300)

# G2: cantidad de registros por tipo de combustible
g2 <- d %>% count(producto_grupo) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(y = reorder(producto_grupo, n), x = n)) +
  geom_col(fill = "#E8CC17") +
  geom_text(aes(label = paste0(percent(prop, accuracy = 0.1), " (", n, ")")),
            hjust = 1.05, size = 3.5) +
  labs(title = "Registros de precios por tipo de combustible",
       y = NULL, x = "Cantidad de registros",
       caption = "Fuente: OSINERGMIN. Elaboración propia") +
  theme_minimal()
g2
ggsave("imagenes/g2_barras_producto.png", g2, width = 8, height = 5, dpi = 300)

# 4) ANÁLISIS BIVARIADO -------------------------------------------
# G3: precio máximo según tipo de combustible
g3 <- ggplot(d, aes(x = reorder(producto_grupo, precio_max, median),
                    y = precio_max, fill = producto_grupo)) +
  geom_boxplot(alpha = 0.6, show.legend = FALSE) +
  coord_flip() +
  labs(title = "Precio máximo declarado según tipo de combustible",
       x = NULL, y = "S/ por galón",
       caption = "Fuente: OSINERGMIN. Elaboración propia") +
  theme_minimal()
g3
ggsave("imagenes/g3_boxplot_producto.png", g3, width = 8, height = 5, dpi = 300)

# G4: precio mínimo vs máximo (puntos sobre la línea roja = sin brecha)
g4 <- ggplot(d, aes(x = precio_min, y = precio_max, col = producto_grupo)) +
  geom_point(alpha = 0.5) +
  geom_abline(slope = 1, intercept = 0, col = "red", linetype = "dashed") +
  labs(title = "Precio mínimo vs. precio máximo declarado",
       subtitle = "Los puntos alejados de la línea roja tienen mayor dispersión",
       x = "Precio mínimo (S/ por galón)", y = "Precio máximo (S/ por galón)",
       col = "Combustible", caption = "Fuente: OSINERGMIN. Elaboración propia") +
  theme_minimal()
g4
ggsave("imagenes/g4_dispersion.png", g4, width = 8, height = 5, dpi = 300)

# 5) PRIORIZACIÓN DEL SEGMENTO ------------------------------------
tabla_seg <- d %>%
  group_by(producto_grupo) %>%
  summarise(Registros = n(),
            Empresas = n_distinct(ruc),
            Precio_max_prom = mean(precio_max),
            Brecha_prom = mean(brecha),
            .groups = "drop") %>%
  mutate(Participacion = Registros / sum(Registros)) %>%
  arrange(desc(Registros))
print(tabla_seg)

segmento_prior <- tabla_seg$producto_grupo[1]
cat("Segmento priorizado:", segmento_prior,
    "| participación:", percent(tabla_seg$Participacion[1], accuracy = 0.1), "\n")

# G5: participación de cada combustible (el priorizado en rojo)
g5 <- ggplot(tabla_seg, aes(y = reorder(producto_grupo, Registros), x = Participacion,
                            fill = if_else(producto_grupo == segmento_prior,
                                           "#EC5A41", "#BCE4D8"))) +
  geom_col() + scale_fill_identity() +
  geom_text(aes(label = percent(Participacion, accuracy = 0.1)), hjust = -0.1) +
  scale_x_continuous(labels = percent, expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Segmento priorizado: combustible con mayor peso",
       y = NULL, x = "Participación en los registros",
       caption = "Fuente: OSINERGMIN. Elaboración propia") +
  theme_minimal()
g5
ggsave("imagenes/g5_priorizacion.png", g5, width = 8, height = 5, dpi = 300)

# 6) ANÁLISIS FINAL DEL SEGMENTO ----------------------------------
dp <- d %>% filter(producto_grupo == segmento_prior)

# G6: precio máximo promedio por departamento (mínimo 10 registros)
g6 <- dp %>%
  group_by(departamento) %>%
  summarise(n = n(), precio_prom = mean(precio_max), .groups = "drop") %>%
  filter(n >= 10) %>%
  ggplot(aes(y = reorder(departamento, precio_prom), x = precio_prom)) +
  geom_col(fill = "#49A4B9") +
  geom_text(aes(label = paste0("S/ ", round(precio_prom, 2), " (n=", n, ")")),
            hjust = 1.05, size = 3.2, col = "white") +
  labs(title = paste("Precio máximo promedio por departamento -", segmento_prior),
       subtitle = "Solo departamentos con al menos 10 registros",
       y = NULL, x = "S/ por galón",
       caption = "Fuente: OSINERGMIN. Elaboración propia") +
  theme_minimal()
g6
ggsave("imagenes/g6_departamentos.png", g6, width = 9, height = 5, dpi = 300)

# G7: ¿se paga más fuera de Lima y Callao?
g7 <- ggplot(dp, aes(x = region, y = precio_max, fill = region)) +
  geom_boxplot(alpha = 0.6, show.legend = FALSE) +
  geom_jitter(alpha = 0.2, width = 0.15) +
  labs(title = paste("Precio máximo de", segmento_prior, "según región"),
       x = NULL, y = "S/ por galón",
       caption = "Fuente: OSINERGMIN. Elaboración propia") +
  theme_minimal()
g7
ggsave("imagenes/g7_region.png", g7, width = 8, height = 5, dpi = 300)

# Estadísticos del análisis final
dp %>% group_by(region) %>%
  summarise(n = n(), Promedio = mean(precio_max), Mediana = median(precio_max),
            Sd = sd(precio_max), Brecha_prom = mean(brecha), .groups = "drop")

cor.test(dp$precio_min, dp$precio_max)       # relación entre mínimo y máximo
wilcox.test(precio_max ~ region, data = dp)  # ¿difieren Lima/Callao y el resto?