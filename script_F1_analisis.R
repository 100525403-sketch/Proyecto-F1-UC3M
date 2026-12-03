# 1. Instalación y carga de librerías
# install.packages(c("tidyverse", "corrplot", "FactoMineR", "factoextra", "car"))
library(tidyverse)
library(corrplot)
library(FactoMineR)
library(factoextra)
library(car)

# 2. Carga de los archivos CSV indicando la codificación de nulos ("\N")
races        <- read_csv("races.csv",        na = c("", "NA", "\\N"))
results      <- read_csv("results.csv",      na = c("", "NA", "\\N"))
drivers      <- read_csv("drivers.csv",      na = c("", "NA", "\\N"))
constructors <- read_csv("constructors.csv", na = c("", "NA", "\\N"))
status       <- read_csv("status.csv",       na = c("", "NA", "\\N"))
circuits     <- read_csv("circuits.csv",     na = c("", "NA", "\\N"))

# Comprobación de tamaño total y rango de años
cat("Carreras:", nrow(races), "| Resultados:", nrow(results),
    "| Pilotos:", nrow(drivers), "| Escuderías:", nrow(constructors),
    "| Estados:", nrow(status), "| Circuitos:", nrow(circuits), "\n")
cat("Rango de años:", min(races$year), "-", max(races$year), "\n")

# 3. Preparación y unión de las 6 tablas
races_clean        <- races        %>% select(raceId, year, round, circuitId, name_race = name, date)
circuits_clean     <- circuits     %>% select(circuitId, circuito = name, pais_circuito = country, altitud = alt)
drivers_clean      <- drivers      %>% select(driverId, driverRef, forename, surname, dob, nacionalidad_piloto = nationality)
constructors_clean <- constructors %>% select(constructorId, escuderia = name, nac_escuderia = nationality)
status_clean       <- status       %>% select(statusId, status)

df_f1 <- results %>%
  select(resultId, raceId, driverId, constructorId, grid, position,
         positionOrder, points, laps, fastestLapSpeed, statusId) %>%
  left_join(races_clean,        by = "raceId") %>%
  left_join(circuits_clean,     by = "circuitId") %>%
  left_join(drivers_clean,      by = "driverId") %>%
  left_join(constructors_clean, by = "constructorId") %>%
  left_join(status_clean,       by = "statusId") %>%
  mutate(
    date = as.Date(date),
    dob  = as.Date(dob),
    fastestLapSpeed = as.numeric(fastestLapSpeed),
    piloto = paste(forename, surname)
  )

# Experiencia acumulada por piloto (histórico completo)
df_f1 <- df_f1 %>%
  arrange(driverId, date) %>%
  group_by(driverId) %>%
  mutate(experiencia = row_number() - 1) %>%
  ungroup()

# 4. Comprobación inicial
glimpse(df_f1)

# 5. Análisis de Calidad de Datos (histórico completo)
sum(is.na(df_f1))
colSums(is.na(df_f1))
sum(duplicated(df_f1))

# 6. Filtrado era moderna (2000-2024), corrección pit lane y nuevas variables
df_f1_modern <- df_f1 %>%
  filter(year >= 2000) %>%
  group_by(raceId) %>%
  mutate(
    salida_pitlane = if_else(grid == 0, 1, 0),
    grid_clean     = if_else(grid == 0, max(grid, na.rm = TRUE) + 1, grid)
  ) %>%
  ungroup() %>%
  group_by(raceId, constructorId) %>%
  mutate(
    n_coches       = n(),
    grid_companero = if_else(n_coches > 1,
                             (sum(grid_clean) - grid_clean) / (n_coches - 1),
                             NA_real_)
  ) %>%
  ungroup() %>%
  mutate(
    edad_piloto        = as.numeric(difftime(date, dob, units = "days")) / 365.25,
    posiciones_ganadas = grid_clean - positionOrder,
    termino_carrera    = if_else(status == "Finished" | str_detect(status, "^\\+\\d+ Lap"), 1, 0),
    categoria_estado   = case_when(
      termino_carrera == 1 ~ "Finalizó",
      str_detect(status, "Accident|Collision|Spun off|Damage|Debris|Puncture") ~ "Accidente/Incidente",
      TRUE ~ "Fallo mecánico/Otro"
    )
  )

# Auditoría de la muestra moderna
cat("--- RESUMEN MUESTRA MODERNA (2000-2024) ---\n")
cat("Filas:", nrow(df_f1_modern), "| Columnas:", ncol(df_f1_modern), "\n")
cat("Carreras:", n_distinct(df_f1_modern$raceId),
    "| Pilotos:", n_distinct(df_f1_modern$driverId),
    "| Escuderías:", n_distinct(df_f1_modern$constructorId),
    "| Circuitos:", n_distinct(df_f1_modern$circuitId), "\n")
cat("Duplicados:", sum(duplicated(df_f1_modern)),
    "| Salidas pit lane corregidas:", sum(df_f1_modern$salida_pitlane), "\n")
print(colSums(is.na(df_f1_modern %>% select(grid_clean, position, positionOrder, points,
                                            edad_piloto, experiencia, grid_companero,
                                            fastestLapSpeed, altitud))))


# 7. ANÁLISIS UNIVARIANTE (FASE 1)

# A) Variable cualitativa: Nacionalidad de los pilotos
top_nacionalidades <- df_f1_modern %>%
  distinct(driverId, .keep_all = TRUE) %>%
  count(nacionalidad_piloto, sort = TRUE) %>%
  head(10)

print(top_nacionalidades)

# Gráfico 1: Barras de nacionalidades
ggplot(top_nacionalidades, aes(x = reorder(nacionalidad_piloto, n), y = n)) +
  geom_col(fill = "#1F77B4", width = 0.7) +
  coord_flip() +
  labs(
    title = "Top 10 Nacionalidades de Pilotos en la F1 (2000-2024)",
    subtitle = "Número de pilotos únicos por país de origen",
    x = "Nacionalidad",
    y = "Cantidad de Pilotos"
  ) +
  theme_minimal()

# B) Variable cuantitativa: Posición de salida corregida (grid_clean)
resumen_grid <- df_f1_modern %>%
  summarise(
    Media = mean(grid_clean, na.rm = TRUE),
    Desviacion_Tipica = sd(grid_clean, na.rm = TRUE),
    Mediana = median(grid_clean, na.rm = TRUE),
    IQR = IQR(grid_clean, na.rm = TRUE),
    Minimo = min(grid_clean, na.rm = TRUE),
    Maximo = max(grid_clean, na.rm = TRUE)
  )

print(resumen_grid)

# Gráfico 2: Histograma de posición de salida corregida
ggplot(df_f1_modern, aes(x = grid_clean)) +
  geom_histogram(binwidth = 1, fill = "#E31A1C", color = "white", alpha = 0.8) +
  scale_x_continuous(breaks = seq(1, 25, by = 2)) +
  labs(
    title = "Distribución de las Posiciones de Salida en Parrilla (Corregida)",
    subtitle = "Frecuencia de posiciones de salida incluyendo salidas desde pit lane (2000-2024)",
    x = "Posición de Salida Efectiva (grid_clean)",
    y = "Frecuencia (Nº de participaciones)"
  ) +
  theme_minimal()


# 8. ANÁLISIS BIVARIANTE (FASE 1)

# A) Correlación entre Posición de Salida (grid_clean) y Posición Final
cor_pearson  <- cor(df_f1_modern$grid_clean, df_f1_modern$positionOrder, use = "complete.obs", method = "pearson")
cor_spearman <- cor(df_f1_modern$grid_clean, df_f1_modern$positionOrder, use = "complete.obs", method = "spearman")

cat("Correlación de Pearson:", round(cor_pearson, 3), "\n")
cat("Correlación de Spearman:", round(cor_spearman, 3), "\n")

# Gráfico 3: Dispersión con jitter y tendencia lineal
ggplot(df_f1_modern, aes(x = grid_clean, y = positionOrder)) +
  geom_jitter(alpha = 0.25, color = "#1F77B4", width = 0.3, height = 0.3) +
  geom_smooth(method = "lm", color = "#E31A1C", se = TRUE, linewidth = 1.2) +
  scale_x_continuous(breaks = seq(1, 25, by = 2)) +
  scale_y_continuous(breaks = seq(1, 25, by = 2)) +
  labs(
    title = "Relación entre Posición de Salida y Posición Final",
    subtitle = "Fórmula 1 (2000-2024) con posición de salida corregida y tendencia lineal",
    x = "Posición de Salida Efectiva (grid_clean)",
    y = "Posición Final de Carrera (positionOrder)"
  ) +
  theme_minimal()

# B) Análisis de la Pole Position
df_pole <- df_f1_modern %>%
  filter(grid_clean == 1) %>%
  mutate(resultado_pole = if_else(positionOrder == 1, "Victoria", "No Victoria"))

tabla_pole <- table(df_pole$resultado_pole)
prop_pole  <- prop.table(tabla_pole) * 100

print(tabla_pole)
print(prop_pole)

# Gráfico 4: Porcentaje de victorias desde la Pole Position
df_prop_pole <- as.data.frame(prop_pole)

ggplot(df_prop_pole, aes(x = Var1, y = Freq, fill = Var1)) +
  geom_col(width = 0.5, show.legend = FALSE) +
  geom_text(aes(label = paste0(round(Freq, 1), "%")), vjust = -0.5, fontface = "bold", size = 5) +
  scale_fill_manual(values = c("Victoria" = "#2CA02C", "No Victoria" = "#D62728")) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(
    title = "Efectividad de la Pole Position (2000-2024)",
    subtitle = "Porcentaje de victorias de los pilotos que salen desde la 1ª posición",
    x = "Resultado en Carrera",
    y = "Porcentaje (%)"
  ) +
  theme_minimal()

# 7B. AMPLIACIÓN ANÁLISIS UNIVARIANTE (FASE 2)

# Tabla resumen de variables cuantitativas principales
resumen_numericas <- df_f1_modern %>%
  select(grid_clean, positionOrder, points, edad_piloto, experiencia, fastestLapSpeed) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Valor") %>%
  group_by(Variable) %>%
  summarise(
    Media   = round(mean(Valor, na.rm = TRUE), 2),
    DT      = round(sd(Valor, na.rm = TRUE), 2),
    Mediana = round(median(Valor, na.rm = TRUE), 2),
    IQR     = round(IQR(Valor, na.rm = TRUE), 2),
    Minimo  = round(min(Valor, na.rm = TRUE), 2),
    Maximo  = round(max(Valor, na.rm = TRUE), 2)
  )

print(resumen_numericas)

# Gráfico 5: Distribución de la edad de los pilotos
media_edad <- mean(df_f1_modern$edad_piloto, na.rm = TRUE)

ggplot(df_f1_modern, aes(x = edad_piloto)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 1,
                 fill = "#1F77B4", color = "white", alpha = 0.75) +
  geom_density(color = "#E31A1C", linewidth = 1) +
  geom_vline(xintercept = media_edad, linetype = "dashed", color = "black", linewidth = 0.9) +
  labs(
    title = "Distribución de la Edad de los Pilotos en Carrera (2000-2024)",
    subtitle = paste0("Línea discontinua: edad media (", round(media_edad, 1), " años)"),
    x = "Edad del Piloto (años)",
    y = "Densidad"
  ) +
  theme_minimal()

# Tabla de frecuencias del estado final de carrera
resumen_estado <- df_f1_modern %>%
  count(categoria_estado, sort = TRUE) %>%
  mutate(Porcentaje = round(n / sum(n) * 100, 2))

print(resumen_estado)

# Gráfico 6: Estado de finalización de carrera
ggplot(resumen_estado, aes(x = reorder(categoria_estado, -Porcentaje), y = Porcentaje, fill = categoria_estado)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(aes(label = paste0(Porcentaje, "%")), vjust = -0.5, fontface = "bold", size = 4.5) +
  scale_fill_manual(values = c("Finalizó" = "#2CA02C",
                               "Fallo mecánico/Otro" = "#FF7F0E",
                               "Accidente/Incidente" = "#D62728")) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(
    title = "Distribución del Estado Final en Carrera (2000-2024)",
    subtitle = "Porcentaje de participaciones según finalización o causa de abandono",
    x = "Categoría de Estado",
    y = "Porcentaje (%)"
  ) +
  theme_minimal()


# 8B. AMPLIACIÓN ANÁLISIS BIVARIANTE (FASE 2)

# Top 8 escuderías con más participaciones
top_escuderias <- df_f1_modern %>%
  count(escuderia, sort = TRUE) %>%
  head(8) %>%
  pull(escuderia)

df_top_esc <- df_f1_modern %>%
  filter(escuderia %in% top_escuderias)

# Resumen de posición final por escudería
resumen_escuderias <- df_top_esc %>%
  group_by(escuderia) %>%
  summarise(
    Participaciones = n(),
    Media_Pos       = round(mean(positionOrder), 2),
    Mediana_Pos     = median(positionOrder),
    IQR_Pos         = IQR(positionOrder)
  ) %>%
  arrange(Mediana_Pos, Media_Pos)

print(resumen_escuderias)

# Gráfico 7: Boxplot de posición final por escudería
ggplot(df_top_esc, aes(x = reorder(escuderia, positionOrder, FUN = median), y = positionOrder, fill = escuderia)) +
  geom_boxplot(alpha = 0.75, show.legend = FALSE, outlier.alpha = 0.4) +
  coord_flip() +
  scale_y_reverse(breaks = seq(1, 24, by = 2)) +
  labs(
    title = "Distribución de la Posición Final en las 8 Escuderías Más Frecuentes",
    subtitle = "Ordenadas de mejor a peor mediana (eje horizontal invertido: derecha = mejores posiciones)",
    x = "Escudería",
    y = "Posición Final de Carrera (positionOrder)"
  ) +
  theme_minimal()

# Matriz de correlaciones entre variables numéricas clave
vars_cor <- df_f1_modern %>%
  select(
    Pos_Final   = positionOrder,
    Salida      = grid_clean,
    Salida_Comp = grid_companero,
    Puntos      = points,
    Edad        = edad_piloto,
    Experiencia = experiencia,
    Vel_Rapida  = fastestLapSpeed
  )

mat_cor <- cor(vars_cor, use = "pairwise.complete.obs")
print(round(mat_cor, 2))

# Gráfico 8: Matriz de correlaciones visual (corrplot)
corrplot.mixed(mat_cor, lower = "number", upper = "circle",
               tl.col = "black", tl.cex = 0.85, number.cex = 0.75,
               mar = c(0, 0, 2, 0),
               title = "Matriz de Correlaciones de Variables Cuantitativas (2000-2024)")

# 9. MODELO DE REGRESIÓN LINEAL MULTIVARIANTE (FASE 2)

# Base limpia para regresión (sin los 5 NAs de grid_companero)
df_reg <- df_f1_modern %>%
  select(positionOrder, grid_clean, grid_companero, edad_piloto,
         experiencia, salida_pitlane, altitud, categoria_estado) %>%
  drop_na() %>%
  mutate(categoria_estado = factor(categoria_estado,
                                   levels = c("Finalizó", "Accidente/Incidente", "Fallo mecánico/Otro")))

cat("Observaciones en regresión:", nrow(df_reg), "\n")

# Modelo 1: Regresión lineal simple (referencia)
mod1_simple <- lm(positionOrder ~ grid_clean, data = df_reg)
summary(mod1_simple)

# Modelo 2: Regresión multivariante completa
mod2_multi <- lm(positionOrder ~ grid_clean + grid_companero + experiencia +
                   edad_piloto + salida_pitlane + altitud + categoria_estado,
                 data = df_reg)
summary(mod2_multi)

# Multicolinealidad (VIF) y comparación ANOVA
print(vif(mod2_multi))
print(anova(mod1_simple, mod2_multi))

# Intervalos de confianza al 95% de los coeficientes
print(round(confint(mod2_multi), 4))

# Tabla ANOVA del modelo multivariante
print(anova(mod2_multi))

# Gráfico 9: Diagnóstico de residuos (linealidad, normalidad, homocedasticidad)
par(mfrow = c(2, 2))
plot(mod2_multi, which = 1:4, pch = 16, cex = 0.4, col = rgb(0.12, 0.47, 0.71, 0.25))
par(mfrow = c(1, 1))

# Gráfico 10: Valores reales vs valores predichos por el modelo
df_reg$predicho <- predict(mod2_multi)

ggplot(df_reg, aes(x = predicho, y = positionOrder, color = categoria_estado)) +
  geom_jitter(alpha = 0.25, width = 0.2, height = 0.2) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black", linewidth = 1) +
  scale_color_manual(values = c("Finalizó" = "#2CA02C",
                                "Fallo mecánico/Otro" = "#FF7F0E",
                                "Accidente/Incidente" = "#D62728")) +
  labs(
    title = "Ajuste del Modelo de Regresión Multivariante",
    subtitle = "Posición final real frente a posición predicha según estado de finalización",
    x = "Posición Final Predicha",
    y = "Posición Final Real (positionOrder)",
    color = "Estado final"
  ) +
  theme_minimal()

# Ejemplo de estimación media y predicción individual (IC 95%)
nuevo_piloto <- data.frame(
  grid_clean       = c(3, 12, 3),
  grid_companero   = c(4, 13, 4),
  experiencia      = c(150, 40, 150),
  edad_piloto      = c(28, 23, 28),
  salida_pitlane   = c(0, 0, 0),
  altitud          = c(100, 100, 100),
  categoria_estado = factor(c("Finalizó", "Finalizó", "Fallo mecánico/Otro"),
                            levels = c("Finalizó", "Accidente/Incidente", "Fallo mecánico/Otro"))
)

print(round(predict(mod2_multi, newdata = nuevo_piloto, interval = "confidence"), 2))
print(round(predict(mod2_multi, newdata = nuevo_piloto, interval = "prediction"), 2))

# 10. ANÁLISIS DE COMPONENTES PRINCIPALES - ACP (FASE 2)

# Construcción de la matriz agregada por piloto (>= 25 carreras en 2000-2024)
df_pilotos <- df_f1_modern %>%
  group_by(driverId, piloto) %>%
  summarise(
    Carreras    = n(),
    Pos_Salida  = mean(grid_clean, na.rm = TRUE),
    Pos_Final   = mean(positionOrder, na.rm = TRUE),
    Tasa_Podios = mean(positionOrder <= 3, na.rm = TRUE) * 100,
    Tasa_Puntos = mean(points > 0, na.rm = TRUE) * 100,
    Pos_Ganadas = mean(posiciones_ganadas, na.rm = TRUE),
    Tasa_Fin    = mean(termino_carrera, na.rm = TRUE) * 100,
    .groups = "drop"
  ) %>%
  filter(Carreras >= 25)

cat("Número de pilotos incluidos en el ACP (>= 25 GPs):", nrow(df_pilotos), "\n")

# Matriz numérica con nombres de piloto como etiquetas de fila
mat_pilotos <- df_pilotos %>%
  select(-driverId) %>%
  column_to_rownames("piloto")

# Correlaciones previas entre indicadores de piloto
print(round(cor(mat_pilotos), 2))

# Cálculo del ACP con estandarización (scale = TRUE)
pca_pilotos <- prcomp(mat_pilotos, scale. = TRUE)
summary(pca_pilotos)
print(round(pca_pilotos$rotation, 3))

# Autovalores y varianza explicada
eig_val <- get_eigenvalue(pca_pilotos)
print(round(eig_val, 2))

# Gráfico 11: Scree plot (varianza explicada por componente)
fviz_eig(pca_pilotos, addlabels = TRUE, ylim = c(0, 75),
         barfill = "#1F77B4", barcolor = "#1F77B4",
         main = "Gráfico de Sedimentación (Scree Plot) - ACP Pilotos F1",
         xlab = "Componentes Principales", ylab = "Porcentaje de Varianza Explicada (%)")

# Gráfico 12: Círculo de correlaciones coloreado por calidad de representación (cos2)
fviz_pca_var(pca_pilotos, col.var = "cos2",
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE,
             title = "Círculo de Correlaciones de Variables - ACP Pilotos F1")

# Gráfico 13: Calidad de representación (cos2) de cada variable por dimensión
var_pca <- get_pca_var(pca_pilotos)
corrplot(var_pca$cos2, is.corr = FALSE, tl.col = "black",
         mar = c(0, 0, 2, 0),
         title = "Calidad de Representación (cos2) por Componente Principal")

# Gráfico 14: Proyección de pilotos sobre PC1 y PC2
df_ind <- as.data.frame(pca_pilotos$x) %>%
  rownames_to_column("Piloto") %>%
  mutate(
    cos2 = rowSums(get_pca_ind(pca_pilotos)$cos2[, 1:2]),
    destacar = abs(PC1) > 2.6 | abs(PC2) > 1.4 |
      Piloto %in% c("Fernando Alonso", "Carlos Sainz", "Charles Leclerc",
                    "Lando Norris", "Sergio Pérez", "Kimi Räikkönen")
  )

ggplot(df_ind, aes(x = PC1, y = PC2, color = cos2)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_point(size = 2.5, alpha = 0.85) +
  ggrepel::geom_text_repel(data = filter(df_ind, destacar), aes(label = Piloto),
                           size = 3, max.overlaps = 30, show.legend = FALSE) +
  scale_color_gradientn(colors = c("#00AFBB", "#E7B800", "#FC4E07")) +
  labs(
    title = "Mapa de Pilotos en el Plano Principal (PC1 vs PC2)",
    subtitle = "Proyección de los 84 pilotos (etiquetados los perfiles más representativos y extremos)",
    x = "Dim1 (70,0%)",
    y = "Dim2 (13,9%)",
    color = "cos2"
  ) +
  theme_minimal()

# Top 5 y Bottom 5 pilotos según su puntuación en PC1 y PC2
scores_pca <- as.data.frame(pca_pilotos$x) %>%
  rownames_to_column("Piloto")

cat("\n--- EXTREMOS EN PC1 ---\n")
print(scores_pca %>% arrange(desc(PC1)) %>% select(Piloto, PC1, PC2) %>% head(5))
print(scores_pca %>% arrange(PC1) %>% select(Piloto, PC1, PC2) %>% head(5))

cat("\n--- EXTREMOS EN PC2 ---\n")
print(scores_pca %>% arrange(desc(PC2)) %>% select(Piloto, PC1, PC2) %>% head(5))
print(scores_pca %>% arrange(PC2) %>% select(Piloto, PC1, PC2) %>% head(5))


# 11. ANÁLISIS CLÚSTER: JERÁRQUICO Y K-MEANS (FASE 2)

# Estandarización de la matriz de pilotos
mat_scaled <- scale(mat_pilotos)

# Gráfico 15: Método del Codo (WSS) para elegir k
fviz_nbclust(mat_scaled, kmeans, method = "wss", k.max = 8) +
  labs(
    title = "Selección del Número de Clústeres - Método del Codo",
    x = "Número de clústeres (k)",
    y = "Suma de cuadrados intra-clúster total (WSS)"
  )

# Gráfico 16: Índice de Silueta media para elegir k
fviz_nbclust(mat_scaled, kmeans, method = "silhouette", k.max = 8) +
  labs(
    title = "Selección del Número de Clústeres - Índice de Silueta",
    x = "Número de clústeres (k)",
    y = "Anchura media de silueta"
  )

# Selección del número de clústeres (ajustable tras revisar codo y silueta)
k_opt <- 4

# A) Clúster Jerárquico Aglomerativo (distancia euclídea y método Ward)
dist_pilotos <- dist(mat_scaled, method = "euclidean")
hc_ward      <- hclust(dist_pilotos, method = "ward.D2")
grupos_hc    <- cutree(hc_ward, k = k_opt)

# Gráfico 17: Dendrograma coloreado por clústeres
fviz_dend(hc_ward, k = k_opt, show_labels = FALSE,
          rect = TRUE, rect_border = "grey40", rect_fill = TRUE,
          main = paste0("Dendrograma Jerárquico de Pilotos (Método Ward, k = ", k_opt, ")"),
          xlab = "Pilotos (n = 84)", ylab = "Distancia (Altura)")
# B) Clúster No Jerárquico: Algoritmo K-Means
set.seed(123)
km_pilotos <- kmeans(mat_scaled, centers = k_opt, nstart = 25)

# Métricas de calidad de la partición (descomposición T = W + B)
var_explicada_km <- round(km_pilotos$betweenss / km_pilotos$totss * 100, 2)
cat("Tamaño de los clústeres K-Means:", km_pilotos$size, "\n")
cat("Varianza explicada entre clústeres (B/T):", var_explicada_km, "%\n")

# Comparación entre Clúster Jerárquico y K-Means
cat("\n--- TABLA DE COINCIDENCIA: JERÁRQUICO (filas) vs K-MEANS (columnas) ---\n")
print(table(Jerarquico = grupos_hc, KMeans = km_pilotos$cluster))

# Gráfico 18: Proyección de clústeres K-Means sobre el plano del ACP
df_clust_plot <- as.data.frame(pca_pilotos$x[, 1:2]) %>%
  rownames_to_column("Piloto") %>%
  mutate(
    Cluster = factor(km_pilotos$cluster,
                     levels = c(1, 3, 4, 2),
                     labels = c("1: Élite", "3: Zona media",
                                "4: Trasera fiable", "2: Trasera baja fiab.")),
    etiquetar = Piloto %in% c(
      "Lewis Hamilton", "Max Verstappen", "Fernando Alonso", "Michael Schumacher",
      "Sebastian Vettel", "Mika Häkkinen", "Carlos Sainz",
      "Nico Hülkenberg", "Jarno Trulli", "Romain Grosjean", "Esteban Ocon", "George Russell",
      "Max Chilton", "Tiago Monteiro", "Marcus Ericsson", "Guanyu Zhou", "Nicholas Latifi",
      "Pastor Maldonado", "Adrian Sutil", "Pedro de la Rosa", "Enrique Bernoldi", "Olivier Panis"
    )
  )

hulls <- df_clust_plot %>%
  group_by(Cluster) %>%
  slice(chull(PC1, PC2))

ggplot(df_clust_plot, aes(x = PC1, y = PC2, color = Cluster, fill = Cluster)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
  geom_polygon(data = hulls, alpha = 0.15, linewidth = 0.6) +
  geom_point(size = 2.4, alpha = 0.85) +
  ggrepel::geom_text_repel(data = filter(df_clust_plot, etiquetar), aes(label = Piloto),
                           size = 3, max.overlaps = 30, show.legend = FALSE) +
  labs(
    title = "Segmentación K-Means de Pilotos sobre el Plano ACP (k = 4)",
    subtitle = "Proyección de los 84 pilotos con perfiles representativos etiquetados",
    x = "Dim1 (70,0%)",
    y = "Dim2 (13,9%)",
    color = "Clúster",
    fill  = "Clúster"
  ) +
  theme_minimal()

# Perfil medio real (en escala original) de cada clúster K-Means
df_clusters <- df_pilotos %>%
  mutate(Cluster = factor(km_pilotos$cluster))

perfil_clusters <- df_clusters %>%
  group_by(Cluster) %>%
  summarise(
    N_Pilotos   = n(),
    Carreras    = round(mean(Carreras), 1),
    Pos_Salida  = round(mean(Pos_Salida), 2),
    Pos_Final   = round(mean(Pos_Final), 2),
    Tasa_Podios = round(mean(Tasa_Podios), 1),
    Tasa_Puntos = round(mean(Tasa_Puntos), 1),
    Pos_Ganadas = round(mean(Pos_Ganadas), 2),
    Tasa_Fin    = round(mean(Tasa_Fin), 1)
  )

print(perfil_clusters)

# Ejemplos de pilotos más representativos por clúster (ordenados por carreras)
cat("\n--- PILOTOS REPRESENTATIVOS POR CLÚSTER ---\n")
for (cl in levels(df_clusters$Cluster)) {
  ejemplos <- df_clusters %>%
    filter(Cluster == cl) %>%
    arrange(desc(Carreras)) %>%
    head(6) %>%
    pull(piloto)
  cat("Clúster", cl, ":", paste(ejemplos, collapse = ", "), "\n")
}
