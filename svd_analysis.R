# Título: Análisis de Componentes Principales (PCA) mediante Descomposición en Valores Singulares (SVD)
# Autor: Jules
# Fecha: 29-11-2025
# Descripción: Este script realiza un análisis SVD en el conjunto de datos de Bergen Bike Sharing
# para extraer componentes principales y visualizar los resultados.

# --- 1. CONFIGURACIÓN INICIAL ---

# Instalar y cargar las librerías necesarias.
# Si no las tienes, descomenta y ejecuta las siguientes líneas:
# install.packages("dplyr")
# install.packages("ggplot2")
# install.packages("tidyr")

library(dplyr)
library(ggplot2)
library(tidyr)

# --- 2. CARGA DE DATOS ---

# **INSTRUCCIÓN IMPORTANTE:**
# Asegúrate de que el archivo 'bergen_sampled.csv' se encuentre en tu directorio de trabajo.
# Puedes comprobar tu directorio de trabajo con getwd() y cambiarlo con setwd().

cat("Cargando el conjunto de datos 'bergen_sampled.csv'...\n")
# Usamos un bloque tryCatch para manejar el error si el archivo no se encuentra.
bergen_data <- tryCatch({
  read.csv("bergen_sampled.csv")
}, error = function(e) {
  message("Error al cargar 'bergen_sampled.csv'. Asegúrate de que el archivo está en el directorio correcto.")
  message("A continuación se crearán datos de ejemplo para poder ejecutar el script.")
  # Si el archivo no se encuentra, creamos un dataframe de ejemplo para demostración.
  data.frame(
    start_time = seq(as.POSIXct("2023-01-01"), by = "hour", length.out = 100),
    end_time = seq(as.POSIXct("2023-01-01"), by = "hour", length.out = 100) + 3600,
    start_station_name = sample(c("A", "B", "C"), 100, replace = TRUE),
    duration_sec = rnorm(100, 900, 300),
    start_station_latitude = rnorm(100, 60.39, 0.01),
    start_station_longitude = rnorm(100, 5.32, 0.01),
    end_station_latitude = rnorm(100, 60.39, 0.01),
    end_station_longitude = rnorm(100, 5.32, 0.01)
  )
})

cat("Dimensiones del dataset cargado:", dim(bergen_data), "\n")
cat("Primeras filas del dataset:\n")
print(head(bergen_data))


# --- 3. PREPROCESAMIENTO ---

# El usuario indicó que ya ha realizado la limpieza (valores nulos, ceros).
# A continuación, se muestra un ejemplo del proceso completo por si fuera necesario.

# 3.1. Selección de variables numéricas para SVD
# SVD/PCA solo funciona con datos numéricos.
cat("\nSeleccionando columnas numéricas para el análisis...\n")
numeric_data <- bergen_data %>%
  select_if(is.numeric) %>%
  # SVD no puede manejar valores NA/NaN/Inf. Aseguramos que no haya.
  na.omit()

cat("Columnas numéricas seleccionadas:", colnames(numeric_data), "\n")

# 3.2. Normalización Min-Max
# El usuario indicó que ya normalizó los datos. Aquí está la función para hacerlo.
# La normalización es crucial para que las variables con escalas más grandes no dominen el análisis.
cat("Aplicando normalización Min-Max...\n")
minmax_normalize <- function(x) {
  return((x - min(x)) / (max(x) - min(x)))
}

normalized_data <- as.data.frame(lapply(numeric_data, minmax_normalize))

# Verificamos que la normalización se ha aplicado correctamente (todos los valores entre 0 y 1)
summary(normalized_data)


# --- 4. APLICACIÓN DE SVD ---

# SVD descompone la matriz de datos A en tres matrices: U, D, y V.
# A = U * D * V^T
# donde V contiene los componentes principales.
cat("\nRealizando la Descomposición en Valores Singulares (SVD)...\n")
svd_results <- svd(normalized_data)

# U: Matriz de vectores singulares izquierdos
# D: Vector de valores singulares (la diagonal de la matriz D)
# V: Matriz de vectores singulares derechos (¡estos son nuestros Componentes Principales!)
U <- svd_results$u
D <- svd_results$d
V <- svd_results$v

cat("Dimensiones de U:", dim(U), "\n")
cat("Longitud de D (valores singulares):", length(D), "\n")
cat("Dimensiones de V:", dim(V), "\n")


# --- 5. ANÁLISIS DE REPRESENTACIÓN (PCA a través de SVD) ---

# 5.1. Varianza explicada
# La varianza explicada por cada componente principal es proporcional al cuadrado de su valor singular.
cat("\nCalculando la varianza explicada por cada componente...\n")
variance_explained <- (D^2) / sum(D^2)
cumulative_variance <- cumsum(variance_explained)

# Creamos un dataframe para visualizar la varianza
variance_df <- data.frame(
  Component = 1:length(D),
  VarianceExplained = variance_explained,
  CumulativeVariance = cumulative_variance
)

cat("Varianza explicada por cada componente:\n")
print(variance_df)

# 5.2. Proyección de los datos (Principal Components Scores)
# Para obtener las coordenadas de nuestros datos en el nuevo espacio de componentes principales,
# multiplicamos la matriz original normalizada por V.
# Esto es equivalente a Z = A * V
projected_data <- as.matrix(normalized_data) %*% V

# Le ponemos nombres a las columnas para mayor claridad
colnames(projected_data) <- paste0("PC", 1:ncol(projected_data))
projected_data <- as.data.frame(projected_data)

cat("\nPrimeras filas de los datos proyectados en los componentes principales:\n")
print(head(projected_data))


# --- 6. VISUALIZACIÓN DE RESULTADOS ---

# 6.1. Gráfico de Sedimentación (Scree Plot)
# Este gráfico nos ayuda a decidir cuántos componentes principales retener.
cat("\nGenerando el gráfico de sedimentación (Scree Plot)...\n")
scree_plot <- ggplot(variance_df, aes(x = Component, y = VarianceExplained)) +
  geom_bar(stat = "identity", fill = "steelblue", alpha = 0.8) +
  geom_line(aes(y = CumulativeVariance, group = 1), color = "red", size = 1) +
  geom_point(aes(y = CumulativeVariance), color = "red", size = 2) +
  labs(
    title = "Scree Plot - Varianza Explicada por Componente",
    x = "Componente Principal",
    y = "Proporción de Varianza"
  ) +
  scale_y_continuous(
    name = "Varianza Explicada (Barras)",
    sec.axis = sec_axis(~., name = "Varianza Acumulada (Línea Roja)")
  ) +
  theme_minimal()

# Guardamos el gráfico como una imagen
ggsave("scree_plot.png", scree_plot, width = 8, height = 5)
cat("Gráfico 'scree_plot.png' guardado.\n")


# 6.2. Gráfico de dispersión de los dos primeros Componentes Principales
# Este gráfico nos permite visualizar la estructura de los datos en un espacio de menor dimensión.
cat("Generando el gráfico de dispersión de los dos primeros componentes...\n")
pca_plot <- ggplot(projected_data, aes(x = PC1, y = PC2)) +
  geom_point(alpha = 0.6, color = "darkcyan") +
  labs(
    title = "Visualización de Datos en los Dos Primeros Componentes Principales",
    x = paste0("PC1 (", round(variance_explained[1] * 100, 2), "%)"),
    y = paste0("PC2 (", round(variance_explained[2] * 100, 2), "%)"),
    caption = "Cada punto representa una observación (un viaje en bici) en el dataset."
  ) +
  theme_minimal() +
  coord_fixed(ratio = 1) # Mantiene la misma escala en ambos ejes para una correcta interpretación

# Guardamos el gráfico
ggsave("pca_plot_PC1_vs_PC2.png", pca_plot, width = 7, height = 6)
cat("Gráfico 'pca_plot_PC1_vs_PC2.png' guardado.\n")

cat("\n--- ANÁLISIS COMPLETADO ---\n")
cat("Revisa los archivos 'scree_plot.png' y 'pca_plot_PC1_vs_PC2.png' para ver los resultados.\n")
