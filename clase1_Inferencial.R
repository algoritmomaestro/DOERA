#INFERENCIA ESTADÍSTICA

#Pruebas de hipótesis

# Prueba t
# 1.
# Datos del problema
n <- 100  # Tamaño de la muestra
media_muestral <- 48500  # Promedio de duración en la muestra
desv_estandar <- 3000  # Desviación estándar de la muestra
media_poblacional <- 50000  # Valor propuesto en la hipótesis nula

# Realizar la prueba t de una muestra
prueba_t <- t.test(x = rnorm(n, mean = media_muestral, sd = desv_estandar), 
                   mu = media_poblacional, 
                   alternative = "two.sided", 
                   conf.level = 0.95)

# Mostrar los resultados
print(prueba_t)

# 2.

# Prueba Chi-cuadrado

# Frecuencias observadas (datos de la encuesta)
observados <- c(120, 80)

# Frecuencias esperadas bajo la hipótesis nula (igual preferencia)
esperados <- c(100, 100)

# Realizar la prueba de chi-cuadrado
prueba_chi <- chisq.test(x = observados, p = esperados / sum(esperados))

# Mostrar resultados
print(prueba_chi)

# 3.

# Datos del problema

# Definir 30 valores de estatura manualmente
estaturas <- c(1.72, 1.75, 1.80, 1.68, 1.74, 1.78, 1.82, 1.65, 1.70, 1.76,
               1.79, 1.73, 1.77, 1.69, 1.71, 1.81, 1.85, 1.67, 1.74, 1.78,
               1.80, 1.72, 1.75, 1.83, 1.66, 1.68, 1.71, 1.79, 1.77, 1.70)

# Calcular el promedio y la desviación estándar
media_muestral <- mean(estaturas)
desv_estandar <- sd(estaturas)

# Mostrar resultados
cat("Estaturas:", estaturas, "\n")
cat("Promedio de estatura:", media_muestral, "\n")
cat("Desviación estándar:", desv_estandar, "\n")


n <- 30  # Tamaño de la muestra
#media_muestral <- 1.75  # Media muestral (X̄)
#desv_estandar <- 0.10  # Desviación estándar de la muestra (s)
media_poblacional <- 1.70  # Media bajo H0 (μ)

# Realizar la prueba t de una muestra
prueba_t <- t.test(x = rnorm(n, mean = media_muestral, sd = desv_estandar), 
                   mu = media_poblacional, 
                   alternative = "two.sided", 
                   conf.level = 0.95)

# Mostrar los resultados
print(prueba_t)




