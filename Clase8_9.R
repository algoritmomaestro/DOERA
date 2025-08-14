install.packages("ggplot2")
install.packages("nortest")
install.packages("tseries")
install.packages("lmtest")

library(ggplot2)
library(tseries)
library(nortest)
library(lmtest)

#### OUTLIERS

# Lectura de datos 
url <- "https://raw.githubusercontent.com/juancamiloespana/DEAR_JCE/master/data/defectos.csv"
# Cargar datos desde url de github
datos <- read.csv(url, header = T, sep=",", dec=".")
# Mostrar datos
datos

# dispersión
# Diagrama de dispersión entre defectos y empleados_calidad
plot(datos$defectos, datos$empleados_calidad, 
     main = "Diagrama de Dispersión: Defectos vs Empleados_calidad", 
     xlab = "Defectos", 
     ylab = "Empleados", 
     col = "blue", 
     pch = 19)


# PROCEDIMIENTO DE NORMALIDAD DE LOS DATOS

## PROCEDIMIENTO GRÁFICO

# 1. QQ Plot para Defectos
qqnorm(datos$defectos, main = "QQ Plot de Defectos")
qqline(datos$defectos, col = "red", lwd = 2)

# 1. QQ Plot para Empleados_calidad
qqnorm(datos$empleados_calidad, main = "QQ Plot de Empleados_calidad")
qqline(datos$empleados_calidad, col = "blue", lwd = 2)

# 2. histograma
hist(datos$defectos)
hist(datos$empleados_calidad)

# 3. boxplot
par(mfrow = c(1, 2))
boxplot(datos$defectos, main = "Boxplot de Defectos", col = "lightblue", ylab = "Defectos")
boxplot(datos$empleados_calidad, main = "Boxplot de Empleados_calidad", col = "lightgreen", ylab = "Empleados_calidad")
par(mfrow = c(1, 1))

modelo <- lm(empleados_calidad ~ defectos, data = datos)
summary(modelo)


# INFLUENCIA DE OBSERVACIONES

# DFFITS
dffits_values <- dffits(modelo)

# Distancia de Cook
cooks_d <- cooks.distance(modelo)

# DFBETAS
dfbetas_values <- dfbetas(modelo)

# dataframe
influence_measures <- data.frame(
  Observation = 1:nrow(datos),
  DFFITS = dffits_values,
  Cooks_Distance = cooks_d
)

#
print(head(influence_measures))

# Umbrales para puntos de influencia
n <- nrow(datos)  # 
p <- length(coef(modelo))  # predictores incluyendo los interceptos
dffits_threshold <- 2 * sqrt(p / n)
cooks_threshold <- 4 / n
dfbetas_threshold <- 2 / sqrt(n)

# Identificar los puntos de influencia
influential_points <- which(abs(dffits_values) > dffits_threshold | cooks_d > cooks_threshold)

# Muestra los puntos de influencia si hay alguno
if (length(influential_points) > 0) {
  cat("\nPuntos de influencia:\n")
  print(influential_points)
} else {
  cat("\nNo se detecto ningún punto de influencia.\n")
}

# Gráfico distancia de cook
ggplot(influence_measures, aes(x = Observation, y = Cooks_Distance)) +
  geom_bar(stat = "identity", fill = "blue", alpha = 0.5) +
  geom_hline(yintercept = cooks_threshold, linetype = "dashed", color = "red") +
  ggtitle("Distancia de Cook para cada observación") +
  xlab("Indice de observación") +
  ylab("Distancia de Cook") +
  theme_minimal()


## PRUEBAS ESTADÍSTICAS

# 
perform_normality_tests <- function(variable, name) {
  cat("\n===== Pruebas de normalidad para ", name, "=====\n")
  
  # Shapiro-Wilk Test
  shapiro_test <- shapiro.test(variable)
  cat("Shapiro-Wilk p-value:", shapiro_test$p.value, "\n")
  
  # Jarque-Bera Test
  jarque_test <- jarque.bera.test(variable)
  cat("Jarque-Bera p-value:", jarque_test$p.value, "\n")
  
  # Anderson-Darling Test
  ad_test <- ad.test(variable)
  cat("Anderson-Darling p-value:", ad_test$p.value, "\n")
  
  # Cramér-von Mises Test
  cvm_test <- cvm.test(variable)
  cat("Cramér-von Mises p-value:", cvm_test$p.value, "\n")
  
  # Kolmogorov-Smirnov Test (compared to normal distribution)
  ks_test <- ks.test(variable, "pnorm", mean = mean(variable), sd = sd(variable))
  cat("Kolmogorov-Smirnov p-value:", ks_test$p.value, "\n")
}

# Si valor-p calculado es mayor que el nivel de significancia predefinido 0.05,
# entonces se puede concluir que los errores proceden de una distribución normal.  
perform_normality_tests(datos$defectos, "Defectos")
perform_normality_tests(datos$empleados_calidad, "Empleados_calidad")

# HOMOCEDASTICIDAD

modelo <- lm(empleados_calidad ~ defectos, data = datos)

datos$Predichos <- fitted(modelo)  # Predichos
datos$Residuales <- residuals(modelo)  # Residuales

#
plot(datos$Predichos, datos$Residuales, 
     main = "Predichos vs residuales", 
     xlab = "Valores Predichos", 
     ylab = "Residuales", 
     col = "blue", pch = 19)
abline(h = 0, col = "red", lwd = 2)

## Breusch-Pagan
bp_test <- bptest(modelo)

# Si valor-p calculado es mayor que el nivel de significancia predefinido, 
# entonces se puede concluir que los errores tienen la misma varianza.
print(bp_test)


