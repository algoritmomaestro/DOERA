install.packages("ggplot2")
library(ggplot2)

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

modelo <- lm(empleados_calidad ~ defectos, data = datos)
summary(modelo)

# Al revisar el diagrama de dispersión y las estadísticas del modelo, se observa que el modelo no es bueno

# Quitar outliers basado en dos condiciones

outlier_indices <- which(datos$empleados_calidad > 100 & datos$defectos > 100)

datos_filtrada <- datos[-outlier_indices, ]

ggplot(datos_filtrada, aes(x = defectos, y = empleados_calidad)) +
  geom_point(color = "green", size = 2) +  # Scatter plot
  geom_smooth(method = "lm", formula = y ~ x, color = "red", fill = "lightgray", alpha = 0.5) +
  labs(title = "Regresión",
       x = "Defectos",
       y = "Empleados_calidad") +
  theme_minimal()

modelo_filtrada <- lm(empleados_calidad ~ defectos, data = datos_filtrada)
summary(modelo_filtrada)

# Intervalos de confianza para el intercepto y la pendiente con un 95% de confianza

modelo_filtrada <- lm(empleados_calidad ~ defectos, data = datos_filtrada)
confint(modelo_filtrada, level=0.95)

# Intervalo de confianza para la respuesta promedio

# Crear un dataframe con el valor de interés
x0 <- data.frame(defectos = 75)

# Calcular el intervalo de confianza para la media de la respuesta
predict(modelo_filtrada, newdata = x0, interval = "confidence", level = 0.95)

# Predicción de nuevas observaciones

predict.lm(modelo_filtrada, interval ="confidence")

nuevo <- data.frame(defectos= 1)
pred <- predict(modelo_filtrada, nuevo, interval ="prediction")
pred

