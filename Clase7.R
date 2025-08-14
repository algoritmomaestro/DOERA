install.packages("ggplot2")
library(ggplot2)

# Lectura de datos 
url <- "https://raw.githubusercontent.com/juancamiloespana/DEAR_JCE/master/data/turistas_robos.csv"
# Cargar datos desde url de github
datos <- read.csv(url, header = T, sep=",", dec=".")
# Mostrar datos
datos

# Diagrama de dispersión 
plot(datos$n_robos, datos$flujo_turistas, 
     main = "Diagrama de Dispersión", 
     xlab = "robos", 
     ylab = "turistas", 
     col = "blue", 
     pch = 19)

modelo <- lm(flujo_turistas ~ n_robos, data = datos)
summary(modelo)

ggplot(datos, aes(x = n_robos, y = flujo_turistas)) +
  geom_point(color = "green", size = 2) +
  geom_smooth(method = "lm", formula = y ~ x, color = "red", fill = "lightgray", alpha = 0.5) +
  labs(title = "Regresión",
       x = "robos",
       y = "turistas") +
  theme_minimal()

# Análisis de varianza
anova(modelo)

#F value: Higher values suggest stronger evidence against H0
#If p-value < 0.05 → Reject H0, The model significantly explains variation in the dependent variable.
#If p-value > 0.05 → Fail to reject H0, The model does not explain significant variation.

# https://es.slideshare.net/slideshow/tablas-de-fisher1/4079111
