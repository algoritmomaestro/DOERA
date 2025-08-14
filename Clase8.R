# Lectura de datos 
url <- "https://raw.githubusercontent.com/juancamiloespana/DEAR_JCE/master/data/energia.csv"
# Cargar datos desde url de github
datos <- read.csv(url, header = T, sep=",", dec=".")
# Mostrar datos
datos

# Diagrama de dispersión 
plot(datos$gasto_energia, datos$n_producto, 
     main = "Diagrama de Dispersión", 
     xlab = "gasto_energia", 
     ylab = "producto", 
     col = "blue", 
     pch = 19)

modelo_lineal <- lm(n_producto ~ gasto_energia, data = datos)
summary(modelo_lineal)

# Transformar Y utilizando log natural
datos$log_Y <- log(datos$n_producto)

head(datos)

# Ajustar un MRL a los datos transformados
modelo_transformado <- lm(log_Y ~ gasto_energia, data = datos)

summary(modelo_transformado)

# Extraer parametros 
B <- coef(modelo_transformado)[2]  # pendiente (B)
ln_A <- coef(modelo_transformado)[1]  # intercepto (ln(A))
A <- exp(ln_A)  # Convertir de vuelta A

# Imprimir resultados
cat("Modelo estimado: Y =", A, "* e^(", B, "* X )\n")

install.packages("ggplot")
library("ggplot2")

# Gráfico con ajuste
ggplot(datos, aes(x = gasto_energia, y = n_producto)) +
  geom_point(color = "blue") +
  stat_function(fun = function(x) A * exp(B * x), color = "red", size = 1) +
  ggtitle("Exponential Fit: Y = A * e^(BX)") +
  xlab("X") +
  ylab("Y") +
  theme_minimal()
