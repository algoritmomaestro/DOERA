
# Lectura de datos 
url <- "https://raw.githubusercontent.com/juancamiloespana/DEAR_JCE/master/data/salario.csv"
# Cargar datos desde url de github
datos <- read.csv(url, header = T, sep=",", dec=".")
# Mostrar datos
datos

# Gráficos boxplot
# Cargar librerías necesarias
install.packages("ggplot2")
library(ggplot2)

# Explorar la variable salario en el dataframe datos
summary(datos$salario)

hist(datos$salario, 
     main = "Histograma de Salarios", 
     xlab = "Salarios", 
     col = "lightgreen", 
     border = "black")

boxplot(datos$salario, 
        main = "Boxplot de Salarios", 
        ylab = "Salarios", 
        col = "lightblue", 
        border = "black")

# dispersión
# Diagrama de dispersión entre salario y experiencia
plot(datos$experiencia, datos$salario, 
     main = "Diagrama de Dispersión: Salario vs Experiencia", 
     xlab = "Años de Experiencia", 
     ylab = "Salario", 
     col = "blue", 
     pch = 19)

# covarianza, correlación 
# Calcular correlación entre salario y experiencia
correlacion <- cor(datos$experiencia, datos$salario)
print(paste("Correlación entre experiencia y salario:", correlacion))

# Calcular covarianza entre salario y experiencia
covarianza <- cov(datos$experiencia, datos$salario)
print(paste("Covarianza entre experiencia y salario:", covarianza))

# Normalidad: pruebas de normalidad, gráfico de normalidad (qqplot)
# Verificar normalidad con QQ-Plot
qqnorm(datos$salario, main = "QQ-Plot de Salarios", col = "red")
qqline(datos$salario, col = "blue", lwd = 2)

# Normalizar la variable salario (Escalado Min-Max)
datos$salario_normalizado <- (datos$salario - min(datos$salario)) / (max(datos$salario) - min(datos$salario))

# Mostrar resumen de la variable normalizada
summary(datos$salario_normalizado)

# Verificar normalidad de la variable salario_normalizado con QQ-Plot
qqnorm(datos$salario_normalizado, main = "QQ-Plot de Salario Normalizado", col = "purple")
qqline(datos$salario_normalizado, col = "darkgreen", lwd = 2)

# Normalizar la variable salario usando Z-Score
datos$salario_normalizado <- (datos$salario - mean(datos$salario)) / sd(datos$salario)

# Mostrar resumen de la variable normalizada
summary(datos$salario_normalizado)

# Verificar normalidad de la variable salario_normalizado con QQ-Plot
qqnorm(datos$salario_normalizado, main = "QQ-Plot de Salario Normalizado (Z-Score)", col = "purple")
qqline(datos$salario_normalizado, col = "darkgreen", lwd = 2)
