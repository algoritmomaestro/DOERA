install.packages("xlsx")
library(xlsx)
datos<-read.xlsx(file = "~/Downloads/ejemplos_RLS.xlsx", 1)
datos

install.packages("ggplot2")
library(ggplot2)

summary(datos$Edad)
summary(datos$Faltas)

boxplot(datos$Edad, 
        main = "Boxplot de Edad", 
        ylab = "Edad", 
        col = "lightblue", 
        border = "black")

boxplot(datos$Faltas, 
        main = "Boxplot de Faltas", 
        ylab = "Faltas", 
        col = "lightblue", 
        border = "black")

plot(datos$Faltas, datos$Edad, 
     main = "Diagrama de Dispersión: Faltas vs Edad", 
     xlab = "Edad", 
     ylab = "Faltas", 
     col = "green", 
     pch = 20)

modelo <- lm(Faltas ~ Edad, data = datos)
summary(modelo)

# Create scatter plot with regression line and confidence intervals
ggplot(datos, aes(x = Edad, y = Faltas)) +
  geom_point(color = "green", size = 2) +  # Scatter plot
  geom_smooth(method = "lm", formula = y ~ x, color = "red", fill = "lightgray", alpha = 0.5) +
  labs(title = "Regresión",
       x = "Edad",
       y = "Faltas") +
  theme_minimal()

cor(datos$Faltas, datos$Edad) # Pearson
cor(datos$Faltas, datos$Edad, method = "spearman")  # Spearman
cor(datos$Faltas, datos$Edad, method = "kendall")   # Kendall



