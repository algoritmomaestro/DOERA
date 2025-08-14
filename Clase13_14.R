#### IMPORTAR LIBRERIA DE DATOS ####

library(MASS)
help(Cars93)
head(Cars93)

#datos <- subset(Cars93, Type == "Midsize")
datos <- na.omit(Filter(is.numeric, Cars93))
colnames(datos)
datos

###############################
#### MATRIZ DE CORRELACIÓN ####
###############################

install.packages("dplyr")
install.packages("corrplot")
install.packages("ggcorrplot")

library(dplyr)
library(ggplot2)
library(corrplot)
library(ggcorrplot)

cor_matrix <- cor(datos, use = "pairwise.complete.obs") 

print("Matriz de correlación:")
print(round(cor_matrix, 2))

corrplot(cor_matrix, method = "circle") 

ggcorrplot(cor_matrix)

###############################

corrplot(cor_matrix, 
         method = "color",       # Use color intensity
         type = "upper",         # Show only upper triangle
         order = "hclust",       # Reorder variables based on clustering
         tl.col = "black",       # Text label color
         tl.srt = 45,            # Text label rotation
         addCoef.col = "black",  # Add correlation coefficients
         number.cex = 0.7,       # Size of correlation coefficients
         diag = FALSE            # Don't show diagonal
)
title("Matriz de correlación para características de autos (corrplot)", line = 3)

ggcorrplot(cor_matrix, 
           hc.order = TRUE,      # Reorder variables based on clustering
           type = "lower",       # Show only lower triangle
           lab = TRUE,           # Add correlation coefficients as labels
           lab_size = 3,         # Size of the labels
           method = "circle",    # Use circles (can also be "square")
           colors = c("#6D9EC1", "white", "#E46726"), # Custom colors
           title = "Matriz de correlación para características de autos (ggcorrplot)",
           ggtheme = theme_minimal()) # Use a minimal ggplot theme

###############################

##############################################################
############### GRÁFICOS DE DISPERSIÓN #######################
##############################################################

install.packages("ggplot2")
install.packages("dplyr")
install.packages("tidyr")

library(ggplot2)
library(dplyr)
library(tidyr)

dependent_var <- "Price"

independent_vars <- datos %>% 
  select(where(is.numeric)) %>% 
  names() %>%                  
  setdiff(dependent_var)

n_plots <- length(independent_vars)
n_cols <- ceiling(sqrt(n_plots))
n_rows <- ceiling(n_plots / n_cols)

# --- 3. Create Plots in a Loop ---
par(mfrow = c(n_rows, n_cols), mar = c(4, 4, 2, 1), oma = c(0, 0, 2, 0))

# Loop through each independent variable
for (var in independent_vars) {
  plot(datos[[var]], datos[[dependent_var]], 
       xlab = var,
       ylab = dependent_var,
       main = paste(dependent_var, "vs", var),
       pch = 16, 
       col = rgb(0, 0, 1, alpha = 0.5) 
  )
  abline(lm(datos[[dependent_var]] ~ datos[[var]]), col = "red") 
}

mtext("Diagramas de dispersión características autos", outer = TRUE, cex = 1.5)

# --- 4. Reset Plotting Parameters (Good Practice) ---
par(mfrow = c(1, 1), mar = c(5.1, 4.1, 4.1, 2.1), oma = c(0, 0, 0, 0))

##############################################################
############## MODELO DE REGRESIÓN LINEAL MÚLTIPLE ###########
##############################################################

modelo <- lm(Price ~ ., data = datos)
summary(modelo)

anova(modelo)

# Este modelo presenta serias dificultades como un R2 = 1 y varias variables con SS = 0,
# indica problemas de multicolinealidad

#---------------------------
##############################################################
# FACTOR DE INFLACIÓN DE LA VARIANZA PARA ELIMINAR VARIABLES #
##############################################################

install.packages("car")
library(car)

vif_values <- vif(modelo)
print(vif_values)

# Ejecutar de nuevo el modelo sin variables con alto VIF

# Get correlations between high-VIF variables
high_vif_vars <- c("Weight", "EngineSize", "Horsepower", "MPG.city", "MPG.highway", "Min.Price", "Wheelbase", "Length")
cor(datos[, high_vif_vars])

modelo_reduced <- lm(Price ~ . -Weight -EngineSize -Horsepower -Wheelbase -Length -MPG.city -MPG.highway -Min.Price, data = datos)
vif(modelo_reduced)
summary(modelo_reduced)
anova(modelo_reduced)

# Este modelo reducido mejora los estadísticos como R2 y sumas de cuadrados.

##############################################################
################### INFERENCIA DE PARÁMETROS #################
##############################################################

confint(modelo_reduced)

##############################################################
############# PREDICCIÓN E INTERVALO DE CONFIANZA ############
##############################################################

# Example: New data to predict
# Replace these values with realistic new observations

modelo_reduced <- lm(Price ~ Max.Price + RPM + Rev.per.mile + Fuel.tank.capacity +
                       Passengers + Width + Turn.circle + Rear.seat.room + Luggage.room,
                     data = datos)


new_data <- data.frame(
  Max.Price = 30000,
  RPM = 5500,
  Rev.per.mile = 2000,
  Fuel.tank.capacity = 15,
  Passengers = 5,
  Width = 70,
  Turn.circle = 36,
  Rear.seat.room = 32,
  Luggage.room = 14
)

# Get predictions
pred_conf <- predict(modelo_reduced, newdata = new_data, interval = "confidence")
pred_pred <- predict(modelo_reduced, newdata = new_data, interval = "prediction")

# View
print("Intervalo de confianza para la media:")
print(pred_conf)

print("Intervalo de confianza para la predicción:")
print(pred_pred)





