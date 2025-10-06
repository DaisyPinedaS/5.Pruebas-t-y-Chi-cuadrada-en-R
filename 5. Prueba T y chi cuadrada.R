#Comparación de parámetros ecológicos en ambientes costeros
#Objetivo: Aplicar las pruebas de hipótesis paramétrica (t de Student) y no paramétrica (Chi-cuadrada) para comparar variables ecológicas y ambientales entre diferentes condiciones en ecosistemas costeros.
#Contexto: En un estudio sobre la calidad ambiental de dos zonas costeras del Golfo de México, se tomaron muestras de agua y sedimento para evaluar:
#Oxígeno disuelto (mg/L) en agua de dos zonas (A y B).
#Presencia o ausencia de microplásticos en muestras de sedimento.
#Se desea determinar si:
#Existen diferencias significativas en el oxígeno disuelto entre ambas zonas.
#La presencia de microplásticos depende de la zona de muestreo.

# Simulación de datos
set.seed(123)

Zona <- rep(c("A", "B"), each = 20)
Oxigeno <- c(rnorm(20, mean = 6.8, sd = 0.6),   # Zona A
             rnorm(20, mean = 5.9, sd = 0.5))   # Zona B

Microplasticos <- c(
  sample(c("Presente", "Ausente"), 20, replace = TRUE, prob = c(0.7, 0.3)),
  sample(c("Presente", "Ausente"), 20, replace = TRUE, prob = c(0.4, 0.6))
)

datos <- data.frame(Zona, Oxigeno, Microplasticos)
head(datos)
#Estadística descriptiva
library(dplyr)

datos %>%
  group_by(Zona) %>%
  summarise(
    Media = mean(Oxigeno),
    Desviacion = sd(Oxigeno),
    n = n()
  )
#Visualización de los datos
library(ggplot2)

ggplot(datos, aes(x = Zona, y = Oxigeno, fill = Zona)) +
  geom_boxplot(alpha = 0.7) +
  geom_jitter(width = 0.1, alpha = 0.6) +
  labs(title = "Oxígeno disuelto por zona costera",
       y = "Oxígeno disuelto (mg/L)", x = "Zona") +
  theme_minimal()
#4. Prueba t de Student (comparación de medias)
#Hipótesis:
#H₀: No hay diferencia significativa en el oxígeno disuelto entre zonas.
#H₁: Sí hay diferencia significativa.
t_test <- t.test(Oxigeno ~ Zona, data = datos, var.equal = TRUE)
t_test
#Interpretación: Si p < 0.05, se rechaza H₀ → las zonas difieren en su concentración promedio de oxígeno disuelto.

#Prueba de Chi-cuadrada (asociación entre variables categóricas)
#Hipótesis:
#H₀: La presencia de microplásticos es independiente de la zona.
#H₁: Existe una asociación entre zona y presencia de microplásticos.

tabla <- table(datos$Zona, datos$Microplasticos)
tabla

chi_test <- chisq.test(tabla)
chi_test

#Interpretación: Si p < 0.05, la presencia de microplásticos está asociada a la zona de muestreo.

#Visualización
ggplot(as.data.frame(tabla), aes(x = Var1, y = Freq, fill = Var2)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Presencia de microplásticos por zona",
       x = "Zona", y = "Frecuencia",
       fill = "Microplásticos") +
  theme_minimal()
