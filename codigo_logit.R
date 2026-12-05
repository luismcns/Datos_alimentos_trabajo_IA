datos <- read.csv("alimentos.csv")
head(datos)
datos$etiqueta_bin <- ifelse(datos$etiqueta == "sano", 1, 0)


modelo <- glm(etiqueta_bin ~ calorias + proteinas + grasas + carbohidratos + azucares, 
              data = datos, 
              family = binomial)

summary(modelo)

prob <- predict(modelo, type = "response")

pred <- ifelse(prob > 0.5, 1, 0)

cbind(pred, datos$etiqueta_bin) #comparamos las predicciones del modelo y las etiquetas reales
sum(pred == datos$etiqueta_bin) / nrow(datos) #tiene un 90% de precición

#Función logística para predecir si un alimento es sano o no
logist <- function(calorias, proteinas, grasas, carbohidratos, azucares){
  
  b0 <- 3.20178
  b_cal <- -0.12539
  b_prot <- 0.50887
  b_grasas <- 1.04046
  b_carb <- 0.44695
  b_azuc <- -0.20577
  
  # Cálculo del predictor lineal
  eta <- b0 +
    b_cal * calorias +
    b_prot * proteinas +
    b_grasas * grasas +
    b_carb * carbohidratos +
    b_azuc * azucares
  
  # Transformación logística
  p <- 1 / (1 + exp(-eta))
  
  return(p)
}

#alimento nuevo
logist(
  calorias = 200,
  proteinas = 10,
  grasas = 5,
  carbohidratos = 30,
  azucares = 12
)
#0.34<0.5 --> no sano

#jamón serrano
logist(
  calorias = 241,
  proteinas = 31,
  grasas = 13,
  carbohidratos = 0,
  azucares = 0
)
#0.91 --> sano

#yogur natural azucarado
logist(
  calorias = 91,
  proteinas = 3,
  grasas = 3,
  carbohidratos = 13,
  azucares = 13
)
#0.39<0.5 --> no sano

#hummus
logist(
  calorias = 312,
  proteinas = 6,
  grasas = 26,
  carbohidratos = 11,
  azucares = 1
)
#0.24<0.5 --> no sano

#garbanzos cocidos
logist(
  calorias = 90,
  proteinas = 5.5,
  grasas = 2.2,
  carbohidratos = 9.5,
  azucares = 0.7
)
#0.75 --> sano

#pechuga de pollo a la plancha
logist(
  calorias = 106,
  proteinas = 24,
  grasas = 1.2,
  carbohidratos = 0,
  azucares = 0
)
#0.97 --> sano