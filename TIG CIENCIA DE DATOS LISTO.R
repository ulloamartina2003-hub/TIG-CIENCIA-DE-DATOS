install.packages("tidyclust")
install.packages("ggplot2")

library(readxl)
library(dplyr)
library(yardstick)
library(parsnip)
library(rsample)
library(tidyclust)
library(ggplot2)

historico_accidentes <- readxl::read_excel("C:/Users/pablo/Downloads/histrico-accidentes1.xlsx")

historico_accidentes

#¿Es posible predecir la ocurrencia de accidentes fatales a partir de variables operacionales, demográficas y territoriales (tipo de accidente, género, región, dotación y horas trabajadas) en Chile desde 2010, y qué factores inciden más en su probabilidad?

#

set.seed(123)

glimpse(historico_accidentes)
summary(historico_accidentes)

colSums(is.na(historico_accidentes))

table(historico_accidentes$AÑO, useNA = "ifany")

historico_accidentes |>
  filter(AÑO >= 2010) |>
  group_by(AÑO, TIPO) |>
  summarise(total_accidentes = sum(TOTAL, na.rm = TRUE), .groups = "drop") |>
  ggplot(aes(x = factor(AÑO), y = total_accidentes, fill = TIPO)) +
  geom_col(position = "dodge") +
  labs(
    title = "Total de accidentes registrados por año y tipo",
    x = "Año",
    y = "Total de accidentes",
    fill = "Tipo"
  ) +
  theme_minimal()


nrow(historico_accidentes)


sum(!complete.cases(historico_accidentes))


sum(complete.cases(historico_accidentes))

nrow(datos_limpios)

datos_limpios <- historico_accidentes |>
  filter(AÑO >= 2010) |>
  mutate(
    tiene_fatal = factor(
      if_else(as.numeric(`ACCIDENTE FATAL`) > 0, "Con_Fatal", "Sin_Fatal"),
      levels = c("Sin_Fatal", "Con_Fatal")
    ),
    TIPO = factor(TIPO),
    GÉNERO = factor(GÉNERO),
    REGIÓN = factor(REGIÓN)
  ) |>
  select(
    tiene_fatal,
    AÑO,
    REGIÓN,
    GÉNERO,
    TIPO,
    `ACCIDENTE CON TIEMPO PERDIDO`,
    TOTAL,
    PERSONAS,
    `HORAS/PERSONAS`
  ) |>
  na.omit()

datos_limpios

datos_limpios |>
  group_by(GÉNERO, tiene_fatal) |>
  summarise(
    cantidad = n(),
    .groups = "drop"
  ) |>
  ggplot(aes(x = GÉNERO, y = cantidad, fill = tiene_fatal)) +
  geom_col(position = "dodge") +
  labs(
    title = "Registros de accidentes según género",
    x = "Género",
    y = "Cantidad de registros",
    fill = "Accidente fatal"
  ) +
  theme_minimal()

resumen_region <- datos_limpios |>
  group_by(REGIÓN) |>
  summarise(
    total_registros = n(),
    registros_fatales = sum(tiene_fatal == "Con_Fatal"),
    porcentaje_fatal = registros_fatales / total_registros * 100,
    .groups = "drop"
  )

ggplot(resumen_region,
       aes(x = porcentaje_fatal,
           y = reorder(REGIÓN, porcentaje_fatal))) +
  geom_col(fill = "steelblue", width = 0.7) +
  geom_text(
    aes(label = paste0(round(porcentaje_fatal, 1), "%")),
    hjust = -0.15,
    size = 3.5
  ) +
  labs(
    title = "Porcentaje de registros con accidentes fatales por región",
    x = "Registros con accidentes fatales (%)",
    y = "Región"
  ) +
  theme_minimal()

datos_limpios |>
  group_by(AÑO, tiene_fatal) |>
  summarise(
    cantidad = n(),
    .groups = "drop"
  ) |>
  ggplot(aes(x = AÑO, y = cantidad, color = tiene_fatal)) +
  geom_line() +
  geom_point() +
  labs(
    title = "Evolución de registros con y sin accidentes fatales",
    x = "Año",
    y = "Cantidad de registros",
    color = "Accidente fatal"
  ) +
  theme_minimal()

datos_limpios |>
  ggplot(aes(
    x = PERSONAS,
    y = tiene_fatal,
    fill = tiene_fatal
  )) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
  labs(
    title = "Cantidad de personas según presencia de accidentes fatales",
    x = "Cantidad de personas",
    y = "Clasificación"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


table(datos_limpios$tiene_fatal)

prop.table(table(datos_limpios$tiene_fatal)) * 100


division_datos <- 
  initial_split(datos_limpios, prop = 0.75, strata = tiene_fatal)

datos_entrenamiento <- 
  training(division_datos)

datos_prueba        <- 
  testing(division_datos)

modelo_logistico <- parsnip::logistic_reg() |>
  parsnip::set_engine("glm")

ajuste_logistico <- modelo_logistico |>
  fit(
    tiene_fatal ~ AÑO + GÉNERO + TIPO + PERSONAS + `HORAS/PERSONAS` + REGIÓN,
    data = datos_entrenamiento
  )

predicciones_logistico <- bind_cols(
  datos_prueba,
  predict(ajuste_logistico, datos_prueba, type = "class"),
  predict(ajuste_logistico, datos_prueba, type = "prob")
)

conf_mat(predicciones_logistico, 
         truth = tiene_fatal, 
         estimate = .pred_class)

accuracy(predicciones_logistico, 
         truth = tiene_fatal, 
         estimate = .pred_class)

recall(predicciones_logistico, 
       truth = tiene_fatal, 
       estimate = .pred_class, 
       event_level = "second")

precision(predicciones_logistico, 
          truth = tiene_fatal, 
          estimate = .pred_class, 
          event_level = "second")
spec(predicciones_logistico, 
     truth = tiene_fatal, 
     estimate = .pred_class, 
     event_level = "second")

# Resultados de la regresión logística
summary(ajuste_logistico$fit)

# Coeficientes del modelo
coeficientes <- coef(ajuste_logistico$fit)

# Convertir coeficientes a odds ratios
exp(coeficientes)

errores_logistico <- predicciones_logistico |>
  filter(tiene_fatal != .pred_class)
nrow(errores_logistico)

modelo_arbol <- parsnip::decision_tree(mode = "classification") |>
  parsnip::set_engine("rpart")

ajuste_arbol <- modelo_arbol |>
  fit(
    tiene_fatal ~ AÑO + GÉNERO + TIPO + PERSONAS + `HORAS/PERSONAS` + REGIÓN,
    data = datos_entrenamiento
  )

ajuste_arbol

predicciones_arbol <- 
  bind_cols(datos_prueba,
  predict(ajuste_arbol, datos_prueba, type = "class"),
  predict(ajuste_arbol, datos_prueba, type = "prob")
)

predicciones_arbol

conf_mat(predicciones_arbol, 
         truth = tiene_fatal, 
         estimate = .pred_class)

accuracy(predicciones_arbol, 
         truth = tiene_fatal, 
         estimate = .pred_class)

recall(predicciones_arbol, 
       truth = tiene_fatal, 
       estimate = .pred_class, 
       event_level = "second")

precision(predicciones_arbol, 
          truth = tiene_fatal, 
          estimate = .pred_class, 
          event_level = "second")

spec(predicciones_arbol, 
     truth = tiene_fatal, 
     estimate = .pred_class, 
     event_level = "second")

importancia <- ajuste_arbol$fit$variable.importance

importancia <- sort(importancia, decreasing = TRUE)

importancia

datos_importancia <- data.frame(
  variable = names(importancia),
  importancia = as.numeric(importancia)
)

ggplot(datos_importancia,
       aes(x = reorder(variable, importancia),
           y = importancia)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Importancia de las variables en el árbol de decisión",
    x = "Variable",
    y = "Importancia"
  ) +
  theme_minimal()










