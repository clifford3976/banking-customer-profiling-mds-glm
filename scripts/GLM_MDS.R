library(tidyverse)
library(cluster)
library(smacof)
library(ggrepel)
library(car)
library(lmtest)
library(sandwich)
library(broom)

df <- read_csv("master.csv", show_col_types = FALSE)

df_limpio <- df |> 
  mutate(
    utilizacion_promedio = replace_na(utilizacion_promedio, 0)
  ) |> 
  drop_na(
    estado,
    ciudad,
    satisfaccion_1_10
  )

df_limpio <- df_limpio |> 
  mutate(
    perfil_domiciliado_ocupacion = paste(
      if_else(nomina_domiciliada, "Con nómina", "Sin nómina"),
      ocupacion,
      sep = " / "
    )
  )

vars_chatbot <- c(
  "n_conversaciones",
  "total_mensajes",
  "total_negativos",
  "total_positivos",
  "total_neutrales",
  "score_sentimiento_promedio",
  "pct_mensajes_negativos",
  "pct_mensajes_positivos",
  "satisfaccion_cliente"
)

vars_id <- c(
  "user_id",
  "estado",
  "ciudad"
)

objetivos <- c(
  "saldo_total",
  "num_productos_activos",
  "satisfaccion_1_10",
  "limite_credito_total"
)

df_limpio |> 
  select(all_of(objetivos)) |> 
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "valor"
  ) |> 
  group_by(variable) |>
  summarise(
    n = n(),
    media = mean(valor, na.rm = TRUE),
    mediana = median(valor, na.rm = TRUE),
    sd = sd(valor, na.rm = TRUE),
    minimo = min(valor, na.rm = TRUE),
    maximo = max(valor, na.rm = TRUE),
    .groups = "drop"
  )

df_limpio |> 
  select(all_of(objetivos)) |> 
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "valor"
  ) |> 
  ggplot(aes(x = valor)) +
  geom_histogram(bins = 40) +
  facet_wrap(~variable, scales = "free") +
  labs(
    title = "Distribución de variables objetivo",
    x = "Valor",
    y = "Frecuencia"
  ) +
  theme_minimal()


# Base regresión clásica -------------------------------------------------------

df_regresion <- df_limpio |> 
  select(
    -any_of(vars_chatbot)
  )

df_regresion <- df_regresion |> 
  mutate(
    log_saldo_total = log1p(saldo_total),
    log_limite_credito_total = log1p(limite_credito_total)
  )

vars_no_escalar <- c(
  "user_id",
  "estado",
  "ciudad",
  "sexo",
  "nivel_educativo",
  "ocupacion",
  "perfil_domiciliado_ocupacion",
  objetivos,
  "log_saldo_total",
  "log_limite_credito_total"
)

df_regresion_scaled <- df_regresion |> 
  mutate(
    across(
      .cols = where(is.numeric) & !all_of(vars_no_escalar),
      .fns = ~as.numeric(scale(.x))
    )
  )


# Base MDS ----------------------------------------------------------------

df_mds_base <- df_limpio |> 
  select(
    -any_of(vars_chatbot),
    -user_id,
    -estado,
    -ciudad
  ) |> 
  mutate(
    across(where(is.logical), as.factor),
    across(where(is.character), as.factor)
  )


# Función de métricas -----------------------------------------------------

library(tidyverse)
library(cluster)
library(smacof)
library(ggrepel)
library(car)
library(lmtest)
library(sandwich)
library(broom)

df <- read_csv("master.csv", show_col_types = FALSE)

df_limpio <- df |> 
  mutate(
    utilizacion_promedio = replace_na(utilizacion_promedio, 0)
  ) |> 
  drop_na(
    estado,
    ciudad,
    satisfaccion_1_10
  )

df_limpio <- df_limpio |> 
  mutate(
    perfil_domiciliado_ocupacion = paste(
      if_else(nomina_domiciliada, "Con nómina", "Sin nómina"),
      ocupacion,
      sep = " / "
    )
  )

vars_chatbot <- c(
  "n_conversaciones",
  "total_mensajes",
  "total_negativos",
  "total_positivos",
  "total_neutrales",
  "score_sentimiento_promedio",
  "pct_mensajes_negativos",
  "pct_mensajes_positivos",
  "satisfaccion_cliente"
)

vars_id <- c(
  "user_id",
  "estado",
  "ciudad"
)

objetivos <- c(
  "saldo_total",
  "num_productos_activos",
  "satisfaccion_1_10",
  "limite_credito_total"
)

df_limpio |> 
  select(all_of(objetivos)) |> 
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "valor"
  ) |> 
  group_by(variable) |>
  summarise(
    n = n(),
    media = mean(valor, na.rm = TRUE),
    mediana = median(valor, na.rm = TRUE),
    sd = sd(valor, na.rm = TRUE),
    minimo = min(valor, na.rm = TRUE),
    maximo = max(valor, na.rm = TRUE),
    .groups = "drop"
  )

df_limpio |> 
  select(all_of(objetivos)) |> 
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "valor"
  ) |> 
  ggplot(aes(x = valor)) +
  geom_histogram(bins = 40) +
  facet_wrap(~variable, scales = "free") +
  labs(
    title = "Distribución de variables objetivo",
    x = "Valor",
    y = "Frecuencia"
  ) +
  theme_minimal()


# Base regresión clásica -------------------------------------------------------

df_regresion <- df_limpio |> 
  select(
    -any_of(vars_chatbot)
  )

df_regresion <- df_regresion |> 
  mutate(
    log_saldo_total = log1p(saldo_total),
    log_limite_credito_total = log1p(limite_credito_total)
  )

vars_no_escalar <- c(
  "user_id",
  "estado",
  "ciudad",
  "sexo",
  "nivel_educativo",
  "ocupacion",
  "perfil_domiciliado_ocupacion",
  objetivos,
  "log_saldo_total",
  "log_limite_credito_total"
)

df_regresion_scaled <- df_regresion |> 
  mutate(
    across(
      .cols = where(is.numeric) & !all_of(vars_no_escalar),
      .fns = ~as.numeric(scale(.x))
    )
  )


# Base MDS ----------------------------------------------------------------

df_mds_base <- df_limpio |> 
  select(
    -any_of(vars_chatbot),
    -user_id,
    -estado,
    -ciudad
  ) |> 
  mutate(
    across(where(is.logical), as.factor),
    across(where(is.character), as.factor)
  )


# Función de métricas -----------------------------------------------------

metricas_regresion <- function(real, pred) {
  tibble(
    RMSE = sqrt(mean((real - pred)^2, na.rm = TRUE)),
    MAE = mean(abs(real - pred), na.rm = TRUE),
    R2 = cor(real, pred, use = "complete.obs")^2
  )
}

# Función para log --------------------------------------------------------

predecir_modelo <- function(modelo, newdata, usar_log = TRUE) {
  
  pred <- predict(modelo, newdata = newdata)
  
  if (usar_log) {
    pred <- expm1(pred)
  }
  
  pred
}


# Ajuste para limite_credito_total ----------------------------------------

df_credito_positivo <- df_regresion_scaled |> 
  filter(limite_credito_total > 0) |> 
  mutate(
    log_limite_credito_total = log1p(limite_credito_total)
  )

df_credito_positivo |> 
  summarise(
    n_clientes_credito = n(),
    minimo = min(limite_credito_total, na.rm = TRUE),
    mediana = median(limite_credito_total, na.rm = TRUE),
    media = mean(limite_credito_total, na.rm = TRUE),
    maximo = max(limite_credito_total, na.rm = TRUE)
  )

# Separación train-test ---------------------------------------------------

set.seed(123)

idx_train <- sample(
  1:nrow(df_regresion_scaled),
  size = floor(0.7 * nrow(df_regresion_scaled))
)

train <- df_regresion_scaled[idx_train, ]
test  <- df_regresion_scaled[-idx_train, ]

idx_train_credito <- sample(
  1:nrow(df_credito_positivo),
  size = floor(0.7 * nrow(df_credito_positivo))
)

train_credito <- df_credito_positivo[idx_train_credito, ]
test_credito  <- df_credito_positivo[-idx_train_credito, ]


# Modelos clásico para saldo  --------------------------------------------------------

modelo_clasico_saldo <- lm(
  log_saldo_total ~ ingreso_mensual_mxn +
    edad +
    sexo +
    nivel_educativo +
    ocupacion +
    es_hey_pro +
    nomina_domiciliada +
    recibe_remesas +
    usa_hey_shop +
    tiene_seguro +
    num_productos_activos +
    limite_credito_total +
    utilizacion_promedio +
    n_transacciones,
  data = train
)

summary(modelo_clasico_saldo)

pred_clasico_saldo <- predecir_modelo(
  modelo = modelo_clasico_saldo,
  newdata = test,
  usar_log = TRUE
)

metricas_clasico_saldo <- metricas_regresion(
  real = test$saldo_total,
  pred = pred_clasico_saldo
) |> 
  mutate(
    objetivo = "saldo_total",
    modelo = "Regresión clásica"
  )

metricas_clasico_saldo


# Modelo clásico para num_productos_activos -------------------------------

modelo_clasico_productos <- lm(
  num_productos_activos ~ ingreso_mensual_mxn +
    edad +
    sexo +
    nivel_educativo +
    ocupacion +
    es_hey_pro +
    nomina_domiciliada +
    recibe_remesas +
    usa_hey_shop +
    tiene_seguro +
    saldo_total +
    limite_credito_total +
    utilizacion_promedio +
    n_transacciones,
  data = train
)

summary(modelo_clasico_productos)

pred_clasico_productos <- predecir_modelo(
  modelo = modelo_clasico_productos,
  newdata = test,
  usar_log = FALSE
)

metricas_clasico_productos <- metricas_regresion(
  real = test$num_productos_activos,
  pred = pred_clasico_productos
) |> 
  mutate(
    objetivo = "num_productos_activos",
    modelo = "Regresión clásica"
  )

metricas_clasico_productos


# Modelo clásico para satisfaccion_1_10 -----------------------------------

modelo_clasico_satisfaccion <- lm(
  satisfaccion_1_10 ~ ingreso_mensual_mxn +
    edad +
    sexo +
    nivel_educativo +
    ocupacion +
    es_hey_pro +
    nomina_domiciliada +
    recibe_remesas +
    usa_hey_shop +
    tiene_seguro +
    num_productos_activos +
    saldo_total +
    limite_credito_total +
    utilizacion_promedio +
    n_transacciones,
  data = train
)

summary(modelo_clasico_satisfaccion)

pred_clasico_satisfaccion <- predecir_modelo(
  modelo = modelo_clasico_satisfaccion,
  newdata = test,
  usar_log = FALSE
)

metricas_clasico_satisfaccion <- metricas_regresion(
  real = test$satisfaccion_1_10,
  pred = pred_clasico_satisfaccion
) |> 
  mutate(
    objetivo = "satisfaccion_1_10",
    modelo = "Regresión clásica"
  )

metricas_clasico_satisfaccion


# Modelo clásico para limite_credito_total --------------------------------

modelo_clasico_limite <- lm(
  log_limite_credito_total ~ ingreso_mensual_mxn +
    edad +
    sexo +
    nivel_educativo +
    ocupacion +
    es_hey_pro +
    nomina_domiciliada +
    recibe_remesas +
    usa_hey_shop +
    tiene_seguro +
    num_productos_activos +
    saldo_total +
    utilizacion_promedio +
    n_transacciones,
  data = train_credito
)

summary(modelo_clasico_limite)

pred_clasico_limite <- predecir_modelo(
  modelo = modelo_clasico_limite,
  newdata = test_credito,
  usar_log = TRUE
)

metricas_clasico_limite <- metricas_regresion(
  real = test_credito$limite_credito_total,
  pred = pred_clasico_limite
) |> 
  mutate(
    objetivo = "limite_credito_total_clientes_con_credito",
    modelo = "Regresión clásica"
  )

metricas_clasico_limite


# Multicolinealidad -------------------------------------------------------

car::vif(modelo_clasico_saldo)
car::vif(modelo_clasico_productos)
car::vif(modelo_clasico_satisfaccion)
car::vif(modelo_clasico_limite)

# VIF < 5      aceptable
# VIF 5-10     posible multicolinealidad
# VIF > 10     multicolinealidad preocupante


# Gráficos diagnósticos ---------------------------------------------------

# num_productos_activos
par(mfrow = c(2, 2))
plot(modelo_clasico_productos)
par(mfrow = c(1, 1))

# saldo_total
par(mfrow = c(2, 2))
plot(modelo_clasico_saldo)
par(mfrow = c(1, 1))

# satisfaccion_1_10
par(mfrow = c(2, 2))
plot(modelo_clasico_satisfaccion)
par(mfrow = c(1, 1))

# limite_credito_total
par(mfrow = c(2, 2))
plot(modelo_clasico_limite)
par(mfrow = c(1, 1))


# Heterocedasticidad ------------------------------------------------------

lmtest::bptest(modelo_clasico_saldo)
lmtest::bptest(modelo_clasico_productos)
lmtest::bptest(modelo_clasico_satisfaccion)
lmtest::bptest(modelo_clasico_limite)


# Función para la construcción de MDS -----------------------------------------------------

construir_mds_objetivo <- function(data, objetivo, vars_excluir_extra = NULL, n_muestra = 2500) {
  
  set.seed(123)
  
  data_muestra <- data |> 
    sample_n(min(n_muestra, nrow(data)))
  
  vars_excluir <- c(
    "user_id",
    "estado",
    "ciudad",
    "perfil_domiciliado_ocupacion",
    vars_chatbot,
    objetivo,
    vars_excluir_extra
  )
  
  X_mds <- data_muestra |> 
    select(-any_of(vars_excluir)) |> 
    mutate(
      across(where(is.logical), as.factor),
      across(where(is.character), as.factor)
    )
  
  dist_mds <- daisy(
    X_mds,
    metric = "gower"
  )
  
  mds_3d <- mds(
    delta = dist_mds,
    ndim = 3,
    type = "ordinal"
  )
  
  coord_mds <- as.data.frame(mds_3d$conf) |> 
    rename(
      Dim1 = D1,
      Dim2 = D2,
      Dim3 = D3
    ) |> 
    bind_cols(data_muestra)
  
  list(
    modelo_mds = mds_3d,
    coordenadas = coord_mds,
    stress = mds_3d$stress
  )
}


# MDS para saldo_total ----------------------------------------------------

mds_saldo <- construir_mds_objetivo(
  data = df_limpio,
  objetivo = "saldo_total",
  vars_excluir_extra = NULL,
  n_muestra = 2500
)

mds_saldo$stress

# MDS para num_productos_activos ------------------------------------------

mds_productos <- construir_mds_objetivo(
  data = df_limpio,
  objetivo = "num_productos_activos",
  vars_excluir_extra = c(
    "n_productos_registrados",
    "n_productos_activos_calc",
    "n_productos_cancelados"
  ),
  n_muestra = 2500
)

mds_productos$stress


# MDS para satisfaccion_1_10 ----------------------------------------------

mds_satisfaccion <- construir_mds_objetivo(
  data = df_limpio,
  objetivo = "satisfaccion_1_10",
  vars_excluir_extra = NULL,
  n_muestra = 2500
)

mds_satisfaccion$stress


# MDS para limite_credito_total -------------------------------------------

df_limpio_credito <- df_limpio |> 
  filter(limite_credito_total > 0)

mds_limite <- construir_mds_objetivo(
  data = df_limpio_credito,
  objetivo = "limite_credito_total",
  vars_excluir_extra = c("utilizacion_promedio"),
  n_muestra = 2500
)

mds_limite$stress

# Función para evaluar regresión con MDS ----------------------------------

evaluar_modelo_mds <- function(coord_data, objetivo, usar_log = TRUE) {
  
  set.seed(123)
  
  data_modelo <- coord_data |> 
    select(Dim1, Dim2, Dim3, all_of(objetivo)) |> 
    drop_na()
  
  if (usar_log) {
    data_modelo <- data_modelo |> 
      mutate(y = log1p(.data[[objetivo]]))
  } else {
    data_modelo <- data_modelo |> 
      mutate(y = .data[[objetivo]])
  }
  
  idx_train <- sample(
    1:nrow(data_modelo),
    size = floor(0.7 * nrow(data_modelo))
  )
  
  train_mds <- data_modelo[idx_train, ]
  test_mds  <- data_modelo[-idx_train, ]
  
  modelo <- lm(
    y ~ Dim1 + Dim2 + Dim3,
    data = train_mds
  )
  
  pred_escala_modelo <- predict(modelo, newdata = test_mds)
  
  if (usar_log) {
    pred <- expm1(pred_escala_modelo)
  } else {
    pred <- pred_escala_modelo
  }
  
  real <- test_mds[[objetivo]]
  
  metricas <- metricas_regresion(real, pred) |> 
    mutate(
      objetivo = objetivo,
      modelo = "Regresión con MDS"
    )
  
  list(
    modelo = modelo,
    train = train_mds,
    test = test_mds,
    pred = pred,
    real = real,
    metricas = metricas
  )
}

# Evaluar modelos con MDS -------------------------------------------------

res_mds_saldo <- evaluar_modelo_mds(
  coord_data = mds_saldo$coordenadas,
  objetivo = "saldo_total",
  usar_log = TRUE
)

res_mds_productos <- evaluar_modelo_mds(
  coord_data = mds_productos$coordenadas,
  objetivo = "num_productos_activos",
  usar_log = FALSE
)

res_mds_satisfaccion <- evaluar_modelo_mds(
  coord_data = mds_satisfaccion$coordenadas,
  objetivo = "satisfaccion_1_10",
  usar_log = FALSE
)

res_mds_limite <- evaluar_modelo_mds(
  coord_data = mds_limite$coordenadas,
  objetivo = "limite_credito_total",
  usar_log = TRUE
)


# Gráficos de comprobación MDS --------------------------------------------

par(mfrow = c(2, 2))
plot(res_mds_saldo$modelo)
par(mfrow = c(1, 1))

lmtest::bptest(res_mds_saldo$modelo)

set.seed(123)
shapiro.test(
  sample(
    residuals(res_mds_saldo$modelo),
    size = min(5000, length(residuals(res_mds_saldo$modelo)))
  )
)

# Comparación -------------------------------------------------------------

comparacion_modelos <- bind_rows(
  metricas_clasico_saldo,
  metricas_clasico_productos,
  metricas_clasico_satisfaccion,
  metricas_clasico_limite,
  res_mds_saldo$metricas,
  res_mds_productos$metricas,
  res_mds_satisfaccion$metricas,
  res_mds_limite$metricas
) |> 
  select(objetivo, modelo, RMSE, MAE, R2) |> 
  arrange(objetivo, modelo)

comparacion_modelos

comparacion_modelos |> 
  ggplot(aes(x = objetivo, y = R2, fill = modelo)) +
  geom_col(position = "dodge") +
  labs(
    title = "Comparación entre regresión clásica y regresión con MDS",
    subtitle = "Modelos evaluados sobre conjunto de prueba",
    x = "Variable objetivo",
    y = expression(R^2),
    fill = "Modelo"
  ) +
  theme_minimal()


# GLM ---------------------------------------------------------------------

set.seed(123)

df_saldo_positivo <- df_regresion_scaled |> 
  filter(saldo_total > 0)

idx_train_saldo <- sample(
  1:nrow(df_saldo_positivo),
  size = floor(0.7 * nrow(df_saldo_positivo))
)

train_saldo <- df_saldo_positivo[idx_train_saldo, ]
test_saldo  <- df_saldo_positivo[-idx_train_saldo, ]

modelo_gamma_saldo <- glm(
  saldo_total ~ ingreso_mensual_mxn +
    edad +
    sexo +
    nivel_educativo +
    ocupacion +
    es_hey_pro +
    nomina_domiciliada +
    recibe_remesas +
    usa_hey_shop +
    tiene_seguro +
    num_productos_activos +
    limite_credito_total +
    utilizacion_promedio +
    n_transacciones,
  data = train_saldo,
  family = Gamma(link = "log")
)

summary(modelo_gamma_saldo)

pred_gamma_saldo <- predict(
  modelo_gamma_saldo,
  newdata = test_saldo,
  type = "response"
)

metricas_gamma_saldo <- metricas_regresion(
  real = test_saldo$saldo_total,
  pred = pred_gamma_saldo
) |> 
  mutate(
    objetivo = "saldo_total",
    modelo = "GLM Gamma clásico"
  )

metricas_gamma_saldo


# GLM MDS -----------------------------------------------------------------

coord_saldo_positivo <- mds_saldo$coordenadas |> 
  filter(saldo_total > 0)

set.seed(123)

idx_train_mds_saldo <- sample(
  1:nrow(coord_saldo_positivo),
  size = floor(0.7 * nrow(coord_saldo_positivo))
)

train_mds_saldo <- coord_saldo_positivo[idx_train_mds_saldo, ]
test_mds_saldo  <- coord_saldo_positivo[-idx_train_mds_saldo, ]

modelo_gamma_mds_saldo <- glm(
  saldo_total ~ Dim1 + Dim2 + Dim3,
  data = train_mds_saldo,
  family = Gamma(link = "log")
)

summary(modelo_gamma_mds_saldo)

pred_gamma_mds_saldo <- predict(
  modelo_gamma_mds_saldo,
  newdata = test_mds_saldo,
  type = "response"
)

metricas_gamma_mds_saldo <- metricas_regresion(
  real = test_mds_saldo$saldo_total,
  pred = pred_gamma_mds_saldo
) |> 
  mutate(
    objetivo = "saldo_total",
    modelo = "GLM Gamma con MDS"
  )

metricas_gamma_mds_saldo


# Comparación -------------------------------------------------------------

comparacion_saldo <- bind_rows(
  metricas_clasico_saldo,
  res_mds_saldo$metricas,
  metricas_gamma_saldo,
  metricas_gamma_mds_saldo
) |> 
  select(objetivo, modelo, RMSE, MAE, R2)

comparacion_saldo

comparacion_saldo |> 
  ggplot(aes(x = reorder(modelo, R2), y = R2)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Comparación de modelos para saldo_total",
    subtitle = "Regresión lineal vs GLM Gamma",
    x = "Modelo",
    y = expression(R^2)
  ) +
  theme_minimal()


# Diagnositico de GLM -----------------------------------------------------

par(mfrow = c(2, 2))
plot(modelo_gamma_saldo)
par(mfrow = c(1, 1))

res_pearson_gamma <- residuals(modelo_gamma_saldo, type = "pearson")

plot(
  fitted(modelo_gamma_saldo),
  res_pearson_gamma,
  xlab = "Valores ajustados",
  ylab = "Residuos de Pearson",
  main = "Residuos de Pearson vs ajustados"
)
abline(h = 0, lty = 2)

dispersion_gamma <- sum(residuals(modelo_gamma_saldo, type = "pearson")^2) /
  modelo_gamma_saldo$df.residual

dispersion_gamma

# Diagnositico de GLM MDS -------------------------------------------------

par(mfrow = c(2, 2))
plot(modelo_gamma_mds_saldo)
par(mfrow = c(1, 1))


dispersion_gamma_mds <- sum(residuals(modelo_gamma_mds_saldo, type = "pearson")^2) /
  modelo_gamma_mds_saldo$df.residual

dispersion_gamma
