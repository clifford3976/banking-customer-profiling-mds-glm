# ==============================================================================
# Proyecto EM: MDS + GLM para perfiles bancarios
# Objetivo general:
# Inferir preferencias/percepción implícita de productos bancarios a partir del
# comportamiento financiero y digital de los usuarios.
# ==============================================================================

# 0. Librerías ------------------------------------------------------------------

library(tidyverse)
library(cluster)
library(smacof)
library(plotly)
library(viridisLite)
library(car)
library(lmtest)
library(broom)

set.seed(123)

# 1. Lectura de base de datos ---------------------------------------------------

df <- read_csv("master.csv", show_col_types = FALSE)


# 2. Limpieza y preparación -----------------------------------------------------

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

vars_necesarias <- c(
  "user_id",
  "estado",
  "ciudad",
  "sexo",
  "nivel_educativo",
  "ocupacion",
  "ingreso_mensual_mxn",
  "satisfaccion_1_10",
  "es_hey_pro",
  "nomina_domiciliada",
  "recibe_remesas",
  "usa_hey_shop",
  "tiene_seguro",
  "num_productos_activos",
  "saldo_total",
  "limite_credito_total",
  "utilizacion_promedio",
  "n_transacciones",
  "monto_total",
  "ticket_promedio",
  "monto_maximo",
  "score_buro",
  "dias_desde_ultimo_login",
  "cashback_total"
)

df_limpio <- df |>
  mutate(
    utilizacion_promedio = replace_na(utilizacion_promedio, 0),
    ocupacion_simplificada = case_when(
      ocupacion == "Empleado" ~ "Empleado",
      ocupacion %in% c("Independiente", "Empresario") ~ "Independiente/Empresario",
      ocupacion %in% c("Estudiante", "Jubilado", "Desempleado") ~ "No laboral activo",
      TRUE ~ "Otro"
    ),
    perfil_ocupacion_nomina = paste(
      ocupacion_simplificada,
      if_else(nomina_domiciliada, "Con nómina", "Sin nómina"),
      sep = " / "
    )
  ) |>
  filter(saldo_total > 0) |>
  drop_na(
    any_of(vars_necesarias),
    ocupacion_simplificada,
    perfil_ocupacion_nomina
  )

# Revisión rápida de faltantes
faltantes <- df_limpio |>
  summarise(across(everything(), ~sum(is.na(.)))) |>
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "faltantes"
  ) |>
  arrange(desc(faltantes))

faltantes

# 3. MDS para el dataset general ------------------------------------------------

df_clientes_mds <- df_limpio |>
  select(-any_of(vars_chatbot))

vars_id_contexto <- c(
  "user_id",
  "estado",
  "ciudad",
  "satisfaccion_1_10",
  "saldo_total"
)

X_clientes <- df_clientes_mds |>
  select(-any_of(vars_id_contexto)) |>
  mutate(
    across(where(is.logical), as.factor),
    across(where(is.character), as.factor)
  )

dist_clientes <- daisy(
  X_clientes,
  metric = "gower"
)

# 4. Comparación de stress y elección de 3 dimensiones --------------------------

mds_clientes <- mds(
  delta = dist_clientes,
  ndim = 3,
  type = "ordinal"
)

mds_clientes$stress

coord_clientes_3d <- as.data.frame(mds_clientes$conf) |>
  rename(
    Dim1 = D1,
    Dim2 = D2,
    Dim3 = D3
  ) |>
  bind_cols(
    df_clientes_mds |>
      select(
        user_id,
        estado,
        ciudad,
        sexo,
        nivel_educativo,
        ocupacion,
        ocupacion_simplificada,
        perfil_ocupacion_nomina,
        ingreso_mensual_mxn,
        satisfaccion_1_10,
        es_hey_pro,
        nomina_domiciliada,
        recibe_remesas,
        usa_hey_shop,
        tiene_seguro,
        num_productos_activos,
        saldo_total,
        limite_credito_total,
        utilizacion_promedio,
        n_transacciones,
        monto_total,
        ticket_promedio,
        monto_maximo
      )
  )

# 5. Grupos encontrados ---------------------------------------------------------
# Grupo principal observado: combinación ocupación simplificada + nómina.
# Especialmente:
# - Empleados con nómina
# - Empleados sin nómina
# - No laboral activo sin nómina / desempleados sin nómina

coord_clientes_3d |>
  count(perfil_ocupacion_nomina) |>
  arrange(desc(n))

# 6. Gráficas coloreando por variables -----------------------------------------

plot_mds_3d_cat <- function(variable_color, titulo = NULL) {
  if (is.null(titulo)) {
    titulo <- paste("MDS 3D coloreado por", variable_color)
  }

  plot_ly(
    data = coord_clientes_3d,
    x = ~Dim1,
    y = ~Dim2,
    z = ~Dim3,
    color = as.formula(paste0("~", variable_color)),
    type = "scatter3d",
    mode = "markers",
    marker = list(size = 3, opacity = 0.65),
    text = ~paste(
      "Usuario:", user_id,
      "<br>Estado:", estado,
      "<br>Ciudad:", ciudad,
      "<br>Ocupación:", ocupacion,
      "<br>Perfil:", perfil_ocupacion_nomina,
      "<br>Nómina:", nomina_domiciliada,
      "<br>Hey Pro:", es_hey_pro,
      "<br>Productos activos:", num_productos_activos,
      "<br>Saldo:", saldo_total,
      "<br>Satisfacción:", satisfaccion_1_10
    )
  ) |>
    layout(
      title = titulo,
      scene = list(
        xaxis = list(title = "Dimensión 1"),
        yaxis = list(title = "Dimensión 2"),
        zaxis = list(title = "Dimensión 3")
      )
    )
}

plot_mds_3d_cat("ocupacion", "MDS 3D coloreado por ocupación")
plot_mds_3d_cat("nomina_domiciliada", "MDS 3D coloreado por nómina domiciliada")
plot_mds_3d_cat("es_hey_pro", "MDS 3D coloreado por Hey Pro")

# 7. Combinaciones importantes -------------------------------------------------

plot_mds_3d_cat(
  "ocupacion_simplificada",
  "MDS 3D coloreado por ocupación simplificada"
)

plot_mds_3d_cat(
  "perfil_ocupacion_nomina",
  "MDS 3D coloreado por ocupación simplificada y nómina"
)

# 8. GLM clásico y GLM usando coordenadas MDS para saldo_total ------------------

metricas_regresion <- function(real, pred) {
  tibble(
    RMSE = sqrt(mean((real - pred)^2, na.rm = TRUE)),
    MAE = mean(abs(real - pred), na.rm = TRUE),
    R2 = cor(real, pred, use = "complete.obs")^2
  )
}

# 8.1 GLM Gamma clásico --------------------------------------------------------

df_saldo <- df_limpio |>
  mutate(
    across(where(is.logical), as.factor),
    across(where(is.character), as.factor)
  )

idx_train_saldo <- sample(
  1:nrow(df_saldo),
  size = floor(0.7 * nrow(df_saldo))
)

train_saldo <- df_saldo[idx_train_saldo, ]
test_saldo  <- df_saldo[-idx_train_saldo, ]

modelo_gamma_saldo <- glm(
  saldo_total ~
    edad +
    ocupacion +
    ingreso_mensual_mxn +
    es_hey_pro +
    nomina_domiciliada +
    score_buro +
    dias_desde_ultimo_login +
    usa_hey_shop +
    num_productos_activos +
    limite_credito_total +
    utilizacion_promedio +
    n_transacciones +
    ticket_promedio +
    cashback_total,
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

# Diagnóstico básico GLM clásico
par(mfrow = c(2, 2))
plot(modelo_gamma_saldo)
par(mfrow = c(1, 1))

dispersion_gamma <- sum(residuals(modelo_gamma_saldo, type = "pearson")^2) /
  modelo_gamma_saldo$df.residual

dispersion_gamma

# 8.2 GLM Gamma con coordenadas MDS -------------------------------------------

coord_saldo <- coord_clientes_3d

idx_train_mds_saldo <- sample(
  1:nrow(coord_saldo),
  size = floor(0.7 * nrow(coord_saldo))
)

train_mds_saldo <- coord_saldo[idx_train_mds_saldo, ]
test_mds_saldo  <- coord_saldo[-idx_train_mds_saldo, ]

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

# Diagnóstico básico GLM con MDS
par(mfrow = c(2, 2))
plot(modelo_gamma_mds_saldo)
par(mfrow = c(1, 1))

dispersion_gamma_mds <- sum(residuals(modelo_gamma_mds_saldo, type = "pearson")^2) /
  modelo_gamma_mds_saldo$df.residual

dispersion_gamma_mds

# Comparación de modelos para saldo_total
comparacion_saldo <- bind_rows(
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
    subtitle = "GLM Gamma clásico vs GLM Gamma con coordenadas MDS",
    x = "Modelo",
    y = expression(R^2)
  ) +
  theme_minimal()


# 9. GLM clásico y GLM MDS por grupos ------------------------------------------

# Reconstruimos los objetos base para asegurarnos de que ambos tengan
# perfil_ocupacion_nomina

df_saldo <- df_limpio |>
  mutate(
    across(where(is.logical), as.factor),
    across(where(is.character), as.factor)
  )

coord_saldo <- coord_clientes_3d |>
  mutate(
    across(where(is.logical), as.factor),
    across(where(is.character), as.factor)
  )

# Verificación rápida
"perfil_ocupacion_nomina" %in% names(df_saldo)
"perfil_ocupacion_nomina" %in% names(coord_saldo)

# Grupos con al menos 50 observaciones
grupos_validos <- coord_saldo |>
  count(perfil_ocupacion_nomina) |>
  filter(n >= 1) |>
  pull(perfil_ocupacion_nomina)


ajustar_glm_por_grupo <- function(nombre_grupo) {
  
  datos_grupo <- df_saldo |>
    filter(.data$perfil_ocupacion_nomina == nombre_grupo)
  
  coord_grupo <- coord_saldo |>
    filter(.data$perfil_ocupacion_nomina == nombre_grupo)
  
  if (nrow(datos_grupo) < 50 || nrow(coord_grupo) < 50) {
    return(tibble(
      grupo = nombre_grupo,
      modelo = c("GLM Gamma clásico", "GLM Gamma con MDS"),
      RMSE = NA_real_,
      MAE = NA_real_,
      R2 = NA_real_,
      nota = "Grupo con pocas observaciones"
    ))
  }
  
  # GLM clásico por grupo
  idx_train_g <- sample(
    seq_len(nrow(datos_grupo)),
    size = floor(0.7 * nrow(datos_grupo))
  )
  
  train_g <- datos_grupo[idx_train_g, ]
  test_g  <- datos_grupo[-idx_train_g, ]
  
  modelo_g <- glm(
    saldo_total ~
      edad +
      ingreso_mensual_mxn +
      es_hey_pro +
      score_buro +
      dias_desde_ultimo_login +
      usa_hey_shop +
      num_productos_activos +
      limite_credito_total +
      utilizacion_promedio +
      n_transacciones +
      ticket_promedio +
      cashback_total,
    data = train_g,
    family = Gamma(link = "log")
  )
  
  pred_g <- predict(modelo_g, newdata = test_g, type = "response")
  
  met_g <- metricas_regresion(test_g$saldo_total, pred_g) |>
    mutate(
      grupo = nombre_grupo,
      modelo = "GLM Gamma clásico",
      nota = NA_character_
    )
  
  # GLM Gamma con MDS por grupo
  idx_train_mds_g <- sample(
    seq_len(nrow(coord_grupo)),
    size = floor(0.7 * nrow(coord_grupo))
  )
  
  train_mds_g <- coord_grupo[idx_train_mds_g, ]
  test_mds_g  <- coord_grupo[-idx_train_mds_g, ]
  
  modelo_mds_g <- glm(
    saldo_total ~ Dim1 + Dim2 + Dim3,
    data = train_mds_g,
    family = Gamma(link = "log")
  )
  
  pred_mds_g <- predict(
    modelo_mds_g,
    newdata = test_mds_g,
    type = "response"
  )
  
  met_mds_g <- metricas_regresion(test_mds_g$saldo_total, pred_mds_g) |>
    mutate(
      grupo = nombre_grupo,
      modelo = "GLM Gamma con MDS",
      nota = NA_character_
    )
  
  bind_rows(met_g, met_mds_g) |>
    select(grupo, modelo, RMSE, MAE, R2, nota)
}


resultados_glm_por_grupo <- map_dfr(
  grupos_validos,
  ajustar_glm_por_grupo
)

resultados_glm_por_grupo

# Separación por grupo laboral --------------------------------------------

df_saldo <- df_saldo |>
  mutate(
    grupo_laboral = case_when(
      ocupacion_simplificada == "Empleado" ~ "Empleado",
      ocupacion_simplificada %in% c(
        "Independiente/Empresario",
        "No laboral activo"
      ) ~ "No empleado",
      TRUE ~ "Otro"
    )
  )

coord_saldo <- coord_saldo |>
  mutate(
    grupo_laboral = case_when(
      ocupacion_simplificada == "Empleado" ~ "Empleado",
      ocupacion_simplificada %in% c(
        "Independiente/Empresario",
        "No laboral activo"
      ) ~ "No empleado",
      TRUE ~ "Otro"
    )
  )


# MDS para empleados ------------------------------------------------------

datos_empleados_mds <- coord_saldo |>
  filter(grupo_laboral == "Empleado") |>
  select(saldo_total, Dim1, Dim2, Dim3) |>
  drop_na() |>
  filter(saldo_total > 0)

idx_train_emp <- sample(
  seq_len(nrow(datos_empleados_mds)),
  size = floor(0.7 * nrow(datos_empleados_mds))
)

train_emp <- datos_empleados_mds[idx_train_emp, ]
test_emp  <- datos_empleados_mds[-idx_train_emp, ]

modelo_empleados_mds <- glm(
  saldo_total ~ Dim1 + Dim2 + Dim3,
  data = train_emp,
  family = Gamma(link = "log"),
  control = glm.control(maxit = 100)
)

pred_emp <- predict(
  modelo_empleados_mds,
  newdata = test_emp,
  type = "response"
)

metricas_empleados_mds <- metricas_regresion(
  real = test_emp$saldo_total,
  pred = pred_emp
) |>
  mutate(
    grupo = "Empleado",
    modelo = "GLM Gamma con MDS"
  )

metricas_empleados_mds


# Modelo no emleados ------------------------------------------------------

datos_no_empleados <- df_saldo |>
  filter(grupo_laboral == "No empleado") |>
  select(
    saldo_total,
    edad,
    ingreso_mensual_mxn,
    es_hey_pro,
    score_buro,
    dias_desde_ultimo_login,
    usa_hey_shop,
    num_productos_activos,
    limite_credito_total,
    utilizacion_promedio,
    n_transacciones,
    ticket_promedio,
    cashback_total
  ) |>
  mutate(
    across(where(is.numeric), ~if_else(is.infinite(.x), NA_real_, .x))
  ) |>
  drop_na() |>
  filter(saldo_total > 0)

idx_train_no_emp <- sample(
  seq_len(nrow(datos_no_empleados)),
  size = floor(0.7 * nrow(datos_no_empleados))
)

train_no_emp <- datos_no_empleados[idx_train_no_emp, ]
test_no_emp  <- datos_no_empleados[-idx_train_no_emp, ]

modelo_no_empleados_clasico <- glm(
  saldo_total ~
    edad +
    ingreso_mensual_mxn +
    es_hey_pro +
    score_buro +
    dias_desde_ultimo_login +
    usa_hey_shop +
    num_productos_activos +
    limite_credito_total +
    utilizacion_promedio +
    n_transacciones +
    ticket_promedio +
    cashback_total,
  data = train_no_emp,
  family = Gamma(link = "log"),
  control = glm.control(maxit = 100)
)

pred_no_emp <- predict(
  modelo_no_empleados_clasico,
  newdata = test_no_emp,
  type = "response"
)

metricas_no_empleados_clasico <- metricas_regresion(
  real = test_no_emp$saldo_total,
  pred = pred_no_emp
) |>
  mutate(
    grupo = "No empleado",
    modelo = "GLM Gamma clásico"
  )

metricas_no_empleados_clasico


# Comparación final -------------------------------------------------------

comparacion_modelos_segmentados <- bind_rows(
  metricas_empleados_mds,
  metricas_no_empleados_clasico
) |>
  select(grupo, modelo, RMSE, MAE, R2)

comparacion_modelos_segmentados
# ==============================================================================
# Fin del script limpio
# ==============================================================================
