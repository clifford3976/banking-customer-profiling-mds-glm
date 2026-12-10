library(tidyverse)
library(cluster)
library(smacof)
library(ggrepel)
library(forcats)
library(patchwork)

df <- read_csv("master.csv", show_col_types = FALSE)

df_limpio <- df |> 
  mutate(
    utilizacion_promedio = replace_na(utilizacion_promedio, 0)
  )  |>
  drop_na(
    estado,
    ciudad,
    satisfaccion_1_10
  )

glimpse(df_limpio)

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

vars_id_contexto <- c(
  "user_id",
  "estado",
  "ciudad",
  "satisfaccion_1_10"
)

df_banco <- df_limpio |>
  select(-all_of(vars_chatbot))

glimpse(df_banco)

df_banco |>
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "faltantes"
  ) %>%
  arrange(desc(faltantes))

# MDS de clientes

set.seed(123)

n_muestra <- 2500

df_clientes_mds <- df_banco |>
  sample_n(min(n_muestra, nrow(df_banco)))

X_clientes <- df_clientes_mds |> 
  select(
    -all_of(vars_id_contexto)
  ) |> 
  mutate(
    across(where(is.logical), as.factor),
    across(where(is.character), as.factor)
  )

glimpse(X_clientes)

dist_clientes <- daisy(
  X_clientes,
  metric = "gower"
)

mds_clientes <- mds(
  delta = dist_clientes,
  ndim = 3,
  type = "ordinal"
)

mds_clientes$stress

coord_clientes_3d <- as.data.frame(mds_clientes$conf) %>%
  rename(
    Dim1 = D1,
    Dim2 = D2,
    Dim3 = D3
  ) %>%
  bind_cols(
    df_clientes_mds %>%
      select(
        user_id,
        estado,
        ciudad,
        sexo,
        nivel_educativo,
        ocupacion,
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

stress_dimensiones <- map_dfr(2:5, function(k) {
  
  modelo <- mds(
    delta = dist_clientes,
    ndim = k,
    type = "ordinal"
  )
  
  tibble(
    dimensiones = k,
    stress = modelo$stress
  )
})

stress_dimensiones

ggplot(stress_dimensiones, aes(x = dimensiones, y = stress)) +
  geom_line() +
  geom_point(size = 3) +
  scale_x_continuous(breaks = 2:5) +
  labs(
    title = "Stress del MDS según número de dimensiones",
    subtitle = "Evaluación de la calidad de representación",
    x = "Número de dimensiones",
    y = "Stress"
  ) +
  theme_minimal()

# Gráfico 3d

library(plotly)
library(viridisLite)

plot_ly(
  data = coord_clientes_3d,
  x = ~Dim1,
  y = ~Dim2,
  z = ~Dim3,
  color = ~num_productos_activos,
  colors = viridis(100),
  type = "scatter3d",
  mode = "markers",
  marker = list(
    size = 3,
    opacity = 0.65
  ),
  text = ~paste(
    "Usuario:", user_id,
    "<br>Estado:", estado,
    "<br>Ocupación:", ocupacion,
    "<br>Productos activos:", num_productos_activos,
    "<br>Ingreso:", ingreso_mensual_mxn,
    "<br>Satisfacción:", satisfaccion_1_10
  )
) %>%
  layout(
    title = "MDS 3D de clientes bancarios",
    scene = list(
      xaxis = list(title = "Dimensión 1"),
      yaxis = list(title = "Dimensión 2"),
      zaxis = list(title = "Dimensión 3")
    )
  )


#El MDS en dos dimensiones resultó demasiado limitado para representar adecuadamente la 
#estructura de similitud entre clientes. Al pasar a tres dimensiones, el stress disminuyó
# de 0.2834 a 0.2118, una reducción relativa de aproximadamente 25.3%. Por ello, se 
# decidió conservar la solución tridimensional como representación principal, 
# reconociendo que el análisis tiene un carácter exploratorio y que la complejidad de los
# datos impide una representación perfectamente fiel en pocas dimensiones.

vars_num <- coord_clientes_3d %>%
  select(
    ingreso_mensual_mxn,
    satisfaccion_1_10,
    num_productos_activos,
    saldo_total,
    limite_credito_total,
    utilizacion_promedio,
    n_transacciones,
    monto_total,
    ticket_promedio,
    monto_maximo
  )

cor_dimensiones <- coord_clientes_3d %>%
  select(Dim1, Dim2, Dim3) %>%
  bind_cols(vars_num) %>%
  cor(
    method = "spearman",
    use = "pairwise.complete.obs"
  )

cor_dimensiones_vars <- cor_dimensiones[c("Dim1", "Dim2", "Dim3"),
                                        colnames(vars_num)] %>%
  as.data.frame() %>%
  rownames_to_column("dimension") %>%
  pivot_longer(
    cols = -dimension,
    names_to = "variable",
    values_to = "correlacion"
  ) %>%
  mutate(abs_correlacion = abs(correlacion)) %>%
  arrange(dimension, desc(abs_correlacion))

cor_dimensiones_vars

cor_dimensiones_vars %>%
  group_by(dimension) %>%
  slice_max(abs_correlacion, n = 5) %>%
  arrange(dimension, desc(abs_correlacion))


# Gráficas de separación --------------------------------------------------


plot_mds_3d <- function(variable_color, titulo) {
  
  plot_ly(
    data = coord_clientes_3d,
    x = ~Dim1,
    y = ~Dim2,
    z = ~Dim3,
    color = as.formula(paste0("~", variable_color)),
    type = "scatter3d",
    mode = "markers",
    marker = list(
      size = 3,
      opacity = 0.65
    ),
    text = ~paste(
      "Usuario:", user_id,
      "<br>Estado:", estado,
      "<br>Ciudad:", ciudad,
      "<br>Sexo:", sexo,
      "<br>Educación:", nivel_educativo,
      "<br>Ocupación:", ocupacion,
      "<br>Productos activos:", num_productos_activos,
      "<br>Ingreso:", ingreso_mensual_mxn,
      "<br>Saldo:", saldo_total,
      "<br>Crédito:", limite_credito_total,
      "<br>Utilización:", utilizacion_promedio
    )
  ) %>%
    layout(
      title = titulo,
      scene = list(
        xaxis = list(title = "Dimensión 1"),
        yaxis = list(title = "Dimensión 2"),
        zaxis = list(title = "Dimensión 3")
      )
    )
}

plot_mds_3d("sexo", "MDS 3D coloreado por sexo")
plot_mds_3d("nivel_educativo", "MDS 3D coloreado por nivel educativo")
plot_mds_3d("ocupacion", "MDS 3D coloreado por ocupación")
plot_mds_3d("es_hey_pro", "MDS 3D coloreado por Hey Pro")
plot_mds_3d("nomina_domiciliada", "MDS 3D coloreado por nómina domiciliada")
plot_mds_3d("recibe_remesas", "MDS 3D coloreado por recepción de remesas")
plot_mds_3d("usa_hey_shop", "MDS 3D coloreado por uso de Hey Shop")
plot_mds_3d("tiene_seguro", "MDS 3D coloreado por seguro")



# Explorar combinaciones --------------------------------------------------

library(plotly)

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
    marker = list(
      size = 3,
      opacity = 0.65
    ),
    text = ~paste(
      "Usuario:", user_id,
      "<br>Estado:", estado,
      "<br>Ciudad:", ciudad,
      "<br>Sexo:", sexo,
      "<br>Educación:", nivel_educativo,
      "<br>Ocupación:", ocupacion,
      "<br>Nómina:", nomina_domiciliada,
      "<br>Hey Pro:", es_hey_pro,
      "<br>Remesas:", recibe_remesas,
      "<br>Hey Shop:", usa_hey_shop,
      "<br>Seguro:", tiene_seguro,
      "<br>Productos activos:", num_productos_activos
    )
  ) %>%
    layout(
      title = titulo,
      scene = list(
        xaxis = list(title = "Dimensión 1"),
        yaxis = list(title = "Dimensión 2"),
        zaxis = list(title = "Dimensión 3")
      )
    )
}

plot_mds_3d_cat("sexo")
plot_mds_3d_cat("nivel_educativo")
plot_mds_3d_cat("ocupacion")
plot_mds_3d_cat("recibe_remesas")
plot_mds_3d_cat("usa_hey_shop")
plot_mds_3d_cat("tiene_seguro")

coord_clientes_3d <- coord_clientes_3d %>%
  mutate(
    perfil_ocupacion_nomina = paste(ocupacion, nomina_domiciliada, sep = " / Nómina: ")
  )

coord_clientes_3d <- coord_clientes_3d %>%
  mutate(
    ocupacion_simplificada = case_when(
      ocupacion %in% c("Empleado") ~ "Empleado",
      ocupacion %in% c("Independiente", "Empresario") ~ "Independiente/Empresario",
      ocupacion %in% c("Estudiante", "Jubilado", "Desempleado") ~ "No laboral activo",
      TRUE ~ "Otro"
    )
  )

plot_mds_3d_cat(
  "ocupacion_simplificada",
  "MDS 3D coloreado por ocupación simplificada"
)

coord_clientes_3d <- coord_clientes_3d %>%
  mutate(
    perfil_ocupacion_nomina = paste(
      ocupacion_simplificada,
      if_else(nomina_domiciliada, "Con nómina", "Sin nómina"),
      sep = " / "
    )
  )

plot_mds_3d_cat(
  "perfil_ocupacion_nomina",
  "MDS 3D coloreado por ocupación simplificada y nómina"
)


# Conversión de numericas a categoricas -----------------------------------

coord_clientes_3d <- coord_clientes_3d %>%
  mutate(
    ingreso_cat = ntile(ingreso_mensual_mxn, 3),
    saldo_cat = ntile(saldo_total, 3),
    limite_credito_cat = ntile(limite_credito_total, 3),
    transacciones_cat = ntile(n_transacciones, 3),
    monto_total_cat = ntile(monto_total, 3),
    productos_cat = ntile(num_productos_activos, 3)
  ) %>%
  mutate(
    across(
      c(
        ingreso_cat,
        saldo_cat,
        limite_credito_cat,
        transacciones_cat,
        monto_total_cat,
        productos_cat
      ),
      ~factor(
        .x,
        levels = c(1, 2, 3),
        labels = c("Bajo", "Medio", "Alto")
      )
    )
  )

plot_mds_3d_cat("ingreso_cat", "MDS 3D coloreado por nivel de ingreso")
plot_mds_3d_cat("saldo_cat", "MDS 3D coloreado por nivel de saldo")
plot_mds_3d_cat("limite_credito_cat", "MDS 3D coloreado por nivel de crédito")
plot_mds_3d_cat("transacciones_cat", "MDS 3D coloreado por nivel de transacciones")
plot_mds_3d_cat("monto_total_cat", "MDS 3D coloreado por monto total")
plot_mds_3d_cat("productos_cat", "MDS 3D coloreado por productos activos")

# El MDS tridimensional sobre clientes permitió representar la similitud global entre 
# perfiles bancarios usando distancia de Gower. Aunque el stress de la solución en dos 
# dimensiones fue de 0.2834, al aumentar a tres dimensiones disminuyó a 0.2118, lo que 
# representó una mejora importante en la calidad de la configuración. La visualización 
# tridimensional mostró una estructura con agrupamientos o bandas diferenciadas.

# Al colorear el MDS por distintas variables, se observó que variables individuales como
# \texttt{nomina\_domiciliada} y \texttt{es\_hey\_pro} producían separaciones parciales,
# principalmente binarias. Sin embargo, la separación más clara en tres regiones se 
# obtuvo al combinar \texttt{nomina\_domiciliada} con \texttt{ocupacion}. Esto sugiere 
# que la estructura latente de similitud entre clientes está relacionada con la
# interacción entre el perfil laboral del cliente y su nivel de vinculación bancaria 
# formal.