
# =============================================================================
# Sesión Práctica 5: Cálculo e interpretación de la evapotranspiración
# =============================================================================
#
# En esta práctica se reutilizan las bases meteorológicas previamente sometidas
# a control de calidad:
#
#   - datos_limpios.xlsx      = Maracay
#   - datos_limpios_2.xlsx    = Santiago de Chile
#
# Se calcularán:
#   1. Presión de vapor y déficit de presión de vapor.
#   2. Radiación extraterrestre y radiación de cielo despejado.
#   3. Radiación neta.
#   4. ETo mediante FAO Penman-Monteith.
#   5. ETo mediante Hargreaves-Samani.
#   6. Componentes radiativo y aerodinámico de Penman-Monteith.
#   7. ETc mediante una curva didáctica de Kc.
#   8. ETr para un escenario didáctico de estrés hídrico.
#   9. Resúmenes, gráficos y exportación de resultados.


# 0. Cargamos los paquetes ----------------------------------------------------------------

library(tidyverse)
library(lubridate)
library(openxlsx)

# 1. creamos las carpetas para los resultados y gráficos  -------------------------------------------------------

dir.create("resultados", showWarnings = FALSE)
dir.create("graficos", showWarnings = FALSE)


# 2. Importamos los datos de las prácticas anteriores ------------------------
# Asegúrese de haber guardado los datos en su directorio de trabajo 

datos_maracay <- openxlsx::read.xlsx(
  "datos_limpios.xlsx"
)

datos_santiago <- openxlsx::read.xlsx(
  "datos_limpios_2.xlsx"
)


# 3. Función para convertir la fecha -----------------------------------------

convertir_fecha <- function(x) {

  if (inherits(x, "Date")) {
    return(x)
  }

  if (inherits(x, c("POSIXct", "POSIXt"))) {
    return(as.Date(x))
  }

  if (is.numeric(x)) {
    return(as.Date(x, origin = "1899-12-30"))
  }

  fecha_convertida <- suppressWarnings(
    lubridate::ymd(as.character(x))
  )

  if (all(is.na(fecha_convertida))) {
    stop(
      "No fue posible convertir la columna fecha. ",
      "Revise el formato de la fecha en los archivos Excel."
    )
  }

  as.Date(fecha_convertida)
}


# 4. Verificamos las columnas necesarias -------------------------------------

columnas_requeridas <- c(
  "fecha",
  "T_media",
  "T_max",
  "T_min",
  "Precipitacion",
  "HR",
  "Viento",
  "Radiacion"
)

verificar_columnas <- function(datos, nombre_archivo) {

  faltantes <- setdiff(
    columnas_requeridas,
    names(datos)
  )

  if (length(faltantes) > 0) {
    stop(
      paste0(
        "En ", nombre_archivo,
        " faltan las siguientes columnas: ",
        paste(faltantes, collapse = ", ")
      )
    )
  }
}


verificar_columnas(
  datos_maracay,
  "datos_limpios(2).xlsx"
)

verificar_columnas(
  datos_santiago,
  "datos_limpios_2(1).xlsx"
)


# 5. Identificamos los sitios -------------------------------------------------

# Cambie los nombres y coordenadas de acuerdo a su sitio de interes 
# Las coordenadas y altitudes se emplean para calcular la radiación
# extraterrestre, la radiación de cielo despejado y la presión atmosférica.

datos_maracay <- datos_maracay |>
  mutate(
    fecha = convertir_fecha(fecha),
    Sitio = "Maracay",
    Zona = "Tropical",
    latitud = 10.2469,
    longitud = -67.5958,
    altitud_m = 436
  )


datos_santiago <- datos_santiago |>
  mutate(
    fecha = convertir_fecha(fecha),
    Sitio = "Santiago",
    Zona = "Mediterránea",
    latitud = -33.4489,
    longitud = -70.6693,
    altitud_m = 520
  )


# Unimos las dos localidades
datos <- bind_rows(
  datos_maracay,
  datos_santiago
) |>
  arrange(
    Sitio,
    fecha
  ) |>
  relocate(
    fecha,
    Sitio,
    Zona,
    latitud,
    longitud,
    altitud_m
  )


# 6. Realizamos un resumen estadístico básico ---------------------------------------------------------

resumen_inicial <- datos |>
  group_by(
    Sitio,
    Zona
  ) |>
  summarise(
    fecha_inicial = min(fecha, na.rm = TRUE),
    fecha_final = max(fecha, na.rm = TRUE),
    registros = n(),
    T_media = mean(T_media, na.rm = TRUE),
    HR_media = mean(HR, na.rm = TRUE),
    viento_medio = mean(Viento, na.rm = TRUE),
    radiacion_media = mean(Radiacion, na.rm = TRUE),
    precipitacion_total = sum(Precipitacion, na.rm = TRUE),
    .groups = "drop"
  )

print(resumen_inicial)


# 7. Creamos las variables temporales y geográficas --------------------------------------

meses_es <- c(
  "Ene", "Feb", "Mar", "Abr",
  "May", "Jun", "Jul", "Ago",
  "Sep", "Oct", "Nov", "Dic"
)

datos_eto <- datos |>
  mutate(
    dia_juliano = lubridate::yday(fecha),
    mes_num = lubridate::month(fecha),
    mes = factor(
      meses_es[mes_num],
      levels = meses_es
    ),

    # Latitud en radianes
    latitud_rad = latitud * pi / 180
  )


# 8. Calculamos la presión de vapor y el déficit de presión de vapor --------------------------

datos_eto <- datos_eto |>
  mutate(
    # Presión de vapor de saturación a Tmax, kPa
    es_Tmax =
      0.6108 *
      exp(
        (17.27 * T_max) /
          (T_max + 237.3)
      ),

    # Presión de vapor de saturación a Tmin, kPa
    es_Tmin =
      0.6108 *
      exp(
        (17.27 * T_min) /
          (T_min + 237.3)
      ),

    # Presión de vapor de saturación media, kPa
    es =
      (es_Tmax + es_Tmin) / 2,

    # Presión real de vapor, kPa
    # Aproximación basada en la humedad relativa media diaria.
    ea =
      es * HR / 100,

    # Déficit de presión de vapor, kPa
    DPV =
      pmax(
        es - ea,
        0
      )
  )


# 9. Calculamos la pendiente de la curva y constante psicrométrica -------------------------

datos_eto <- datos_eto |>
  mutate(
    # Presión de vapor de saturación a temperatura media
    es_Tmedia =
      0.6108 *
      exp(
        (17.27 * T_media) /
          (T_media + 237.3)
      ),

    # Pendiente de la curva de presión de vapor, kPa/°C
    Delta =
      4098 * es_Tmedia /
      ((T_media + 237.3)^2),

    # Presión atmosférica estimada según altitud, kPa
    Presion_atmosferica =
      101.3 *
      (
        (293 - 0.0065 * altitud_m) /
          293
      )^5.26,

    # Constante psicrométrica, kPa/°C
    gamma =
      0.000665 *
      Presion_atmosferica
  )


# 10. Radiación extraterrestre ------------------------------------------------

datos_eto <- datos_eto |>
  mutate(
    # Constante solar, MJ m-2 min-1
    Gsc = 0.0820,

    # Distancia relativa Tierra-Sol
    dr =
      1 +
      0.033 *
      cos(
        2 * pi *
          dia_juliano / 365
      ),

    # Declinación solar
    declinacion_solar =
      0.409 *
      sin(
        2 * pi *
          dia_juliano / 365 -
          1.39
      ),

    # Argumento del ángulo horario
    argumento_ws =
      -tan(latitud_rad) *
      tan(declinacion_solar),

    # Evitar valores fuera del dominio de acos()
    argumento_ws =
      pmin(
        pmax(argumento_ws, -1),
        1
      ),

    # Ángulo horario al atardecer
    ws =
      acos(argumento_ws),

    # Radiación extraterrestre, MJ/m²/día
    Ra =
      (24 * 60 / pi) *
      Gsc *
      dr *
      (
        ws *
          sin(latitud_rad) *
          sin(declinacion_solar) +
          cos(latitud_rad) *
          cos(declinacion_solar) *
          sin(ws)
      )
  )


# 11. Radiación de cielo despejado y radiación neta --------------------------
#
# En esta práctica no se descarga nuevamente Rso.
# Se calcula a partir de Ra y de la altitud mediante la expresión FAO-56.

datos_eto <- datos_eto |>
  mutate(
    # Radiación solar global observada, MJ/m²/día
    Rs = Radiacion,

    # Radiación de cielo despejado, MJ/m²/día
    Rso =
      (0.75 + 2e-5 * altitud_m) *
      Ra,

    # Albedo del cultivo de referencia
    albedo = 0.23,

    # Radiación neta de onda corta, MJ/m²/día
    Rns =
      (1 - albedo) *
      Rs,

    # Temperaturas en Kelvin
    Tmax_K =
      T_max + 273.16,

    Tmin_K =
      T_min + 273.16,

    # Relación entre radiación observada y radiación de cielo despejado
    Rs_Rso =
      if_else(
        Rso > 0,
        Rs / Rso,
        NA_real_
      ),

    # Límite recomendado para evitar valores poco plausibles
    Rs_Rso =
      pmin(
        pmax(Rs_Rso, 0.30),
        1
      ),

    # Constante de Stefan-Boltzmann
    sigma =
      4.903e-9,

    # Radiación neta de onda larga, MJ/m²/día
    Rnl =
      sigma *
      (
        (Tmax_K^4 + Tmin_K^4) /
          2
      ) *
      (
        0.34 -
          0.14 *
          sqrt(pmax(ea, 0))
      ) *
      (
        1.35 *
          Rs_Rso -
          0.35
      ),

    # Radiación neta total, MJ/m²/día
    Rn =
      Rns - Rnl,

    # Para datos diarios se aproxima G = 0
    G = 0
  )


# 12. ETo MEDIANTE FAO PENMAN-MONTEITH ---------------------------------------

datos_eto <- datos_eto |>
  mutate(
    # Denominador común de la ecuación
    denominador_PM =
      Delta +
      gamma *
      (
        1 +
          0.34 *
          Viento
      ),

    # Componente radiativo, mm/día
    ETo_radiativa =
      (
        0.408 *
          Delta *
          (Rn - G)
      ) /
      denominador_PM,

    # Componente aerodinámico, mm/día
    ETo_aerodinamica =
      (
        gamma *
          (900 / (T_media + 273)) *
          Viento *
          DPV
      ) /
      denominador_PM,

    # ETo total, mm/día
    ETo_PM =
      ETo_radiativa +
      ETo_aerodinamica,

    # Evitamos valores negativos
    ETo_PM =
      pmax(ETo_PM, 0)
  )


# 13. ETo mediante Hargreaves-Samani -----------------------------------------

datos_eto <- datos_eto |>
  mutate(
    # ETo Hargreaves-Samani, mm/día
    ETo_HS =
      0.0023 *
      (T_media + 17.8) *
      sqrt(
        pmax(
          T_max - T_min,
          0
        )
      ) *
      Ra,

    ETo_HS =
      pmax(ETo_HS, 0)
  )


# 14. Calculamos ETc -----------------------------------------
#
# Se utiliza una curva Kc didáctica para un cultivo hipotético de 120 días.
# Los valores pueden modificarse según el cultivo seleccionado.

fecha_inicio_ciclo <- as.Date("2024-09-01")

Kc_inicial <- 0.45
Kc_medio   <- 1.15
Kc_final   <- 0.75


calcular_Kc <- function(fecha) {

  dia_ciclo <-
    as.integer(
      fecha -
        fecha_inicio_ciclo
    ) + 1

  case_when(
    dia_ciclo < 1 |
      dia_ciclo > 120 ~
      NA_real_,

    # Etapa inicial: 20 días
    dia_ciclo <= 20 ~
      Kc_inicial,

    # Etapa de desarrollo: 30 días
    dia_ciclo <= 50 ~
      Kc_inicial +
      (
        dia_ciclo - 20
      ) *
      (
        Kc_medio -
          Kc_inicial
      ) / 30,

    # Mitad del ciclo: 40 días
    dia_ciclo <= 90 ~
      Kc_medio,

    # Etapa final: 30 días
    dia_ciclo <= 120 ~
      Kc_medio -
      (
        dia_ciclo - 90
      ) *
      (
        Kc_medio -
          Kc_final
      ) / 30
  )
}


datos_eto <- datos_eto |>
  mutate(
    # Día transcurrido desde el inicio del cultivo
    dia_ciclo =
      as.integer(
        fecha - fecha_inicio_ciclo
      ) + 1,
    
    # Coeficiente de cultivo
    Kc =
      calcular_Kc(fecha),
    
    # Evapotranspiración del cultivo
    ETc =
      Kc * ETo_PM
  )



# 15. Resumen general ---------------------------------------------------------

resumen_general <- datos_eto |>
  group_by(
    Sitio,
    Zona
  ) |>
  summarise(
    ETo_PM_media =
      mean(ETo_PM, na.rm = TRUE),

    ETo_PM_maxima =
      max(ETo_PM, na.rm = TRUE),

    ETo_HS_media =
      mean(ETo_HS, na.rm = TRUE),

    componente_radiativo =
      mean(ETo_radiativa, na.rm = TRUE),

    componente_aerodinamico =
      mean(ETo_aerodinamica, na.rm = TRUE),

    DPV_medio =
      mean(DPV, na.rm = TRUE),

    Rn_media =
      mean(Rn, na.rm = TRUE),

    precipitacion_total =
      sum(Precipitacion, na.rm = TRUE),

    .groups = "drop"
  )

print(resumen_general)


# 16. Resumen mensual ---------------------------------------------------------

resumen_mensual <- datos_eto |>
  group_by(
    Sitio,
    mes_num,
    mes
  ) |>
  summarise(
    ETo_PM =
      mean(ETo_PM, na.rm = TRUE),

    ETo_HS =
      mean(ETo_HS, na.rm = TRUE),

    ETo_radiativa =
      mean(ETo_radiativa, na.rm = TRUE),

    ETo_aerodinamica =
      mean(ETo_aerodinamica, na.rm = TRUE),

    DPV =
      mean(DPV, na.rm = TRUE),

    Rn =
      mean(Rn, na.rm = TRUE),

    Precipitacion =
      sum(Precipitacion, na.rm = TRUE),

    .groups = "drop"
  ) |>
  arrange(
    Sitio,
    mes_num
  )

print(resumen_mensual)

# 17. Comparamos los métodos ----------------------------------------------

metricas_metodos <- datos_eto |>
  group_by(Sitio) |>
  summarise(
    sesgo_HS_menos_PM =
      mean(
        ETo_HS -
          ETo_PM,
        na.rm = TRUE
      ),

    MAE =
      mean(
        abs(
          ETo_HS -
            ETo_PM
        ),
        na.rm = TRUE
      ),

    RMSE =
      sqrt(
        mean(
          (
            ETo_HS -
              ETo_PM
          )^2,
          na.rm = TRUE
        )
      ),

    R2 =
      cor(
        ETo_PM,
        ETo_HS,
        use = "complete.obs"
      )^2,

    .groups = "drop"
  )

print(metricas_metodos)


# 18. Resumen del ciclo de cultivo ------------------------------------------

resumen_ciclo <- datos_eto |>
  filter(
    !is.na(ETc)
  ) |>
  group_by(Sitio) |>
  summarise(
    inicio_ciclo =
      min(fecha),

    final_ciclo =
      max(fecha),

    ETo_acumulada =
      sum(ETo_PM, na.rm = TRUE),

    ETc_acumulada =
      sum(ETc, na.rm = TRUE),

    .groups = "drop"
  )

print(resumen_ciclo)


# 19. Gráficos ---------------------------------------------------------------

# 19.1 ETo diaria -------------------------------------------------------------

grafico_eto_diaria <- ggplot(
  datos_eto,
  aes(
    x = fecha,
    y = ETo_PM,
    color = Sitio
  )
) +
  geom_line(
    linewidth = 0.8
  ) +
  labs(
    title = "Evapotranspiración de referencia diaria",
    subtitle = "Método FAO Penman-Monteith",
    x = "Fecha",
    y = "ETo (mm/día)",
    color = "Sitio"
  ) +
  theme_bw(
    base_size = 13
  )

print(grafico_eto_diaria)

ggsave(
  "graficos/01_eto_diaria.png",
  grafico_eto_diaria,
  width = 11,
  height = 6,
  dpi = 300
)


# 19.2 ETo mensual ------------------------------------------------------------

grafico_eto_mensual <- ggplot(
  resumen_mensual,
  aes(
    x = mes,
    y = ETo_PM,
    fill = Sitio
  )
) +
  geom_col(
    position = "dodge"
  ) +
  labs(
    title = "ETo promedio mensual",
    x = "Mes",
    y = "ETo promedio (mm/día)",
    fill = "Sitio"
  ) +
  theme_minimal(
    base_size = 13
  )

print(grafico_eto_mensual)

ggsave(
  "graficos/02_eto_mensual.png",
  grafico_eto_mensual,
  width = 10,
  height = 6,
  dpi = 300
)


# 19.3 Componentes de Penman-Monteith ----------------------------------------

componentes_mensuales <- resumen_mensual |>
  select(
    Sitio,
    mes,
    ETo_radiativa,
    ETo_aerodinamica
  ) |>
  pivot_longer(
    cols = c(
      ETo_radiativa,
      ETo_aerodinamica
    ),
    names_to = "Componente",
    values_to = "ETo"
  ) |>
  mutate(
    Componente =
      recode(
        Componente,
        ETo_radiativa =
          "Componente radiativo",
        ETo_aerodinamica =
          "Componente aerodinámico"
      )
  )


grafico_componentes <- ggplot(
  componentes_mensuales,
  aes(
    x = mes,
    y = ETo,
    fill = Componente
  )
) +
  geom_col() +
  facet_wrap(
    ~ Sitio,
    ncol = 1
  ) +
  labs(
    title = "Partición de la ETo FAO Penman-Monteith",
    x = "Mes",
    y = "ETo promedio (mm/día)",
    fill = "Componente"
  ) +
  theme_minimal(
    base_size = 13
  )

print(grafico_componentes)

ggsave(
  "graficos/03_componentes_eto.png",
  grafico_componentes,
  width = 10,
  height = 8,
  dpi = 300
)


# 19.4 Comparación Penman-Monteith y Hargreaves-Samani -----------------------

metodos_mensuales <- resumen_mensual |>
  select(
    Sitio,
    mes,
    ETo_PM,
    ETo_HS
  ) |>
  pivot_longer(
    cols = c(
      ETo_PM,
      ETo_HS
    ),
    names_to = "Metodo",
    values_to = "ETo"
  ) |>
  mutate(
    Metodo = recode(
      Metodo,
      ETo_PM = "Penman-Monteith",
      ETo_HS = "Hargreaves-Samani"
    )
  )

grafico_metodos <- ggplot(
  metodos_mensuales,
  aes(
    x = mes,
    y = ETo,
    color = Metodo,
    group = Metodo
  )
) +
  geom_line(
    linewidth = 1
  ) +
  geom_point(
    size = 2
  ) +
  facet_wrap(
    ~ Sitio,
    ncol = 1
  ) +
  labs(
    title = "Comparación mensual de los métodos de ETo",
    x = "Mes",
    y = "ETo promedio (mm/día)",
    color = "Método"
  ) +
  theme_bw(
    base_size = 13
  )

print(grafico_metodos)

ggsave(
  "graficos/04_comparacion_metodos.png",
  grafico_metodos,
  width = 8,
  height = 7,
  dpi = 300
)


# 19.5 ETo y ETc ---------------------------------

datos_ciclo <- datos_eto |>
  filter(
    dia_ciclo >= 1,
    dia_ciclo <= 120
  )

# 19.5.1 Grafico de evolucion del Kc --------------------

grafico_kc <- datos_ciclo |>
  distinct(
    dia_ciclo,
    Kc
  ) |>
  ggplot(
    aes(
      x = dia_ciclo,
      y = Kc
    )
  ) +
  geom_line(
    linewidth = 1
  ) +
  geom_vline(
    xintercept = c(
      20,
      50,
      90
    ),
    linetype = "dashed"
  ) +
  annotate(
    "text",
    x = 10,
    y = 1.25,
    label = "Inicial"
  ) +
  annotate(
    "text",
    x = 35,
    y = 1.25,
    label = "Desarrollo"
  ) +
  annotate(
    "text",
    x = 70,
    y = 1.25,
    label = "Media"
  ) +
  annotate(
    "text",
    x = 105,
    y = 1.25,
    label = "Final"
  ) +
  labs(
    title = "Variación del coeficiente de cultivo",
    subtitle = "Curva didáctica de Kc durante un ciclo de 120 días",
    x = "Día del ciclo",
    y = "Coeficiente de cultivo (Kc)"
  ) +
  scale_x_continuous(
    breaks = seq(
      0,
      120,
      by = 10
    )
  ) +
  theme_bw(
    base_size = 13
  )

print(grafico_kc)


ggsave(
  "graficos/evolucion_Kc.png",
  grafico_kc,
  width = 10,
  height = 8,
  dpi = 300
)

# 19.5.2 Grafico comparativo ETo y ETc ------------------

datos_ciclo_largo <- datos_ciclo |>
  select(
    Sitio,
    dia_ciclo,
    ETo_PM,
    ETc
  ) |>
  pivot_longer(
    cols = c(
      ETo_PM,
      ETc
    ),
    names_to = "Variable",
    values_to = "Evapotranspiracion"
  ) |>
  mutate(
    Variable =
      recode(
        Variable,
        ETo_PM = "ETo de referencia",
        ETc = "ETc del cultivo"
      )
  )

grafico_etc <- ggplot(
  datos_ciclo_largo,
  aes(
    x = dia_ciclo,
    y = Evapotranspiracion,
    color = Variable
  )
) +
  geom_line(
    linewidth = 0.9
  ) +
  geom_vline(
    xintercept = c(
      20,
      50,
      90
    ),
    linetype = "dashed",
    alpha = 0.6
  ) +
  facet_wrap(
    ~ Sitio,
    ncol = 1
  ) +
  labs(
    title = "Efecto del coeficiente de cultivo sobre la evapotranspiración",
    subtitle = "Comparación entre la ETo de referencia y la ETc durante el ciclo",
    x = "Día del ciclo",
    y = "Evapotranspiración (mm/día)",
    color = NULL
  ) +
  scale_x_continuous(
    breaks = seq(
      0,
      120,
      by = 10
    )
  ) +
  theme_bw(
    base_size = 13
  )

print(grafico_etc)

ggsave(
  "graficos/06_eto_etc_ciclo.png",
  grafico_etc,
  width = 10,
  height = 8,
  dpi = 300
)


# 20. EXPORTAMOS LOS RESULTADOS ----------------------------------------------

openxlsx::write.xlsx(
  list(
    datos_diarios =
      datos_eto,

    resumen_inicial =
      resumen_inicial,

    resumen_general =
      resumen_general,

    resumen_mensual =
      resumen_mensual,

    comparacion_metodos =
      metricas_metodos,

    resumen_ciclo =
      resumen_ciclo
  ),
  file =
    "resultados/resultados_practica_evapotranspiracion.xlsx",
  overwrite = TRUE
)


readr::write_csv(
  datos_eto,
  "resultados/datos_diarios_evapotranspiracion.csv"
)

