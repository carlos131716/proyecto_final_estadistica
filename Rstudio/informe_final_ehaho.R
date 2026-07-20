# =====================================================================
# INFORME FINAL DE ESTADÍSTICA - ENAHO 2024
# Tema: interrupción de estudios universitarios en jóvenes del Perú
# Paquetes utilizados: readxl, ggplot2 y dplyr
# =====================================================================

# 1. VERIFICAR E INSTALAR LOS PAQUETES NECESARIOS ----------------------
paquetes <- c("readxl", "ggplot2", "dplyr")

for (paquete in paquetes) {
  if (!requireNamespace(paquete, quietly = TRUE)) {
    install.packages(
      paquete,
      dependencies = TRUE,
      type = "binary"
    )
  }
}

library(readxl)
library(ggplot2)
library(dplyr)

# 2. IMPORTAR LA BASE DE DATOS -----------------------------------------
# Aparecerá una ventana. Seleccione:
# base_datos_enaho_2024_solo_datos.xlsx
ruta_base <- file.choose()

base <- read_excel(
  ruta_base,
  sheet = "Datos"
)

# Comprobar dimensiones y duplicados
cat("Número de filas:", nrow(base), "\n")
cat("Número de columnas:", ncol(base), "\n")
cat("Identificadores duplicados:", sum(duplicated(base$id_registro)), "\n")

# 3. LIMPIAR Y PREPARAR LAS VARIABLES ----------------------------------
base <- base %>%
  mutate(
    interrupcion_codigo = as.numeric(interrupcion_codigo),
    edad = as.numeric(edad),
    ingreso_mensual_percapita = as.numeric(ingreso_mensual_percapita),
    factor_expansion_persona = as.numeric(factor_expansion_persona),
    
    # Convertir textos vacíos del motivo en NA
    motivo_no_estudia = trimws(motivo_no_estudia),
    motivo_no_estudia = ifelse(
      is.na(motivo_no_estudia) | motivo_no_estudia == "",
      NA,
      motivo_no_estudia
    ),
    
    grupo_edad = cut(
      edad,
      breaks = c(17, 20, 23, 26, 29),
      labels = c("18-20", "21-23", "24-26", "27-29"),
      include.lowest = TRUE
    ),
    
    pobreza_binaria = ifelse(
      condicion_pobreza == "No pobre",
      "No pobre",
      "Pobre"
    )
  )

# Crear carpetas donde se guardarán los resultados
dir.create("graficos_rstudio", showWarnings = FALSE)
dir.create("tablas_rstudio", showWarnings = FALSE)

# 4. FUNCIÓN PARA EL PORCENTAJE PONDERADO ------------------------------
tabla_ponderada <- function(datos, variable) {
  datos %>%
    filter(
      !is.na({{ variable }}),
      !is.na(interrupcion_codigo),
      !is.na(factor_expansion_persona)
    ) %>%
    group_by({{ variable }}) %>%
    summarise(
      n = n(),
      interrumpieron = sum(interrupcion_codigo == 1),
      poblacion_expandida = sum(factor_expansion_persona),
      porcentaje_ponderado = sum(
        interrupcion_codigo * factor_expansion_persona
      ) / sum(factor_expansion_persona) * 100,
      .groups = "drop"
    )
}

# 5. RESULTADO GENERAL --------------------------------------------------
resultado_general <- base %>%
  summarise(
    registros = n(),
    casos_interrupcion = sum(interrupcion_codigo == 1, na.rm = TRUE),
    porcentaje_muestral = mean(interrupcion_codigo, na.rm = TRUE) * 100,
    porcentaje_ponderado = sum(
      interrupcion_codigo * factor_expansion_persona,
      na.rm = TRUE
    ) / sum(factor_expansion_persona, na.rm = TRUE) * 100,
    poblacion_expandida = sum(factor_expansion_persona, na.rm = TRUE),
    poblacion_interrumpida = sum(
      interrupcion_codigo * factor_expansion_persona,
      na.rm = TRUE
    )
  )

print(resultado_general)

write.csv(
  resultado_general,
  "tablas_rstudio/01_resultado_general.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 6. TABLAS DE FRECUENCIA ----------------------------------------------

# Función que calcula fi, Fi, hi, Hi, hi% y Hi%
frecuencia_completa <- function(datos, variable) {
  datos %>%
    filter(!is.na({{ variable }})) %>%
    count({{ variable }}, name = "fi") %>%
    arrange({{ variable }}) %>%
    mutate(
      Fi = cumsum(fi),
      hi = fi / sum(fi),
      Hi = cumsum(hi),
      hi_porcentaje = hi * 100,
      Hi_porcentaje = Hi * 100
    )
}

frecuencia_interrupcion <- frecuencia_completa(
  base,
  interrupcion_universitaria
)

frecuencia_sexo <- frecuencia_completa(base, sexo)
frecuencia_edad <- frecuencia_completa(base, edad)

print(frecuencia_interrupcion)
print(frecuencia_sexo)
print(frecuencia_edad)

write.csv(
  frecuencia_interrupcion,
  "tablas_rstudio/02_frecuencia_interrupcion.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  frecuencia_sexo,
  "tablas_rstudio/03_frecuencia_sexo.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  frecuencia_edad,
  "tablas_rstudio/04_frecuencia_edad.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 7. TABLAS PONDERADAS --------------------------------------------------
tabla_sexo <- tabla_ponderada(base, sexo)
tabla_area <- tabla_ponderada(base, area)
tabla_pobreza <- tabla_ponderada(base, pobreza_binaria)
tabla_trabajo <- tabla_ponderada(base, trabajo_semana_pasada)
tabla_internet <- tabla_ponderada(base, uso_internet_ultimo_mes)
tabla_edad <- tabla_ponderada(base, grupo_edad)
tabla_departamento <- tabla_ponderada(base, departamento) %>%
  arrange(desc(porcentaje_ponderado))

print(tabla_sexo)
print(tabla_area)
print(tabla_pobreza)
print(tabla_trabajo)
print(tabla_internet)
print(tabla_edad)
print(tabla_departamento)

write.csv(tabla_sexo, "tablas_rstudio/05_tabla_sexo.csv", row.names = FALSE)
write.csv(tabla_area, "tablas_rstudio/06_tabla_area.csv", row.names = FALSE)
write.csv(tabla_pobreza, "tablas_rstudio/07_tabla_pobreza.csv", row.names = FALSE)
write.csv(tabla_trabajo, "tablas_rstudio/08_tabla_trabajo.csv", row.names = FALSE)
write.csv(tabla_internet, "tablas_rstudio/09_tabla_internet.csv", row.names = FALSE)
write.csv(tabla_edad, "tablas_rstudio/10_tabla_edad.csv", row.names = FALSE)
write.csv(
  tabla_departamento,
  "tablas_rstudio/11_tabla_departamento.csv",
  row.names = FALSE
)

# 8. ESTADÍSTICOS DESCRIPTIVOS -----------------------------------------

# Función para calcular la moda
calcular_moda <- function(x) {
  frecuencias <- table(x)
  names(frecuencias)[which.max(frecuencias)]
}

estadisticos <- data.frame(
  estadistico = c(
    "Media",
    "Mediana",
    "Moda",
    "Varianza",
    "Desviación estándar",
    "Coeficiente de variación (%)",
    "Mínimo",
    "Máximo",
    "Q1",
    "Q2",
    "Q3"
  ),
  
  edad = c(
    mean(base$edad, na.rm = TRUE),
    median(base$edad, na.rm = TRUE),
    as.numeric(calcular_moda(base$edad)),
    var(base$edad, na.rm = TRUE),
    sd(base$edad, na.rm = TRUE),
    sd(base$edad, na.rm = TRUE) / mean(base$edad, na.rm = TRUE) * 100,
    min(base$edad, na.rm = TRUE),
    max(base$edad, na.rm = TRUE),
    quantile(base$edad, 0.25, na.rm = TRUE),
    quantile(base$edad, 0.50, na.rm = TRUE),
    quantile(base$edad, 0.75, na.rm = TRUE)
  ),
  
  ingreso_mensual_percapita = c(
    mean(base$ingreso_mensual_percapita, na.rm = TRUE),
    median(base$ingreso_mensual_percapita, na.rm = TRUE),
    as.numeric(calcular_moda(round(base$ingreso_mensual_percapita))),
    var(base$ingreso_mensual_percapita, na.rm = TRUE),
    sd(base$ingreso_mensual_percapita, na.rm = TRUE),
    sd(base$ingreso_mensual_percapita, na.rm = TRUE) /
      mean(base$ingreso_mensual_percapita, na.rm = TRUE) * 100,
    min(base$ingreso_mensual_percapita, na.rm = TRUE),
    max(base$ingreso_mensual_percapita, na.rm = TRUE),
    quantile(base$ingreso_mensual_percapita, 0.25, na.rm = TRUE),
    quantile(base$ingreso_mensual_percapita, 0.50, na.rm = TRUE),
    quantile(base$ingreso_mensual_percapita, 0.75, na.rm = TRUE)
  )
)

print(estadisticos)

write.csv(
  estadisticos,
  "tablas_rstudio/12_estadisticos_descriptivos.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# Deciles
deciles <- data.frame(
  decil = paste0("D", 1:9),
  edad = as.numeric(
    quantile(base$edad, (1:9) / 10, na.rm = TRUE)
  ),
  ingreso = as.numeric(
    quantile(
      base$ingreso_mensual_percapita,
      (1:9) / 10,
      na.rm = TRUE
    )
  )
)

print(deciles)

write.csv(
  deciles,
  "tablas_rstudio/13_deciles.csv",
  row.names = FALSE
)

# 9. ANÁLISIS DE LOS MOTIVOS -------------------------------------------

# Solo se incluyen personas clasificadas con interrupción y con motivo válido.
motivos_validos <- base %>%
  filter(
    interrupcion_codigo == 1,
    !is.na(motivo_no_estudia)
  )

casos_sin_motivo <- base %>%
  filter(
    interrupcion_codigo == 1,
    is.na(motivo_no_estudia)
  ) %>%
  nrow()

cat("Casos con interrupción sin motivo informado:", casos_sin_motivo, "\n")

tabla_motivos <- motivos_validos %>%
  group_by(motivo_no_estudia) %>%
  summarise(
    frecuencia = n(),
    peso = sum(factor_expansion_persona, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    porcentaje_muestral = frecuencia / sum(frecuencia) * 100,
    porcentaje_ponderado = peso / sum(peso) * 100
  ) %>%
  arrange(desc(porcentaje_ponderado))

print(tabla_motivos)

write.csv(
  tabla_motivos,
  "tablas_rstudio/14_tabla_motivos.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 10. PRUEBAS CHI-CUADRADO ---------------------------------------------

prueba_chi <- function(datos, variable, nombre) {
  tabla <- table(
    datos[[variable]],
    datos$interrupcion_codigo,
    useNA = "no"
  )
  
  prueba <- suppressWarnings(chisq.test(tabla))
  n <- sum(tabla)
  k <- min(nrow(tabla) - 1, ncol(tabla) - 1)
  v_cramer <- sqrt(as.numeric(prueba$statistic) / (n * k))
  
  data.frame(
    variable = nombre,
    chi_cuadrado = as.numeric(prueba$statistic),
    grados_libertad = as.numeric(prueba$parameter),
    p_valor = prueba$p.value,
    v_cramer = v_cramer
  )
}

pruebas <- bind_rows(
  prueba_chi(base, "sexo", "Sexo"),
  prueba_chi(base, "area", "Área"),
  prueba_chi(base, "pobreza_binaria", "Pobreza"),
  prueba_chi(base, "trabajo_semana_pasada", "Trabajo"),
  prueba_chi(base, "uso_internet_ultimo_mes", "Internet"),
  prueba_chi(base, "grupo_edad", "Grupo de edad")
)

print(pruebas)

write.csv(
  pruebas,
  "tablas_rstudio/15_pruebas_chi_cuadrado.csv",
  row.names = FALSE
)

# 11. TEMA GENERAL PARA LOS GRÁFICOS -----------------------------------
tema_informe <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold",
      hjust = 0.5,
      color = "#17365D"
    ),
    panel.grid.minor = element_blank()
  )

# 12. GRÁFICOS DE FRECUENCIA DE LA INTERRUPCIÓN ------------------------
# fi  = frecuencia absoluta (cantidad de personas)
# hi  = frecuencia relativa (proporción entre 0 y 1)
# hi% = frecuencia relativa porcentual

# Gráfico de frecuencia absoluta (fi)
grafico_fi_interrupcion <- frecuencia_interrupcion %>%
  ggplot(
    aes(
      x = interrupcion_universitaria,
      y = fi,
      fill = interrupcion_universitaria
    )
  ) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(
    aes(label = paste0("fi = ", fi)),
    vjust = -0.4,
    size = 4.5
  ) +
  scale_fill_manual(values = c("#167783", "#F18721")) +
  scale_y_continuous(limits = c(0, max(frecuencia_interrupcion$fi) * 1.15)) +
  labs(
    title = "Frecuencia absoluta (fi) de la interrupción universitaria",
    subtitle = "fi representa la cantidad de jóvenes en cada categoría",
    x = "Condición",
    y = "Frecuencia absoluta (fi)"
  ) +
  tema_informe

# Mostrarlo en la pestaña Plots de RStudio
print(grafico_fi_interrupcion)

# Guardarlo también como imagen
ggsave(
  "graficos_rstudio/01_frecuencia_absoluta_interrupcion_fi.png",
  grafico_fi_interrupcion,
  width = 8,
  height = 5,
  dpi = 300
)

# Gráfico circular de frecuencia relativa porcentual (hi%)
grafico_pastel <- frecuencia_interrupcion %>%
  ggplot(
    aes(
      x = "",
      y = fi,
      fill = interrupcion_universitaria
    )
  ) +
  geom_col(color = "white") +
  coord_polar(theta = "y") +
  geom_text(
    aes(label = paste0(round(hi_porcentaje, 1), "%")),
    position = position_stack(vjust = 0.5),
    size = 5
  ) +
  scale_fill_manual(values = c("#167783", "#F18721")) +
  labs(
    title = "Frecuencia relativa porcentual (hi%) de la interrupción",
    subtitle = "hi% representa el porcentaje de jóvenes en cada categoría",
    fill = "Condición"
  ) +
  theme_void(base_size = 12)

# Mostrarlo en la pestaña Plots de RStudio
print(grafico_pastel)

ggsave(
  "graficos_rstudio/02_frecuencia_relativa_interrupcion_hi_porcentaje.png",
  grafico_pastel,
  width = 8,
  height = 5,
  dpi = 300
)

# 13. FUNCIÓN PARA GRÁFICOS DE BARRAS PONDERADOS -----------------------
grafico_barras <- function(tabla, variable, titulo, archivo, color) {
  grafico <- ggplot(
    tabla,
    aes(
      x = {{ variable }},
      y = porcentaje_ponderado
    )
  ) +
    geom_col(fill = color, width = 0.65) +
    geom_text(
      aes(label = paste0(round(porcentaje_ponderado, 1), "%")),
      vjust = -0.4,
      size = 4
    ) +
    scale_y_continuous(
      limits = c(0, max(tabla$porcentaje_ponderado) * 1.20)
    ) +
    labs(
      title = titulo,
      x = NULL,
      y = "Interrupción universitaria ponderada (%)"
    ) +
    tema_informe
  
  ggsave(
    file.path("graficos_rstudio", archivo),
    grafico,
    width = 8,
    height = 5,
    dpi = 300
  )
  
  # Mostrar cada gráfico en la pestaña Plots de RStudio
  print(grafico)
}

grafico_barras(
  tabla_sexo,
  sexo,
  "Interrupción universitaria según sexo",
  "03_porcentaje_ponderado_sexo.png",
  "#167783"
)

grafico_barras(
  tabla_area,
  area,
  "Interrupción según área de residencia",
  "04_porcentaje_ponderado_area.png",
  "#E67E22"
)

grafico_barras(
  tabla_pobreza,
  pobreza_binaria,
  "Interrupción según condición de pobreza",
  "05_porcentaje_ponderado_pobreza.png",
  "#17365D"
)

grafico_barras(
  tabla_trabajo,
  trabajo_semana_pasada,
  "Interrupción según trabajo en la semana anterior",
  "06_porcentaje_ponderado_trabajo.png",
  "#7A5A00"
)

grafico_barras(
  tabla_internet,
  uso_internet_ultimo_mes,
  "Interrupción según uso de internet",
  "07_porcentaje_ponderado_internet.png",
  "#167783"
)

grafico_barras(
  tabla_edad,
  grupo_edad,
  "Interrupción según grupo de edad",
  "08_porcentaje_ponderado_grupo_edad.png",
  "#167783"
)

# 14. DISTRIBUCIÓN E HISTOGRAMA DE EDAD --------------------------------
grafico_frecuencia_edad <- frecuencia_edad %>%
  ggplot(aes(x = factor(edad), y = fi)) +
  geom_col(fill = "#69B3D0") +
  labs(
    title = "Frecuencia absoluta (fi) de jóvenes según edad",
    subtitle = "fi representa el número de jóvenes de cada edad",
    x = "Edad",
    y = "Frecuencia absoluta (fi)"
  ) +
  tema_informe

# Mostrarlo en RStudio
print(grafico_frecuencia_edad)

ggsave(
  "graficos_rstudio/09_frecuencia_absoluta_edad_fi.png",
  grafico_frecuencia_edad,
  width = 8,
  height = 5,
  dpi = 300
)

# Frecuencia relativa porcentual (hi%) según edad
grafico_frecuencia_relativa_edad <- frecuencia_edad %>%
  ggplot(aes(x = factor(edad), y = hi_porcentaje)) +
  geom_col(fill = "#E67E22") +
  geom_text(
    aes(label = paste0(round(hi_porcentaje, 1), "%")),
    vjust = -0.3,
    size = 3.5
  ) +
  scale_y_continuous(
    limits = c(0, max(frecuencia_edad$hi_porcentaje) * 1.18)
  ) +
  labs(
    title = "Frecuencia relativa porcentual (hi%) según edad",
    subtitle = "hi% representa el porcentaje correspondiente a cada edad",
    x = "Edad",
    y = "Frecuencia relativa porcentual (hi%)"
  ) +
  tema_informe

print(grafico_frecuencia_relativa_edad)

ggsave(
  "graficos_rstudio/10_frecuencia_relativa_edad_hi_porcentaje.png",
  grafico_frecuencia_relativa_edad,
  width = 8,
  height = 5,
  dpi = 300
)

grafico_histograma_edad <- ggplot(base, aes(x = edad)) +
  geom_histogram(
    binwidth = 1,
    boundary = 17.5,
    fill = "#69B3D0",
    color = "white"
  ) +
  geom_vline(
    xintercept = mean(base$edad, na.rm = TRUE),
    color = "#E67E22",
    linetype = "dashed",
    linewidth = 1
  ) +
  labs(
    title = "Histograma de la edad",
    subtitle = "Las barras representan frecuencia absoluta (fi)",
    x = "Edad",
    y = "Frecuencia absoluta (fi)"
  ) +
  tema_informe

print(grafico_histograma_edad)

ggsave(
  "graficos_rstudio/11_histograma_edad_fi.png",
  grafico_histograma_edad,
  width = 8,
  height = 5,
  dpi = 300
)

# 15. GRÁFICOS DEL INGRESO ---------------------------------------------
# Se utiliza el percentil 99 únicamente para que los valores extremos
# no compriman visualmente los gráficos.
p99_ingreso <- quantile(
  base$ingreso_mensual_percapita,
  0.99,
  na.rm = TRUE
)

base <- base %>%
  mutate(
    ingreso_para_grafico = pmin(
      ingreso_mensual_percapita,
      p99_ingreso
    )
  )

grafico_histograma_ingreso <- ggplot(
  base,
  aes(x = ingreso_para_grafico)
) +
  geom_histogram(
    bins = 30,
    fill = "#69B3D0",
    color = "white"
  ) +
  labs(
    title = "Ingreso mensual per cápita (hasta percentil 99)",
    subtitle = "Las barras representan frecuencia absoluta (fi)",
    x = "Soles por persona",
    y = "Frecuencia absoluta (fi)"
  ) +
  tema_informe

print(grafico_histograma_ingreso)

ggsave(
  "graficos_rstudio/12_histograma_ingreso_fi.png",
  grafico_histograma_ingreso,
  width = 8,
  height = 5,
  dpi = 300
)

grafico_boxplot_ingreso <- ggplot(
  base,
  aes(
    x = interrupcion_universitaria,
    y = ingreso_para_grafico
  )
) +
  geom_boxplot(fill = "#69B3D0") +
  labs(
    title = "Ingreso mensual per cápita según interrupción",
    x = NULL,
    y = "Soles por persona (hasta percentil 99)"
  ) +
  tema_informe

print(grafico_boxplot_ingreso)

ggsave(
  "graficos_rstudio/13_boxplot_ingreso.png",
  grafico_boxplot_ingreso,
  width = 8,
  height = 5,
  dpi = 300
)

# 16. GRÁFICO DE LOS MOTIVOS -------------------------------------------
grafico_motivos <- ggplot(
  tabla_motivos,
  aes(
    x = reorder(motivo_no_estudia, porcentaje_ponderado),
    y = porcentaje_ponderado
  )
) +
  geom_col(fill = "#E67E22") +
  geom_text(
    aes(label = paste0(round(porcentaje_ponderado, 1), "%")),
    hjust = -0.1,
    size = 3.8
  ) +
  coord_flip() +
  scale_y_continuous(
    limits = c(0, max(tabla_motivos$porcentaje_ponderado) * 1.20)
  ) +
  labs(
    title = "Motivos de no matrícula o asistencia",
    x = NULL,
    y = "Porcentaje ponderado de respuestas válidas"
  ) +
  tema_informe

print(grafico_motivos)

ggsave(
  "graficos_rstudio/14_porcentaje_ponderado_motivos.png",
  grafico_motivos,
  width = 9,
  height = 6,
  dpi = 300
)

# 17. GRÁFICO DE DEPARTAMENTOS -----------------------------------------
top_departamentos <- tabla_departamento %>%
  slice_head(n = 10)

grafico_departamentos <- ggplot(
  top_departamentos,
  aes(
    x = reorder(departamento, porcentaje_ponderado),
    y = porcentaje_ponderado
  )
) +
  geom_col(fill = "#17365D") +
  geom_text(
    aes(label = paste0(round(porcentaje_ponderado, 1), "%")),
    hjust = -0.1,
    size = 3.8
  ) +
  coord_flip() +
  scale_y_continuous(
    limits = c(0, max(top_departamentos$porcentaje_ponderado) * 1.18)
  ) +
  labs(
    title = "Departamentos con mayor proporción de interrupción",
    x = NULL,
    y = "Porcentaje ponderado"
  ) +
  tema_informe

print(grafico_departamentos)

ggsave(
  "graficos_rstudio/15_porcentaje_ponderado_departamentos.png",
  grafico_departamentos,
  width = 9,
  height = 6,
  dpi = 300
)

# 18. MENSAJE FINAL -----------------------------------------------------
cat("\n=====================================================\n")
cat("ANÁLISIS TERMINADO CORRECTAMENTE\n")
cat("Se crearon las siguientes carpetas:\n")
cat("- graficos_rstudio: contiene 15 gráficos en PNG.\n")
cat("- tablas_rstudio: contiene 15 tablas en CSV.\n")
cat("Los gráficos también se muestran en la pestaña Plots de RStudio.\n")
cat("Use las flechas Previous Plot y Next Plot para recorrerlos.\n")
cat("=====================================================\n")