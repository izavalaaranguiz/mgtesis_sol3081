# Material de replicación

Tesis de Magíster en Sociología, Pontificia Universidad Católica de Chile:
*Fuentes intergeneracionales de homogeneidad y segregación ocupacional: origen, destino y cercanía del vínculo en las redes de contacto de Santiago de Chile.*
Ignacio Zavala Aránguiz.

Esta carpeta contiene los datos, el código y los resultados necesarios para reproducir las estimaciones, tablas y figuras de la tesis y de las secciones S5 (comparación de modelos) y S7 (análisis de sensibilidad y robustez) del material suplementario.

## Estructura de la carpeta

```
replicacion_tesis/
├── README.md
├── replicacion_tesis.Rproj          Proyecto de RStudio (fija el directorio de trabajo)
├── 00_inputs/                       Insumos
│   ├── data_fondecyt.sav            Encuesta SSCNPA (2025). No se incluye en el repositorio (ver "Datos")
│   ├── ocupaciones_rm_casen2024.csv Ocupados de la Región Metropolitana por código CIUO-08 (CASEN 2024)
│   └── ocupaciones_genpos.xlsx      Correspondencia entre las 27 ocupaciones del generador de posiciones y la CIUO-08
├── 01_scripts/                      Código
│   ├── 01_limpieza_datos.R
│   ├── 02_estimacion_modelos.R
│   ├── 03_resultados_modelos.R
│   ├── 04_tablas_figuras_tesis.R
│   ├── stan/
│   │   ├── modelo_ard.stan          Modelo de los resultados principales
│   │   └── modelo_ard_general.stan  Versión general del mismo modelo, para el material suplementario
│   └── material_suplementario/
│       ├── s5_comparacion_loo.R
│       ├── s7_1_sin_imputados.R
│       ├── s7_2_estratos.R
│       ├── s7_3_ocupaciones_influyentes.R
│       ├── s7_4_ocupaciones_servicio.R
│       ├── s7_5_prior_omega.R
│       ├── s7_6_priors.R
│       ├── s7_7_similitud_saom.R
│       ├── s7_8_interaccion_origen.R
│       └── s7_9_resumen_robustez.R
└── 03_outputs/                      Resultados
    ├── datos/                       Datos procesados (salida de 01). El archivo datos_modelo.rds no se incluye (ver "Datos")
    ├── estimaciones/                Ajustes de Stan (.rds): principales/ y material_suplementario/<sección>/
    ├── tablas/                      Resultados en .csv: principales/ y material_suplementario/<sección>/
    ├── latex/                       Tablas en LaTeX: tesis/ (texto principal) y supmat/ (material suplementario)
    └── figuras/                     Figuras (.pdf y .png): tesis/ y supmat/
```

La carpeta `03_outputs` ya contiene todos los resultados de la tesis, de modo que cualquier script se puede correr sin rehacer las estimaciones anteriores.

## Datos

La base de la encuesta (`00_inputs/data_fondecyt.sav`) y el archivo derivado `03_outputs/datos/datos_modelo.rds`, que contiene la muestra a nivel de persona, no se publican en este repositorio. Por eso los scripts 01 a 04 y los del material suplementario no se pueden correr sin esos archivos. Quien tenga acceso a la base debe ubicarla en `00_inputs` y correr `01_limpieza_datos.R`, que genera `datos_modelo.rds`. El resto de los insumos y todas las tablas, archivos LaTeX y figuras resultantes sí están incluidos.

## Requisitos

- R 4.2 o posterior, con los paquetes `tidyverse`, `haven`, `readxl`, `posterior`, `cmdstanr`, `loo` y `DIGCLASS`.
- CmdStan 2.36 o posterior (se instala con `cmdstanr::install_cmdstan()`).
- `DIGCLASS` se instala desde GitHub: `remotes::install_github("cimentadaj/DIGCLASS")`.

## Cómo correr las estimaciones

Todos los scripts suponen que el directorio de trabajo es esta carpeta. La forma más simple es abrir `replicacion_tesis.Rproj` en RStudio. Cada script se corre por separado y en el orden de su número.

Los scripts que estiman modelos guardan cada ajuste en un archivo .rds dentro de `03_outputs/estimaciones`. Si ese archivo ya existe, el ajuste no se vuelve a estimar y el script pasa directamente a resumir los resultados. Para reestimar un modelo hay que borrar su archivo .rds.

Todos los modelos se estiman con 4 cadenas en paralelo, 1.000 iteraciones de calentamiento y 1.000 de muestreo (`adapt_delta = 0,95`, `max_treedepth = 12`) y semillas fijas. Los tiempos que siguen corresponden a un computador con 4 núcleos e incluyen solo las estimaciones.

### Resultados principales

| Script | Qué hace | Tiempo |
|---|---|---|
| `01_limpieza_datos.R` | Construye la muestra analítica (N = 1.121), los conteos de lazos cercanos y conocidos, el ISEI de destino y de origen, las covariables y el tamaño de cada ocupación según la CASEN 2024 | Menos de 1 minuto |
| `02_estimacion_modelos.R` | Estima los 18 modelos principales (9 especificaciones por tipo de lazo) | Alrededor de 3 horas |
| `03_resultados_modelos.R` | Resume los ajustes: diagnósticos, coeficientes de distancia, contrastes, omega_prop y aporte único de cada bloque | Alrededor de 1 minuto |
| `04_tablas_figuras_tesis.R` | Tablas 1 a 4, Figuras 1 a 5 y cifras citadas en el texto principal | Alrededor de 1 minuto |

### Material suplementario: comparación de modelos y sensibilidad

Cada script corresponde a una sección del material suplementario y se corre por separado. Sus ajustes, tablas y archivos LaTeX llevan el mismo número que la sección (por ejemplo, `s7_2_estratos.R` guarda sus resultados en `03_outputs/estimaciones/material_suplementario/s7_2_estratos` y `03_outputs/tablas/material_suplementario/s7_2_estratos`). Todos requieren haber corrido antes los scripts 01 y 02 (o tener sus resultados en `03_outputs`).

| Script | Análisis | Tablas y figuras | Ajustes | Tiempo |
|---|---|---|---|---|
| `s5_comparacion_loo.R` | LOO-CV de los modelos de prevalencia, de barrera y completo | Tabla S5.1 | 6 | 40 minutos |
| `s7_1_sin_imputados.R` | Excluye a los egos con destino asignado desde el sostenedor (N = 932) | Tabla S7.1 | 8 | 1 hora y 15 minutos |
| `s7_2_estratos.R` | Gradiente y sobredispersión por estrato de la ocupación | Tablas S7.2 y S7.3, Figuras S7.1 y S7.2 | 12 | 2 horas y 45 minutos |
| `s7_3_ocupaciones_influyentes.R` | Excluye abogados, ingenieros, trabajadores agrícolas y las ocupaciones de estatus alto | Tabla S7.4, Figura S7.3 | 16 | 2 horas y 20 minutos |
| `s7_4_ocupaciones_servicio.R` | Excluye electricistas, mecánicos y contadores | Tablas S7.5 y S7.6, Figura S7.4 | 4 | 20 minutos |
| `s7_5_prior_omega.R` | Prior de Zheng et al. (2006) para la sobredispersión | Tabla S7.7, Figura S7.5 | 4 | 45 minutos |
| `s7_6_priors.R` | Priors más estrechos y más anchos para pi, sigma_alpha y beta | Tabla S7.8, Figura S7.6 | 8 | 1 hora |
| `s7_7_similitud_saom.R` | Similitud de los SAOM en lugar de la distancia | Tabla S7.9, Figura S7.7 | 2 | 20 minutos |
| `s7_8_interaccion_origen.R` | Pendientes según el estrato de origen del ego | Tabla S7.10, Figura S7.8 | 2 | 35 minutos |
| `s7_9_resumen_robustez.R` | Junta todas las especificaciones (base de la Tabla 4) | Figura S7.9 | 0 | Menos de 1 minuto |

El script `s7_9_resumen_robustez.R` debe correrse después de s7_1, s7_3, s7_4, s7_5, s7_6 y s7_7. El script `04_tablas_figuras_tesis.R` usa además los resultados de s5, s7_2, s7_8 y s7_9, que ya están en `03_outputs`.

## Notas

- El archivo `ocupaciones_rm_casen2024.csv` se construyó a partir del microdato de la CASEN 2024, que no se incluye por su tamaño. La sección 1.1 de `01_limpieza_datos.R` documenta cómo se obtiene y lo rehace si el archivo `casen_2024.RData` se agrega a `00_inputs`.
- `modelo_ard.stan` es el modelo descrito en la sección S2 del material suplementario. `modelo_ard_general.stan` es el mismo modelo con opciones adicionales (Poisson, varias matrices de distancia, sobredispersión agrupada y prior alternativo para omega); con sus valores oficiales entrega la misma densidad posterior.
- Las tablas en LaTeX usan los paquetes `booktabs`, `threeparttable`, `adjustbox` y `pdflscape`.
