# =============================================================================
# 02_estimacion_modelos.R
#
# Estima los modelos principales de la tesis con Stan (archivo
# 01_scripts/stan/modelo_ard.stan).
#
# Qué se estima. Para cada tipo de lazo (f = lazos cercanos, w = conocidos) se
# ajusta el modelo de covariables para ARD de Baum (2025):
#
#   y_ik ~ BinomialNegativa(mu_ik, omega_k)
#   log mu_ik = alpha_i + log m_k + pi_k + sum_l delta_lk X_li
#               + beta_dest * |ISEI_k - ISEI destino_i| / 10
#               + beta_orig * |ISEI_k - ISEI origen_i| / 10
#
# donde y_ik es el número de personas que el ego i conoce en la ocupación k,
# alpha_i la sociabilidad del ego, m_k el tamaño relativo de la ocupación
# (CASEN 2024), pi_k la desviación de la ocupación respecto de la mezcla
# proporcional, X_li las características del ego (con efectos propios de cada
# ocupación), beta_dest y beta_orig los gradientes de distancia de estatus al
# destino y al origen, y omega_k la sobredispersión que queda sin explicar.
#
# Se estiman nueve especificaciones para cada tipo de lazo (18 ajustes):
#   barrier          sin covariables ni distancias (modelo de efectos de barrera);
#                    su omega_k es la sobredispersión basal
#   completo         dos distancias + escolaridad, sexo, edad, hijos, pareja +
#                    tamaño de la comuna (modelo principal)
#   sin_destino      completo sin la distancia al destino
#   sin_origen       completo sin la distancia al origen
#   sin_socio        completo sin las cinco características del ego
#   sin_zona         completo sin el tamaño de la comuna
#   sin_distancias   completo sin las dos distancias
#   sin_escolaridad  completo sin la escolaridad
#   sin_mujer        completo sin el sexo
# Los modelos "sin" un bloque permiten medir el aporte único de ese bloque a la
# segregación explicada (Delta omega_prop, script 03).
#
# Cada ajuste se guarda en 03_outputs/estimaciones/principales como
# ajuste_{tipo}_{modelo}.rds. Si el archivo ya existe, ese ajuste no se vuelve a
# estimar: para reestimar un modelo hay que borrar su archivo.
#
# Configuración del muestreo: 4 cadenas en paralelo, 1.000 iteraciones de
# calentamiento y 1.000 de muestreo, adapt_delta = 0,95, max_treedepth = 12.
# Tiempo: entre 2 y 14 minutos por ajuste (alrededor de 3 horas los 18
# ajustes) en un computador con 4 núcleos.
#
# Requisitos: cmdstanr y CmdStan 2.36 o posterior (cmdstanr::install_cmdstan()).
# =============================================================================

library(tidyverse)
library(cmdstanr)
library(posterior)

dir.create("03_outputs/estimaciones/principales", showWarnings = FALSE, recursive = TRUE)


# 1. DATOS ---------------------------------------------------------------------------
# Salida de 01_limpieza_datos.R: conteos, covariables, distancias y log(m_k).
datos <- readRDS("03_outputs/datos/datos_modelo.rds")


# 2. ESPECIFICACIONES ------------------------------------------------------------------
# dest / orig: 1 si la distancia al destino / al origen entra en el modelo.
# soc: características del ego que entran (columnas de datos$X_soc).
# zona: TRUE si entra el tamaño de la comuna.
# La semilla de cada ajuste es 20261104 + 100 * (número de la fila) en lazos
# cercanos, y esa misma cifra más 1 en conocidos.
socio <- "Escolaridad,Mujer,Edad,Tiene_hijos,Pareja"

especificaciones <- tribble(
  ~modelo,            ~dest, ~orig, ~soc,                                    ~zona,
  "barrier",          0,     0,     "",                                      FALSE,
  "completo",         1,     1,     socio,                                   TRUE,
  "sin_destino",      0,     1,     socio,                                   TRUE,
  "sin_origen",       1,     0,     socio,                                   TRUE,
  "sin_socio",        1,     1,     "",                                      TRUE,
  "sin_zona",         1,     1,     socio,                                   FALSE,
  "sin_distancias",   0,     0,     socio,                                   TRUE,
  "sin_escolaridad",  1,     1,     "Mujer,Edad,Tiene_hijos,Pareja",         TRUE,
  "sin_mujer",        1,     1,     "Escolaridad,Edad,Tiene_hijos,Pareja",   TRUE
)


# 3. COMPILACIÓN DEL MODELO ------------------------------------------------------------
# La opción O1 de stanc acelera el cálculo de los gradientes. Se compila una vez.
modelo_stan <- cmdstan_model("01_scripts/stan/modelo_ard.stan", stanc_options = list("O1"))


# 4. ESTIMACIÓN ------------------------------------------------------------------------
for (i in 1:nrow(especificaciones)) {
  for (tipo in c("w", "f")) {

    modelo  <- especificaciones$modelo[i]
    archivo <- paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_", modelo, ".rds")
    if (file.exists(archivo)) next

    # 4.1 Covariables de esta especificación
    columnas_soc <- str_split(especificaciones$soc[i], ",")[[1]]
    columnas_soc <- columnas_soc[columnas_soc != ""]
    X_soc  <- datos$X_soc[, columnas_soc, drop = FALSE]
    X_zona <- datos$X_zona
    if (!especificaciones$zona[i]) X_zona <- datos$X_zona[, 0, drop = FALSE]

    # 4.2 Conteos del tipo de lazo
    Y <- datos$Y_f
    if (tipo == "w") Y <- datos$Y_w

    # 4.3 Datos que recibe Stan (los nombres coinciden con el bloque data del .stan)
    datos_stan <- list(
      N = datos$N, K = datos$K,
      L_soc = ncol(X_soc), L_zona = ncol(X_zona),
      Y = t(Y),                                  # Stan recibe Y[k, i]
      X_soc = X_soc, X_zona = X_zona,
      Dabs_dest = datos$Dabs_dest / 10,          # distancias en unidades de 10 puntos ISEI
      Dabs_orig = datos$Dabs_orig / 10,
      log_mk = datos$ocupaciones$log_mk,
      incluir_dest = especificaciones$dest[i],
      incluir_orig = especificaciones$orig[i],
      sd_pi = 2, sd_sigma_alpha = 2
    )

    # 4.4 Muestreo (NUTS). init = 0.5: valores iniciales dispersos entre cadenas.
    ajuste <- modelo_stan$sample(
      data = datos_stan,
      chains = 4, parallel_chains = 4,
      iter_warmup = 1000, iter_sampling = 1000,
      adapt_delta = 0.95, max_treedepth = 12,
      init = 0.5,
      seed = 20261104 + 100 * i + (tipo == "w"),
      refresh = 200
    )

    # 4.5 Se guardan solo las cantidades que se usan después (sin los alpha_i,
    # para que el archivo sea liviano). tau_zona, beta_dest y beta_orig existen
    # en todos los modelos; cuando su bloque no entra, son draws del prior.
    variables <- c("mu_alpha", "sigma_alpha", "mu_alpha_norm", "C_norm", "pi_k", "pi_k_norm",
                   "b_marg", "tau_zona", "beta_dest", "beta_orig", "omega")
    if (ncol(X_soc) > 0)  variables <- c(variables, "tau_soc", "delta_soc")
    if (ncol(X_zona) > 0) variables <- c(variables, "delta_zona")

    saveRDS(list(
      modelo = modelo, tipo = tipo,
      spec = list(dest = especificaciones$dest[i], orig = especificaciones$orig[i],
                  soc = columnas_soc, zona = especificaciones$zona[i]),
      draws = ajuste$draws(variables = variables, format = "draws_array"),
      sampler_diag = ajuste$sampler_diagnostics(format = "df"),
      diag_summary = ajuste$diagnostic_summary(quiet = TRUE),
      tiempo = ajuste$time()
    ), archivo)

    # 4.6 Se borran los archivos .csv temporales que escribe CmdStan
    file.remove(ajuste$output_files())
  }
}
