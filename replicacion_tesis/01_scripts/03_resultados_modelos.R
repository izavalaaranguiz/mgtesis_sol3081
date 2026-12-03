# =============================================================================
# 03_resultados_modelos.R
#
# Resume los 18 ajustes de 02_estimacion_modelos.R en tablas .csv. No estima
# modelos: solo lee los archivos .rds de 03_outputs/estimaciones/principales.
#
# Cantidades que se calculan (todas con las draws posteriores):
#   - Diagnósticos de convergencia de cada ajuste.
#   - beta: gradientes de distancia por cada 10 puntos ISEI, y su traducción a
#     cambios porcentuales en la tasa de contacto (100 * (exp(beta) - 1)).
#   - Contrastes: destino contra origen (H3a) y lazos cercanos contra conocidos (H4a).
#   - Gradiente bruto (modelo sin la otra distancia) contra gradiente neto (completo).
#   - omega_prop: proporción de la sobredispersión basal que explican las covariables,
#       omega_prop_k = (omega_k barrera - omega_k modelo) / (omega_k barrera - 1).
#     El valor puntual se calcula con las medias posteriores de omega; los
#     intervalos, con omega_prop calculado draw a draw.
#   - Delta omega_prop: aporte único de un bloque de covariables, es decir, cuánto
#     baja omega_prop del modelo completo cuando se saca ese bloque.
#   - pi_k renormalizado y prevalencia marginal b_marg de cada ocupación.
#   - Efectos de cada característica del ego sobre el contacto con cada ocupación.
#
# Salidas (03_outputs/tablas/principales):
#   tabla_diagnosticos.csv, tabla_betas_oficial.csv, tabla_contrastes_oficial.csv,
#   tabla_bruto_vs_neto.csv, tabla_omega_prop_oficial.csv,
#   tabla_delta_omega_prop_oficial.csv, tabla_omega_resumen_oficial.csv,
#   tabla_delta_bloques_por_ocupacion.csv, tabla_delta_bloques_resumen.csv,
#   tabla_pi_bmarg_oficial.csv, tabla_coef_covariables_por_ocupacion.csv
#
# Tiempo de ejecución: alrededor de un minuto.
# =============================================================================

library(tidyverse)
library(posterior)

dir.create("03_outputs/tablas/principales", showWarnings = FALSE, recursive = TRUE)
salida <- "03_outputs/tablas/principales"

datos <- readRDS("03_outputs/datos/datos_modelo.rds")
ocupaciones <- datos$ocupaciones     # k, ocupacion, label, ISEI_j, m_k, estrato, tercil

modelos <- c("barrier", "completo", "sin_destino", "sin_origen", "sin_socio", "sin_zona",
             "sin_distancias", "sin_escolaridad", "sin_mujer")


# 1. LECTURA DE LOS AJUSTES -----------------------------------------------------------
# Para cada ajuste se guardan las draws de omega (4.000 x 27) y de los dos beta.
# El nombre de cada ajuste es "tipo_modelo", por ejemplo "f_completo".
ajustes <- list()
omega <- list()
beta_dest <- list()
beta_orig <- list()
for (modelo in modelos) {
  for (tipo in c("f", "w")) {
    id <- paste(tipo, modelo, sep = "_")
    ajustes[[id]] <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", id, ".rds"))
    omega[[id]]     <- unclass(as_draws_matrix(subset_draws(ajustes[[id]]$draws, variable = "omega")))
    beta_dest[[id]] <- as.numeric(subset_draws(ajustes[[id]]$draws, variable = "beta_dest"))
    beta_orig[[id]] <- as.numeric(subset_draws(ajustes[[id]]$draws, variable = "beta_orig"))
  }
}


# 2. DIAGNÓSTICOS DE CONVERGENCIA ------------------------------------------------------
# Se usan mu_alpha_norm y pi_k_norm (renormalizados), que están identificados.
# Criterios: R-hat < 1,01, ESS > 400, sin divergencias, E-BFMI > 0,3.
filas <- list()
for (id in names(ajustes)) {
  aj <- ajustes[[id]]
  presentes <- unique(sub("\\[.*", "", variables(aj$draws)))
  vars_diag <- intersect(c("beta_dest", "beta_orig", "sigma_alpha", "mu_alpha_norm", "pi_k_norm",
                           "omega", "tau_soc", "tau_zona", "delta_soc", "delta_zona"), presentes)
  resumen <- summarise_draws(subset_draws(aj$draws, variable = vars_diag), rhat, ess_bulk, ess_tail)

  # E-BFMI de cada cadena, a partir de la energía del muestreador
  ebfmi <- aj$sampler_diag %>%
    group_by(.chain) %>%
    summarise(e = sum(diff(energy__)^2) / sum((energy__ - mean(energy__))^2))

  filas[[id]] <- tibble(
    tipo = aj$tipo, modelo = aj$modelo,
    divergencias = sum(aj$diag_summary$num_divergent),
    treedepth_max = sum(aj$diag_summary$num_max_treedepth),
    ebfmi_min = min(ebfmi$e),
    rhat_max = max(resumen$rhat, na.rm = TRUE),
    ess_bulk_min = min(resumen$ess_bulk, na.rm = TRUE),
    ess_tail_min = min(resumen$ess_tail, na.rm = TRUE),
    horas_max_cadena = max(aj$tiempo$chains$total) / 3600
  )
}
tabla_diagnosticos <- bind_rows(filas)
write_csv(tabla_diagnosticos, file.path(salida, "tabla_diagnosticos.csv"))
print(tabla_diagnosticos, n = Inf)


# 3. GRADIENTES DE DISTANCIA (beta por cada 10 puntos ISEI) -----------------------------
filas <- list()
for (id in names(ajustes)) {
  aj <- ajustes[[id]]
  for (referencia in c("destino", "origen")) {
    if (referencia == "destino") { incluida <- aj$spec$dest; b <- beta_dest[[id]] }
    if (referencia == "origen")  { incluida <- aj$spec$orig; b <- beta_orig[[id]] }
    if (incluida == 0) next
    filas[[length(filas) + 1]] <- tibble(
      tipo = paste0(aj$tipo, "_ij"), modelo = aj$modelo, referencia = referencia,
      beta_10pts = mean(b), sd = sd(b),
      q025 = quantile(b, 0.025), q975 = quantile(b, 0.975),
      pct_10pts = mean(100 * (exp(b) - 1)),                    # cambio % por 10 puntos
      pct_10pts_q025 = 100 * (exp(quantile(b, 0.025)) - 1),
      pct_10pts_q975 = 100 * (exp(quantile(b, 0.975)) - 1),
      pct_30pts = mean(100 * (exp(3 * b) - 1)),                # cambio % por 30 puntos
      pct_30pts_q025 = 100 * (exp(3 * quantile(b, 0.025)) - 1),
      pct_30pts_q975 = 100 * (exp(3 * quantile(b, 0.975)) - 1),
      prob_negativo = mean(b < 0)
    )
  }
}
tabla_betas <- bind_rows(filas)
write_csv(tabla_betas, file.path(salida, "tabla_betas_oficial.csv"))
print(tabla_betas %>% filter(modelo == "completo"))


# 4. CONTRASTES H3a Y H4a ----------------------------------------------------------------
# H3a: beta de destino menos beta de origen, en cada tipo de lazo.
# H4a: beta de lazos cercanos menos beta de conocidos, para cada distancia.
# prob_x_mas_empinado: probabilidad de que el primer gradiente sea más negativo.
filas <- list()
for (modelo in c("completo")) {
  for (tipo in c("f", "w")) {
    id <- paste(tipo, modelo, sep = "_")
    d <- beta_dest[[id]] - beta_orig[[id]]
    filas[[length(filas) + 1]] <- tibble(
      hipotesis = "H3a", contraste = "beta_destino - beta_origen", tipo = paste0(tipo, "_ij"),
      referencia = "destino vs origen", modelo = modelo,
      dif_media = mean(d), q025 = quantile(d, 0.025), q975 = quantile(d, 0.975),
      prob_x_mas_empinado = mean(beta_dest[[id]] < beta_orig[[id]]))
  }
  for (referencia in c("destino", "origen")) {
    if (referencia == "destino") { b_f <- beta_dest[[paste0("f_", modelo)]]; b_w <- beta_dest[[paste0("w_", modelo)]] }
    if (referencia == "origen")  { b_f <- beta_orig[[paste0("f_", modelo)]]; b_w <- beta_orig[[paste0("w_", modelo)]] }
    d <- b_f - b_w
    filas[[length(filas) + 1]] <- tibble(
      hipotesis = "H4a", contraste = "beta_f - beta_w", tipo = "f vs w",
      referencia = referencia, modelo = modelo,
      dif_media = mean(d), q025 = quantile(d, 0.025), q975 = quantile(d, 0.975),
      prob_x_mas_empinado = mean(b_f < b_w))
  }
}
tabla_contrastes <- bind_rows(filas)
write_csv(tabla_contrastes, file.path(salida, "tabla_contrastes_oficial.csv"))
print(tabla_contrastes)


# 5. GRADIENTE INDIVIDUAL CONTRA NETO --------------------------------------------------------
# Individual: el beta de una distancia en el modelo que no incluye la otra distancia.
# Neto: el mismo beta en el modelo completo. La razón neto / bruto indica qué
# parte del gradiente se mantiene al controlar por la otra distancia.
filas <- list()
for (tipo in c("f", "w")) {
  for (referencia in c("origen", "destino")) {
    if (referencia == "origen") {
      bruto <- beta_orig[[paste0(tipo, "_sin_destino")]]
      neto  <- beta_orig[[paste0(tipo, "_completo")]]
    }
    if (referencia == "destino") {
      bruto <- beta_dest[[paste0(tipo, "_sin_origen")]]
      neto  <- beta_dest[[paste0(tipo, "_completo")]]
    }
    filas[[length(filas) + 1]] <- tibble(
      tipo = paste0(tipo, "_ij"), referencia = referencia,
      beta_bruto = mean(bruto), beta_bruto_q025 = quantile(bruto, 0.025), beta_bruto_q975 = quantile(bruto, 0.975),
      beta_neto = mean(neto), beta_neto_q025 = quantile(neto, 0.025), beta_neto_q975 = quantile(neto, 0.975),
      razon_neto_bruto = mean(neto) / mean(bruto),
      dif_neto_menos_bruto = mean(neto - bruto),
      dif_q025 = quantile(neto - bruto, 0.025), dif_q975 = quantile(neto - bruto, 0.975))
  }
}
tabla_bruto_neto <- bind_rows(filas)
write_csv(tabla_bruto_neto, file.path(salida, "tabla_bruto_vs_neto.csv"))


# 6. SEGREGACIÓN EXPLICADA: omega_prop Y Delta omega_prop -------------------------------
# omega_prop de cada modelo respecto del modelo de barrera:
#   prop_media[[id]]: con las medias posteriores de omega (vector de 27)
#   prop_draws[[id]]: draw a draw (matriz 4.000 x 27), para los intervalos
# Valores negativos indican que el modelo aumenta la sobredispersión residual.
prop_media <- list()
prop_draws <- list()
filas <- list()
for (tipo in c("f", "w")) {
  omega_bar <- omega[[paste0(tipo, "_barrier")]]
  for (modelo in modelos[-1]) {
    id <- paste(tipo, modelo, sep = "_")
    prop_media[[id]] <- (colMeans(omega_bar) - colMeans(omega[[id]])) / (colMeans(omega_bar) - 1)
    prop_draws[[id]] <- (omega_bar - omega[[id]]) / (omega_bar - 1)
    filas[[id]] <- ocupaciones %>%
      transmute(tipo = paste0(tipo, "_ij"), modelo = modelo, k, ocupacion, label, ISEI_j,
                omega_barrier = colMeans(omega_bar), omega_modelo = colMeans(omega[[id]]),
                omega_prop = prop_media[[id]],
                q025 = apply(prop_draws[[id]], 2, quantile, 0.025),
                q975 = apply(prop_draws[[id]], 2, quantile, 0.975))
  }
}
tabla_omega_prop <- bind_rows(filas)
write_csv(tabla_omega_prop, file.path(salida, "tabla_omega_prop_oficial.csv"))

# Delta omega_prop de cada bloque = omega_prop(completo) - omega_prop(sin el bloque).
bloques <- c(destino = "sin_destino", origen = "sin_origen", distancias = "sin_distancias",
             sociodemografico = "sin_socio", territorial = "sin_zona")
delta_media <- list()
delta_draws <- list()
filas <- list()
for (tipo in c("f", "w")) {
  completo <- paste0(tipo, "_completo")
  for (bloque in names(bloques)) {
    sin <- paste(tipo, bloques[[bloque]], sep = "_")
    id <- paste(tipo, bloque, sep = "_")
    delta_media[[id]] <- prop_media[[completo]] - prop_media[[sin]]
    delta_draws[[id]] <- prop_draws[[completo]] - prop_draws[[sin]]
    filas[[id]] <- ocupaciones %>%
      transmute(tipo = paste0(tipo, "_ij"), bloque = bloque, k, ocupacion, label, ISEI_j,
                delta = delta_media[[id]],
                q025 = apply(delta_draws[[id]], 2, quantile, 0.025),
                q975 = apply(delta_draws[[id]], 2, quantile, 0.975))
  }
}
tabla_delta <- bind_rows(filas)
write_csv(tabla_delta, file.path(salida, "tabla_delta_omega_prop_oficial.csv"))

# Promedios sobre las 27 ocupaciones y sobre cada tercil de estatus (9 / 9 / 9).
# El valor puntual promedia los valores de cada ocupación; el intervalo sale del
# promedio calculado draw a draw.
grupos <- list(Todas = 1:27,
               Alto  = which(ocupaciones$tercil == "Alto"),
               Medio = which(ocupaciones$tercil == "Medio"),
               Bajo  = which(ocupaciones$tercil == "Bajo"))
filas <- list()
for (tipo in c("f", "w")) {
  # Cantidades que se resumen: omega_prop del completo, los Delta de cada bloque y,
  # después del origen, la diferencia entre el Delta de destino y el de origen.
  medidas <- list()
  medidas[["omega_prop completo"]] <- list(m = prop_media[[paste0(tipo, "_completo")]],
                                           d = prop_draws[[paste0(tipo, "_completo")]])
  for (bloque in names(bloques)) {
    medidas[[paste("Delta", bloque)]] <- list(m = delta_media[[paste(tipo, bloque, sep = "_")]],
                                              d = delta_draws[[paste(tipo, bloque, sep = "_")]])
    if (bloque == "origen") {
      medidas[["Delta destino - Delta origen"]] <- list(
        m = delta_media[[paste0(tipo, "_destino")]] - delta_media[[paste0(tipo, "_origen")]],
        d = delta_draws[[paste0(tipo, "_destino")]] - delta_draws[[paste0(tipo, "_origen")]])
    }
  }
  for (medida in names(medidas)) {
    for (g in names(grupos)) {
      ks <- grupos[[g]]
      promedio_draws <- rowMeans(medidas[[medida]]$d[, ks, drop = FALSE])
      fila <- tibble(tipo = paste0(tipo, "_ij"), medida = medida, grupo = g,
                     media = mean(medidas[[medida]]$m[ks]),
                     q025 = quantile(promedio_draws, 0.025), q975 = quantile(promedio_draws, 0.975))
      # Para la diferencia destino - origen se agrega la probabilidad de que el
      # aporte del destino sea mayor y el número de ocupaciones en que lo es.
      if (medida == "Delta destino - Delta origen" && g == "Todas") {
        fila$prob_destino_mayor <- mean(promedio_draws > 0)
        fila$n_ocup_destino_mayor <- sum(medidas[[medida]]$m > 0)
      }
      filas[[length(filas) + 1]] <- fila
    }
  }
}
tabla_omega_resumen <- bind_rows(filas)
write_csv(tabla_omega_resumen, file.path(salida, "tabla_omega_resumen_oficial.csv"))
print(tabla_omega_resumen %>% filter(grupo == "Todas"))


# 7. APORTE ÚNICO DE CADA BLOQUE, CON ESCOLARIDAD Y SEXO POR SEPARADO ---------------------
# Mismo cálculo de la sección 6, con siete bloques. Para cada ocupación también
# se informa cuánto aumenta omega al sacar el bloque (aumento_omega) y la
# probabilidad de que aumente (p_aumenta). En el resumen, p_pos es la
# probabilidad de que el Delta promedio sea positivo y n_ocup_p90 el número de
# ocupaciones en que esa probabilidad supera 0,9.
bloques_7 <- c("Destino (ISEI propio)" = "sin_destino", "Origen (ISEI sost. 15)" = "sin_origen",
               "Distancias (ambas)" = "sin_distancias", "Sociodemográfico (5)" = "sin_socio",
               "Escolaridad" = "sin_escolaridad", "Sexo (mujer)" = "sin_mujer", "Territorial" = "sin_zona")
filas <- list()
filas_resumen <- list()
for (tipo in c("f", "w")) {
  omega_bar <- omega[[paste0(tipo, "_barrier")]]
  omega_com <- omega[[paste0(tipo, "_completo")]]
  for (bloque in names(bloques_7)) {
    omega_sin <- omega[[paste(tipo, bloques_7[[bloque]], sep = "_")]]
    # Delta = omega_prop(completo) - omega_prop(sin bloque) = (omega_sin - omega_com) / (omega_bar - 1)
    d_draws <- (omega_sin - omega_com) / (omega_bar - 1)
    d_media <- (colMeans(omega_sin) - colMeans(omega_com)) / (colMeans(omega_bar) - 1)
    filas[[length(filas) + 1]] <- tibble(
      tipo = tipo, bloque = bloque, k = 1:27, label = ocupaciones$label, ISEI = ocupaciones$ISEI_j,
      omega_barrier = colMeans(omega_bar), omega_completo = colMeans(omega_com),
      delta = d_media,
      q025 = apply(d_draws, 2, quantile, 0.025), q975 = apply(d_draws, 2, quantile, 0.975),
      aumento_omega = colMeans(omega_sin - omega_com),
      aum_q025 = apply(omega_sin - omega_com, 2, quantile, 0.025),
      aum_q975 = apply(omega_sin - omega_com, 2, quantile, 0.975),
      p_aumenta = colMeans(omega_sin > omega_com))
    filas_resumen[[length(filas_resumen) + 1]] <- tibble(
      tipo = tipo, bloque = bloque, delta_prom = mean(d_media),
      q025 = quantile(rowMeans(d_draws), 0.025), q975 = quantile(rowMeans(d_draws), 0.975),
      p_pos = mean(rowMeans(d_draws) > 0),
      n_ocup_p90 = sum(colMeans(d_draws > 0) > 0.9))
  }
  # Fila de omega_prop del modelo completo (sin columnas de aumento)
  p_draws <- (omega_bar - omega_com) / (omega_bar - 1)
  filas[[length(filas) + 1]] <- tibble(
    tipo = tipo, bloque = "omega_prop completo", k = 1:27, label = ocupaciones$label, ISEI = ocupaciones$ISEI_j,
    omega_barrier = colMeans(omega_bar), omega_completo = colMeans(omega_com),
    delta = (colMeans(omega_bar) - colMeans(omega_com)) / (colMeans(omega_bar) - 1),
    q025 = apply(p_draws, 2, quantile, 0.025), q975 = apply(p_draws, 2, quantile, 0.975))
}
write_csv(bind_rows(filas), file.path(salida, "tabla_delta_bloques_por_ocupacion.csv"))
write_csv(bind_rows(filas_resumen), file.path(salida, "tabla_delta_bloques_resumen.csv"))


# 8. pi_k RENORMALIZADO Y PREVALENCIA MARGINAL ---------------------------------------------
# pi_k_norm: desviación de la ocupación respecto de la mezcla proporcional, con la
# escala fijada por la renormalización de Baum (2025). b_marg: proporción de los
# lazos de un ego promedio que corresponde a la ocupación; razon_bmarg_mk la
# compara con el peso de la ocupación en la población.
filas <- list()
for (modelo in c("barrier", "completo")) {
  for (tipo in c("f", "w")) {
    id <- paste(tipo, modelo, sep = "_")
    pin <- unclass(as_draws_matrix(subset_draws(ajustes[[id]]$draws, variable = "pi_k_norm")))
    bm  <- unclass(as_draws_matrix(subset_draws(ajustes[[id]]$draws, variable = "b_marg")))
    filas[[id]] <- ocupaciones %>%
      transmute(tipo = paste0(tipo, "_ij"), modelo = modelo, k, ocupacion, label, ISEI_j, m_k,
                pi_norm = colMeans(pin),
                pi_norm_q025 = apply(pin, 2, quantile, 0.025), pi_norm_q975 = apply(pin, 2, quantile, 0.975),
                b_marg = colMeans(bm),
                b_marg_q025 = apply(bm, 2, quantile, 0.025), b_marg_q975 = apply(bm, 2, quantile, 0.975),
                razon_bmarg_mk = colMeans(sweep(bm, 2, m_k, "/")))
  }
}
write_csv(bind_rows(filas), file.path(salida, "tabla_pi_bmarg_oficial.csv"))


# 9. EFECTOS DE LAS CARACTERÍSTICAS DEL EGO POR OCUPACIÓN (modelo completo) ----------------
# delta_lk: cambio en la log-tasa de contacto con la ocupación k por una DE de la
# característica (continuas) o por pasar de 0 a 1 (binarias). pct = cambio
# porcentual promedio, 100 * (exp(delta) - 1); p_pos = probabilidad de que sea positivo.
filas <- list()
for (tipo in c("f", "w")) {
  aj <- ajustes[[paste0(tipo, "_completo")]]
  ds <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "delta_soc")))
  dz <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "delta_zona")))
  covariables <- c("Escolaridad", "Mujer", "Edad", "Tiene_hijos", "Pareja", "Comuna Mediana", "Comuna Pequena")
  for (l in 1:7) {
    if (l <= 5) x <- ds[, sprintf("delta_soc[%d,%d]", l, 1:27)]
    if (l > 5)  x <- dz[, sprintf("delta_zona[%d,%d]", l - 5, 1:27)]
    filas[[length(filas) + 1]] <- tibble(
      tipo = tipo, covariable = covariables[l], k = 1:27, label = ocupaciones$label, ISEI = ocupaciones$ISEI_j,
      delta = colMeans(x), q025 = apply(x, 2, quantile, 0.025), q975 = apply(x, 2, quantile, 0.975),
      pct = colMeans(100 * (exp(x) - 1)), p_pos = colMeans(x > 0))
  }
}
write_csv(bind_rows(filas), file.path(salida, "tabla_coef_covariables_por_ocupacion.csv"))
