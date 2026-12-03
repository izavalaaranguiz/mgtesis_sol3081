# =============================================================================
# s7_1_sin_imputados.R
#
# Sensibilidad: egos cuyo ISEI de destino se asignó desde el sostenedor del hogar.
# Material suplementario, sección S7.1 (Tabla S7.1).
#
# Para los egos sin ocupación propia ni última ocupación, el ISEI de destino se
# tomó del sostenedor del hogar (189 egos, 16,9% de la muestra). Aquí se excluyen
# esos egos (N = 932) y se reestiman los cuatro modelos necesarios para los
# resultados centrales, con el mismo modelo, priors y configuración de muestreo:
#   barrier, completo, sin_destino y sin_origen (lazos cercanos y conocidos).
# Luego se comparan con la muestra completa: coeficientes de distancia,
# contrastes, omega_prop y aporte único del destino y del origen.
#
# Modelo Stan: 01_scripts/stan/modelo_ard.stan (el mismo de los modelos principales).
# Ajustes: 03_outputs/estimaciones/material_suplementario/s7_1_sin_imputados (8 ajustes).
# Salidas: 03_outputs/tablas/material_suplementario/s7_1_sin_imputados/comparacion_sin_imputados.csv,
#          03_outputs/tablas/material_suplementario/s7_1_sin_imputados/resumen_robustez.csv (para s7_9),
#          03_outputs/latex/supmat/S7_1_sin_imputados.tex
# Requiere los ajustes de 02_estimacion_modelos.R (muestra completa).
# Tiempo: alrededor de una hora y cuarto (los ocho ajustes).
# =============================================================================

library(tidyverse)
library(cmdstanr)
library(posterior)

carpeta_aj <- "03_outputs/estimaciones/material_suplementario/s7_1_sin_imputados"
carpeta_tab <- "03_outputs/tablas/material_suplementario/s7_1_sin_imputados"
dir.create(carpeta_aj, showWarnings = FALSE, recursive = TRUE)
dir.create(carpeta_tab, showWarnings = FALSE, recursive = TRUE)
dir.create("03_outputs/latex/supmat", showWarnings = FALSE, recursive = TRUE)


# 1. DATOS DE LA SUBMUESTRA ------------------------------------------------------------
datos <- readRDS("03_outputs/datos/datos_modelo.rds")
base <- datos$base_modelo %>% filter(imputado == 0)
N <- nrow(base)      # 932 egos

# Las covariables se vuelven a estandarizar y centrar en la submuestra, igual que
# en 01_limpieza_datos.R.
X_soc <- cbind(
  Escolaridad = as.numeric(scale(base$esc_enc)),
  Mujer       = base$mujer - mean(base$mujer),
  Edad        = as.numeric(scale(base$edad)),
  Tiene_hijos = base$tiene_hijos - mean(base$tiene_hijos),
  Pareja      = base$pareja - mean(base$pareja)
)
X_zona <- cbind(Mediana = as.numeric(base$tamano_comuna == "mediana"),
                Pequena = as.numeric(base$tamano_comuna == "pequena"))
X_zona <- sweep(X_zona, 2, colMeans(X_zona))

Dabs_dest <- abs(outer(base$ISEI, datos$ocupaciones$ISEI_j, "-"))
Dabs_orig <- abs(outer(base$ISEI_sos_15, datos$ocupaciones$ISEI_j, "-"))
Y_f <- as.matrix(base[, paste0("f_", datos$ocupaciones$ocupacion)])
Y_w <- as.matrix(base[, paste0("w_", datos$ocupaciones$ocupacion)])


# 2. ESTIMACIÓN --------------------------------------------------------------------------
# Mismas especificaciones y semillas que las cuatro primeras de 02_estimacion_modelos.R.
especificaciones <- tribble(
  ~modelo,        ~dest, ~orig, ~soc,  ~zona,
  "barrier",      0,     0,     FALSE, FALSE,
  "completo",     1,     1,     TRUE,  TRUE,
  "sin_destino",  0,     1,     TRUE,  TRUE,
  "sin_origen",   1,     0,     TRUE,  TRUE
)

modelo_stan <- cmdstan_model("01_scripts/stan/modelo_ard.stan", stanc_options = list("O1"))

for (i in 1:nrow(especificaciones)) {
  for (tipo in c("w", "f")) {
    modelo <- especificaciones$modelo[i]
    archivo <- file.path(carpeta_aj, paste0("ajuste_", tipo, "_", modelo, ".rds"))
    if (file.exists(archivo)) next

    Xs <- X_soc
    if (!especificaciones$soc[i]) Xs <- X_soc[, 0, drop = FALSE]
    Xz <- X_zona
    if (!especificaciones$zona[i]) Xz <- X_zona[, 0, drop = FALSE]
    Y <- Y_f
    if (tipo == "w") Y <- Y_w

    datos_stan <- list(
      N = N, K = 27, L_soc = ncol(Xs), L_zona = ncol(Xz), Y = t(Y),
      X_soc = Xs, X_zona = Xz,
      Dabs_dest = Dabs_dest / 10, Dabs_orig = Dabs_orig / 10,
      log_mk = datos$ocupaciones$log_mk,
      incluir_dest = especificaciones$dest[i], incluir_orig = especificaciones$orig[i],
      sd_pi = 2, sd_sigma_alpha = 2)

    ajuste <- modelo_stan$sample(
      data = datos_stan, chains = 4, parallel_chains = 4,
      iter_warmup = 1000, iter_sampling = 1000, adapt_delta = 0.95, max_treedepth = 12,
      init = 0.5, seed = 20261104 + 100 * i + (tipo == "w"), refresh = 200)

    variables <- c("mu_alpha", "sigma_alpha", "mu_alpha_norm", "C_norm", "pi_k", "pi_k_norm",
                   "b_marg", "tau_zona", "beta_dest", "beta_orig", "omega")
    if (ncol(Xs) > 0) variables <- c(variables, "tau_soc", "delta_soc")
    if (ncol(Xz) > 0) variables <- c(variables, "delta_zona")
    saveRDS(list(modelo = modelo, tipo = tipo,
                 draws = ajuste$draws(variables = variables, format = "draws_array"),
                 sampler_diag = ajuste$sampler_diagnostics(format = "df"),
                 diag_summary = ajuste$diagnostic_summary(quiet = TRUE),
                 tiempo = ajuste$time()), archivo)
    file.remove(ajuste$output_files())
  }
}


# 3. CANTIDADES EN AMBAS MUESTRAS -------------------------------------------------------
# Para cada muestra (completa y sin imputados) y cada tipo de lazo se calculan:
# beta de destino y de origen del modelo completo, el contraste destino - origen,
# el contraste cercanos - conocidos, y los promedios de omega_prop y de los Delta
# de destino y origen (todas las ocupaciones y por tercil de ISEI, 9 / 9 / 9).
carpetas <- c(completa = "03_outputs/estimaciones/principales", sin_imputados = carpeta_aj)
grupos <- list(Todas = 1:27,
               Alto  = which(datos$ocupaciones$tercil == "Alto"),
               Medio = which(datos$ocupaciones$tercil == "Medio"),
               Bajo  = which(datos$ocupaciones$tercil == "Bajo"))

filas <- list()
for (muestra in names(carpetas)) {
  b <- list()     # draws de los beta del modelo completo, por tipo de lazo
  for (tipo in c("f", "w")) {
    omega <- list()
    for (modelo in c("barrier", "completo", "sin_destino", "sin_origen")) {
      aj <- readRDS(file.path(carpetas[[muestra]], paste0("ajuste_", tipo, "_", modelo, ".rds")))
      omega[[modelo]] <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "omega")))
      if (modelo == "completo") {
        b[[paste0(tipo, "_destino")]] <- as.numeric(subset_draws(aj$draws, variable = "beta_dest"))
        b[[paste0(tipo, "_origen")]]  <- as.numeric(subset_draws(aj$draws, variable = "beta_orig"))
      }
    }
    lazo <- c(f = "Cercanos", w = "Conocidos")[[tipo]]

    # Coeficientes de distancia
    for (ref in c("destino", "origen")) {
      x <- b[[paste(tipo, ref, sep = "_")]]
      filas[[length(filas) + 1]] <- tibble(
        muestra = muestra, orden = 1, grupo = "Coeficientes de distancia (modelo completo)",
        Lazo = lazo, Cantidad = paste0("$\\beta$ ", ref),
        media = mean(x), q025 = quantile(x, 0.025), q975 = quantile(x, 0.975), sd = sd(x))
    }
    # Contraste destino - origen
    x <- b[[paste0(tipo, "_destino")]] - b[[paste0(tipo, "_origen")]]
    filas[[length(filas) + 1]] <- tibble(
      muestra = muestra, orden = 2, grupo = "Contrastes", Lazo = lazo, Cantidad = "$\\beta_d-\\beta_o$",
      media = mean(x), q025 = quantile(x, 0.025), q975 = quantile(x, 0.975), sd = NA)

    # omega_prop y Delta (valor puntual con medias posteriores; intervalo draw a draw)
    ob <- omega$barrier; oc <- omega$completo
    prop_m <- (colMeans(ob) - colMeans(oc)) / (colMeans(ob) - 1)
    prop_d <- (ob - oc) / (ob - 1)
    medidas <- list("$\\omega^{\\text{prop}}$" = list(m = prop_m, d = prop_d))
    for (bloque in c("destino", "origen")) {
      os <- omega[[paste0("sin_", bloque)]]
      medidas[[paste0("$\\Delta$ ", bloque)]] <- list(
        m = prop_m - (colMeans(ob) - colMeans(os)) / (colMeans(ob) - 1),
        d = prop_d - (ob - os) / (ob - 1))
    }
    for (medida in names(medidas)) {
      for (g in names(grupos)) {
        ks <- grupos[[g]]
        promedio <- rowMeans(medidas[[medida]]$d[, ks, drop = FALSE])
        cantidad <- medida
        if (g != "Todas") cantidad <- paste0(medida, ", estrato ", g)
        filas[[length(filas) + 1]] <- tibble(
          muestra = muestra, orden = 3, grupo = "Segregación explicada (promedio de ocupaciones)",
          Lazo = lazo, Cantidad = cantidad, media = mean(medidas[[medida]]$m[ks]),
          q025 = quantile(promedio, 0.025), q975 = quantile(promedio, 0.975), sd = NA)
      }
    }
  }
  # Contrastes cercanos - conocidos
  for (ref in c("destino", "origen")) {
    x <- b[[paste0("f_", ref)]] - b[[paste0("w_", ref)]]
    filas[[length(filas) + 1]] <- tibble(
      muestra = muestra, orden = 2.5, grupo = "Contrastes", Lazo = "Cercanos $-$ conocidos",
      Cantidad = paste0("$\\beta_f-\\beta_w$, ", ref),
      media = mean(x), q025 = quantile(x, 0.025), q975 = quantile(x, 0.975), sd = NA)
  }
}
tabla <- bind_rows(filas)

# Comparación: una fila por cantidad, con ambas muestras lado a lado. dif_en_sd es la
# diferencia en desviaciones estándar posteriores de la muestra completa (solo beta).
comparacion <- tabla %>% filter(muestra == "completa") %>% select(-muestra) %>%
  left_join(tabla %>% filter(muestra == "sin_imputados") %>% select(grupo, Lazo, Cantidad, media, q025, q975),
            by = c("grupo", "Lazo", "Cantidad"), suffix = c("_completa", "_sin_imputados")) %>%
  mutate(dif_en_sd = (media_sin_imputados - media_completa) / sd) %>%
  arrange(orden, Lazo == "Conocidos")
write_csv(comparacion, file.path(carpeta_tab, "comparacion_sin_imputados.csv"))
print(comparacion, n = Inf)


# 4. FILAS PARA EL RESUMEN DE LA ROBUSTEZ (script s7_9) -------------------------------------
resumen <- tabla %>%
  filter(muestra == "sin_imputados",
         Cantidad %in% c("$\\beta$ destino", "$\\beta$ origen", "$\\beta_d-\\beta_o$", "$\\omega^{\\text{prop}}$")) %>%
  transmute(especificacion = "Sin destinos imputados (N = 932)", grupo = "Muestra",
            cantidad = recode(Cantidad, "$\\beta$ destino" = "β destino", "$\\beta$ origen" = "β origen",
                              "$\\beta_d-\\beta_o$" = "β destino − β origen",
                              "$\\omega^{\\text{prop}}$" = "ω_prop promedio"),
            tipo = ifelse(Lazo == "Cercanos", "Lazos cercanos", "Conocidos"), media, q025, q975)
write_csv(resumen, "03_outputs/tablas/material_suplementario/s7_1_sin_imputados/resumen_robustez.csv")


# 5. TABLA S7.1 (LaTeX) ----------------------------------------------------------------------
# Formato de los números: coma decimal y signo menos de LaTeX.
coma <- function(x, d = 3) {
  texto <- formatC(round(x, d), format = "f", digits = d, decimal.mark = ",", big.mark = ".")
  texto <- gsub("^-", "$-$", texto)
  texto[is.na(x)] <- "--"
  texto
}
t <- comparacion %>%
  mutate(ref  = paste0(coma(media_completa), " [", coma(q025_completa), "; ", coma(q975_completa), "]"),
         sens = paste0(coma(media_sin_imputados), " [", coma(q025_sin_imputados), "; ", coma(q975_sin_imputados), "]"),
         de   = coma(dif_en_sd, 1))
filas_tex <- c()
for (g in unique(t$grupo)) {
  if (length(filas_tex) > 0) filas_tex <- c(filas_tex, "\\addlinespace")
  filas_tex <- c(filas_tex, paste0("\\multicolumn{5}{l}{\\textit{", g, "}} \\\\"))
  d <- t %>% filter(grupo == g)
  filas_tex <- c(filas_tex, paste0(d$Lazo, " & ", d$Cantidad, " & ", d$ref, " & ", d$sens, " & ", d$de, " \\\\"))
}
writeLines(c(
  "\\begin{table}[!htbp]", "\\centering", "\\scriptsize",
  "\\caption{Sensibilidad: egos con destino asignado desde el sostenedor del hogar excluidos}",
  "\\label{tab:S7_imputados}",
  "\\begin{adjustbox}{max width=\\linewidth}", "\\begin{threeparttable}",
  "\\begin{tabular}{llccc}", "\\toprule",
  "\\textbf{Lazo} & \\textbf{Cantidad} & \\textbf{Muestra completa ($N$ = 1.121)} & \\textbf{Sin imputados ($N$ = 932)} & \\textbf{Dif. (DE)} \\\\",
  "\\midrule", filas_tex, "\\bottomrule", "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  "\\item \\textit{Nota:} Se excluyen los 189 egos (16,9\\%) cuyo ISEI de destino proviene del sostenedor del hogar (Tabla~\\ref{tab:S1_fuente_destino}). Mismos modelos, priors y configuración de muestreo. Dif. (DE): diferencia entre ambas estimaciones en desviaciones estándar posteriores de la muestra completa. $\\omega^{\\text{prop}}$ y $\\Delta$: promedios sobre ocupaciones (estratos por terciles de ISEI, 9/9/9).",
  "\\end{tablenotes}", "\\end{threeparttable}", "\\end{adjustbox}", "\\end{table}"
), "03_outputs/latex/supmat/S7_1_sin_imputados.tex", useBytes = TRUE)
