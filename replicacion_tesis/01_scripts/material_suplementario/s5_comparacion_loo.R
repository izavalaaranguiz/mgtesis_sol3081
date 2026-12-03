# =============================================================================
# s5_comparacion_loo.R
#
# Comparación de ajuste entre modelos mediante validación cruzada leave-one-out
# (LOO-CV), como en Baum (2025, Tabla 2). Material suplementario, sección S5
# (Tabla S5.1). Las cifras también se citan en el texto principal.
#
# Se comparan tres modelos, para cada tipo de lazo:
#   1. Prevalencia de grupo (Poisson, sin sobredispersión; "Null Model" de Zheng et al. 2006):
#      y_ik ~ Poisson(exp(alpha_i + log m_k + pi_k))
#   2. Efectos de barrera: binomial negativa con una omega por ocupación.
#   3. Modelo de covariables (modelo completo de la tesis).
# Los ajustes de 02_estimacion_modelos.R no guardan los alpha_i, que se necesitan
# para la log-verosimilitud de cada celda; por eso los tres modelos se vuelven a
# estimar aquí guardando alpha (mismo modelo y misma configuración de muestreo).
#
# La observación que se deja fuera es una celda ego-ocupación (N x K = 30.267
# celdas). LOO-CV = -2 x elpd_loo (escala de desvío: menor es mejor). Ward et al.
# (2026) advierten que en modelos ARD con un parámetro por ego la aproximación
# PSIS puede ser inestable; por eso se informa el porcentaje de celdas con k de
# Pareto mayor que 0,7.
#
# Modelo Stan: 01_scripts/stan/modelo_ard_general.stan.
# Ajustes: 03_outputs/estimaciones/material_suplementario/s5_loo (6 ajustes, alrededor de 40 MB cada uno).
# Salidas: 03_outputs/estimaciones/material_suplementario/s5_loo/loo_resultados.rds (objetos de loo),
#          03_outputs/tablas/material_suplementario/s5_loo/tabla_loo.csv,
#          03_outputs/latex/supmat/S5_1_loo.tex
# Tiempo: alrededor de 35 minutos para los ajustes y unos 5 minutos para el cálculo de LOO.
# Requiere el paquete loo y unos 2 GB de memoria libre. Los valores de LOO pueden
# variar en la primera cifra decimal según la versión del paquete loo.
# =============================================================================

library(tidyverse)
library(cmdstanr)
library(posterior)
library(loo)

carpeta_aj  <- "03_outputs/estimaciones/material_suplementario/s5_loo"
carpeta_tab <- "03_outputs/tablas/material_suplementario/s5_loo"
for (d in c(carpeta_aj, carpeta_tab, "03_outputs/latex/supmat")) dir.create(d, showWarnings = FALSE, recursive = TRUE)
datos <- readRDS("03_outputs/datos/datos_modelo.rds")
N <- datos$N
socio <- c("Escolaridad", "Mujer", "Edad", "Tiene_hijos", "Pareja")


# 1. ESTIMACIÓN ----------------------------------------------------------------------------------
# Semillas de lazos cercanos; en conocidos se suma 1.
modelos <- c("prevalencia", "barrera", "completo")
semillas <- c(prevalencia = 20262266, barrera = 20261839, completo = 20261971)

modelo_stan <- cmdstan_model("01_scripts/stan/modelo_ard_general.stan", stanc_options = list("O1"))

for (modelo in modelos) {
  for (tipo in c("f", "w")) {
    archivo <- file.path(carpeta_aj, paste0("ajuste_", tipo, "_", modelo, ".rds"))
    if (file.exists(archivo)) next

    Y <- datos$Y_f
    if (tipo == "w") Y <- datos$Y_w
    X_soc  <- datos$X_soc[, 0, drop = FALSE]
    X_zona <- datos$X_zona[, 0, drop = FALSE]
    D <- list()
    if (modelo == "completo") {
      X_soc  <- datos$X_soc[, socio]
      X_zona <- datos$X_zona
      D <- list(datos$Dabs_dest / 10, datos$Dabs_orig / 10)
    }
    datos_stan <- list(
      N = N, K = 27, L_soc = ncol(X_soc), L_zona = ncol(X_zona), Y = t(Y),
      X_soc = X_soc, X_zona = X_zona, J = length(D), D = D,
      log_mk = datos$ocupaciones$log_mk,
      nb = ifelse(modelo == "prevalencia", 0, 1),       # Poisson solo en el modelo de prevalencia
      G_om = 27, grupo_om = 1:27, prior_omega = 1,
      sd_pi = 2, sd_sigma_alpha = 2, sd_beta = 1)

    ajuste <- modelo_stan$sample(
      data = datos_stan, chains = 4, parallel_chains = 4,
      iter_warmup = 1000, iter_sampling = 1000, adapt_delta = 0.95, max_treedepth = 12,
      init = 0.5, seed = semillas[[modelo]] + (tipo == "w"), refresh = 200)

    # Aquí sí se guardan los alpha_i
    variables <- c("mu_alpha", "sigma_alpha", "mu_alpha_norm", "C_norm", "pi_k", "pi_k_norm",
                   "b_marg", "tau_zona", "omega", "alpha")
    if (modelo == "completo") variables <- c(variables, "beta", "tau_soc", "delta_soc", "delta_zona")
    saveRDS(list(id = modelo, tipo = tipo,
                 draws = ajuste$draws(variables = variables, format = "draws_array"),
                 sampler_diag = ajuste$sampler_diagnostics(format = "df"),
                 diag_summary = ajuste$diagnostic_summary(quiet = TRUE),
                 tiempo = ajuste$time()), archivo)
    file.remove(ajuste$output_files())
  }
}


# 2. LOG-VEROSIMILITUD POR CELDA Y LOO ---------------------------------------------------------
# Para cada ajuste se usan 1.000 draws equiespaciados. En cada draw s y celda
# (i, k) se calcula
#   log mu_ik = alpha_i + log m_k + pi_k + sum_l delta_lk X_li + beta_dest D_dest_ik + beta_orig D_orig_ik
# y la log-densidad del conteo observado (binomial negativa con varianza
# omega_k mu_ik, o Poisson). El resultado es una matriz de 1.000 x 30.267.
# Los objetos de loo se guardan en loo_resultados.rds; si ya existen, no se recalculan.
archivo_loo <- file.path(carpeta_aj, "loo_resultados.rds")
resultados <- list()
if (file.exists(archivo_loo)) resultados <- readRDS(archivo_loo)

for (tipo in c("f", "w")) {
  for (modelo in modelos) {
    clave <- paste(tipo, modelo, sep = "_")
    if (!is.null(resultados[[clave]])) next
    aj <- readRDS(file.path(carpeta_aj, paste0("ajuste_", tipo, "_", modelo, ".rds")))
    Y <- datos$Y_f
    if (tipo == "w") Y <- datos$Y_w

    # Draws equiespaciados y cadena de cada uno (para la eficiencia relativa)
    n_total <- ndraws(aj$draws)
    n_cadenas <- nchains(aj$draws)
    idx <- unique(round(seq(1, n_total, length.out = 1000)))
    cadena <- rep(1:n_cadenas, each = n_total / n_cadenas)[idx]

    alpha <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "alpha")))[idx, ]     # draws x N
    pik   <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "pi_k")))[idx, ]      # draws x K
    omega <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "omega")))[idx, ]     # draws x K
    if (modelo == "completo") {
      delta_soc  <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "delta_soc")))[idx, ]
      delta_zona <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "delta_zona")))[idx, ]
      beta       <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "beta")))[idx, ]
    }

    ll <- matrix(NA_real_, length(idx), N * 27)
    for (k in 1:27) {
      eta <- alpha + (datos$ocupaciones$log_mk[k] + pik[, k])            # draws x N
      if (modelo == "completo") {
        eta <- eta + delta_soc[, sprintf("delta_soc[%d,%d]", 1:5, k)] %*% t(datos$X_soc[, socio])
        eta <- eta + delta_zona[, sprintf("delta_zona[%d,%d]", 1:2, k)] %*% t(datos$X_zona)
        eta <- eta + outer(beta[, 1], datos$Dabs_dest[, k] / 10) + outer(beta[, 2], datos$Dabs_orig[, k] / 10)
      }
      mu <- exp(eta)
      y <- matrix(Y[, k], nrow(mu), N, byrow = TRUE)
      columnas <- (k - 1) * N + 1:N
      if (modelo == "prevalencia") {
        ll[, columnas] <- dpois(y, mu, log = TRUE)
      } else {
        theta <- omega[, k] - 1                                           # varianza = omega * mu
        ll[, columnas] <- dnbinom(y, size = mu / theta, mu = mu, log = TRUE)
      }
    }
    r_eff <- relative_eff(exp(ll), chain_id = cadena)
    resultados[[clave]] <- loo(ll, r_eff = r_eff)
    saveRDS(resultados, archivo_loo)
    rm(ll, r_eff); invisible(gc())
  }
}


# 3. TABLA DE COMPARACIÓN ---------------------------------------------------------------------
# dif_elpd: elpd del modelo menos elpd del completo (negativo = peor ajuste);
# dif_se: error estándar de esa diferencia (loo_compare).
filas <- list()
for (tipo in c("f", "w")) {
  completo <- resultados[[paste0(tipo, "_completo")]]
  for (modelo in modelos) {
    r <- resultados[[paste(tipo, modelo, sep = "_")]]
    dif_se <- NA
    if (modelo != "completo") dif_se <- loo_compare(completo, r)[2, "se_diff"]
    filas[[length(filas) + 1]] <- tibble(
      tipo = tipo, modelo = modelo,
      looic = r$estimates["looic", "Estimate"], looic_se = r$estimates["looic", "SE"],
      elpd = r$estimates["elpd_loo", "Estimate"], p_loo = r$estimates["p_loo", "Estimate"],
      dif_elpd = r$estimates["elpd_loo", "Estimate"] - completo$estimates["elpd_loo", "Estimate"],
      dif_se = dif_se,
      pct_k07 = 100 * mean(pareto_k_values(r) > 0.7))
  }
}
tabla_loo <- bind_rows(filas)
write_csv(tabla_loo, file.path(carpeta_tab, "tabla_loo.csv"))
print(tabla_loo)


# 4. TABLA S5.1 (LaTeX) -------------------------------------------------------------------------
coma <- function(x, d = 3) {
  texto <- formatC(round(x, d), format = "f", digits = d, decimal.mark = ",", big.mark = ".")
  texto <- gsub("^-", "$-$", texto)
  texto[is.na(x)] <- "--"
  texto
}
nombres <- c(prevalencia = "Prevalencia de grupo (Poisson)", barrera = "Efectos de barrera",
             completo = "Covariate Model (completo)")
filas_tex <- c()
for (tipo in c("f", "w")) {
  if (length(filas_tex) > 0) filas_tex <- c(filas_tex, "\\addlinespace")
  filas_tex <- c(filas_tex, paste0("\\multicolumn{5}{l}{\\textit{", ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), "}} \\\\"))
  d <- tabla_loo %>% filter(tipo == !!tipo)
  dif <- ifelse(d$modelo == "completo", "0", paste0(coma(d$dif_elpd, 1), " (", coma(d$dif_se, 1), ")"))
  filas_tex <- c(filas_tex, paste0(nombres[d$modelo], " & ", coma(d$looic, 1), " (", coma(d$looic_se, 1), ") & ",
                                   coma(d$p_loo, 1), " & ", dif, " & ", coma(d$pct_k07, 1), " \\\\"))
}
writeLines(c(
  "\\begin{table}[!htbp]", "\\centering", "\\footnotesize",
  "\\caption{Comparación de modelos mediante validación cruzada \\textit{leave-one-out}}",
  "\\label{tab:S5_loo}",
  "\\begin{adjustbox}{max width=\\linewidth}", "\\begin{threeparttable}",
  "\\begin{tabular}{lcccc}", "\\toprule",
  "\\textbf{Modelo} & \\textbf{LOO-CV (EE)} & \\textbf{$p_{\\text{loo}}$} & \\textbf{$\\Delta$elpd vs. completo (EE)} & \\textbf{\\% $\\hat{k}>0{,}7$} \\\\",
  "\\midrule", filas_tex, "\\bottomrule", "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  "\\item \\textit{Nota:} LOO-CV $=-2\\,\\widehat{\\text{elpd}}_{\\text{loo}}$ (menor es mejor), como en \\textcite{baum2025}. La unidad que se deja fuera es la celda ego--ocupación. $p_{\\text{loo}}$: número efectivo de parámetros. $\\Delta$elpd: diferencia de densidad predictiva respecto del modelo completo (negativa = peor ajuste). Se usan 1000 draws posteriores equiespaciados por modelo. Última columna: porcentaje de celdas con parámetro $\\hat{k}$ de Pareto mayor que 0,7, donde la aproximación PSIS es poco confiable \\parencite{ward2026}.",
  "\\end{tablenotes}", "\\end{threeparttable}", "\\end{adjustbox}", "\\end{table}"
), "03_outputs/latex/supmat/S5_1_loo.tex", useBytes = TRUE)
