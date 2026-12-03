# =============================================================================
# s7_7_similitud_saom.R
#
# Sensibilidad: métrica de similitud de los modelos SAOM.
# Material suplementario, sección S7.7 (Tabla S7.9, Figura S7.7).
#
# Los modelos estocásticos orientados al actor (SAOM, RSiena) miden la homofilia
# con una similitud, sim_ik = 1 - |ISEI_k - ISEI_ref| / R, donde R es el rango de
# la escala (ISEI-08: 89 - 10 = 79). Aquí se reemplaza la distancia absoluta por
# esa similitud (centrada en su media y con el mismo R para destino y origen) en
# el modelo completo. Como la similitud es una transformación lineal de la
# distancia, el modelo es el mismo con otra escala del coeficiente:
#   beta_sim = -(R / 10) * beta   <=>   beta = -(10 / R) * beta_sim
# Para que el prior también sea equivalente, beta_sim ~ N(0, R / 10).
# Se comparan beta (convertido a la escala de 10 puntos), el contraste destino -
# origen, omega_prop y los Delta de destino y origen con el modelo oficial. Los
# modelos sin destino y sin origen no dependen de la métrica, así que para los
# Delta se usan los oficiales.
#
# Modelo Stan: 01_scripts/stan/modelo_ard_general.stan.
# Ajustes: 03_outputs/estimaciones/material_suplementario/s7_7_similitud_saom (2 ajustes).
# Salidas: 03_outputs/tablas/material_suplementario/s7_7_similitud_saom/{similitud_saom,similitud_saom_por_ocupacion}.csv,
#          03_outputs/tablas/material_suplementario/s7_7_similitud_saom/resumen_robustez.csv (para s7_9),
#          03_outputs/latex/supmat/S7_9_similitud.tex,
#          03_outputs/figuras/supmat/S7_7_similitud (.pdf y .png)
# Tiempo: alrededor de 20 minutos (los dos ajustes).
# =============================================================================

library(tidyverse)
library(cmdstanr)
library(posterior)

carpeta_aj  <- "03_outputs/estimaciones/material_suplementario/s7_7_similitud_saom"
carpeta_tab <- "03_outputs/tablas/material_suplementario/s7_7_similitud_saom"
for (d in c(carpeta_aj, carpeta_tab, "03_outputs/latex/supmat", "03_outputs/figuras/supmat")) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}
datos <- readRDS("03_outputs/datos/datos_modelo.rds")
ocup <- datos$ocupaciones %>% mutate(label_isei = paste0(label, " (", ISEI_j, ")"))

R <- 89 - 10                # rango de la escala ISEI-08


# 1. ESTIMACIÓN ----------------------------------------------------------------------------------
# Similitud de destino y de origen (matrices N x K), centradas en su media.
sim_dest <- 1 - datos$Dabs_dest / R
sim_orig <- 1 - datos$Dabs_orig / R
D <- list(sim_dest - mean(sim_dest), sim_orig - mean(sim_orig))

modelo_stan <- cmdstan_model("01_scripts/stan/modelo_ard_general.stan", stanc_options = list("O1"))
socio <- c("Escolaridad", "Mujer", "Edad", "Tiene_hijos", "Pareja")

for (tipo in c("f", "w")) {
  archivo <- file.path(carpeta_aj, paste0("ajuste_", tipo, "_completo_similitud.rds"))
  if (file.exists(archivo)) next
  Y <- datos$Y_f
  if (tipo == "w") Y <- datos$Y_w
  datos_stan <- list(
    N = datos$N, K = 27, L_soc = 5, L_zona = 2, Y = t(Y),
    X_soc = datos$X_soc[, socio], X_zona = datos$X_zona, J = 2, D = D,
    log_mk = ocup$log_mk,
    nb = 1, G_om = 27, grupo_om = 1:27, prior_omega = 1,
    sd_pi = 2, sd_sigma_alpha = 2,
    sd_beta = R / 10)                                    # prior equivalente a beta ~ N(0, 1)

  ajuste <- modelo_stan$sample(
    data = datos_stan, chains = 4, parallel_chains = 4,
    iter_warmup = 1000, iter_sampling = 1000, adapt_delta = 0.95, max_treedepth = 12,
    init = 0.5, seed = 20263046 + (tipo == "w"), refresh = 200)

  saveRDS(list(id = "completo_similitud", tipo = tipo,
               draws = ajuste$draws(variables = c("mu_alpha", "sigma_alpha", "mu_alpha_norm", "C_norm", "pi_k",
                                                  "pi_k_norm", "b_marg", "tau_soc", "tau_zona", "delta_soc",
                                                  "delta_zona", "beta", "omega"), format = "draws_array"),
               sampler_diag = ajuste$sampler_diagnostics(format = "df"),
               diag_summary = ajuste$diagnostic_summary(quiet = TRUE),
               tiempo = ajuste$time()), archivo)
  file.remove(ajuste$output_files())
}


# 2. COMPARACIÓN CON EL MODELO OFICIAL ------------------------------------------------------------
filas <- list(); por_k <- list(); resumen <- list()
for (tipo in c("f", "w")) {
  lazo <- ifelse(tipo == "f", "Lazos cercanos", "Conocidos")
  omega <- list()
  for (modelo in c("barrier", "completo", "sin_destino", "sin_origen")) {
    aj <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_", modelo, ".rds"))
    omega[[modelo]] <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "omega")))
    if (modelo == "completo") {
      b_of <- list(destino = as.numeric(subset_draws(aj$draws, variable = "beta_dest")),
                   origen  = as.numeric(subset_draws(aj$draws, variable = "beta_orig")))
    }
  }
  sim <- readRDS(file.path(carpeta_aj, paste0("ajuste_", tipo, "_completo_similitud.rds")))
  omega[["similitud"]] <- unclass(as_draws_matrix(subset_draws(sim$draws, variable = "omega")))
  b_sim <- list(destino = as.numeric(subset_draws(sim$draws, variable = "beta[1]")),
                origen  = as.numeric(subset_draws(sim$draws, variable = "beta[2]")))

  # Coeficientes en la escala propia y convertidos a la escala de 10 puntos de distancia
  b_conv <- list()
  for (ref in c("destino", "origen")) {
    b_conv[[ref]] <- -(10 / R) * b_sim[[ref]]
    filas[[length(filas) + 1]] <- tibble(
      tipo = tipo, cantidad = paste("beta", ref),
      sim_media = mean(b_sim[[ref]]), sim_q025 = quantile(b_sim[[ref]], 0.025), sim_q975 = quantile(b_sim[[ref]], 0.975),
      conv_media = mean(b_conv[[ref]]), conv_q025 = quantile(b_conv[[ref]], 0.025), conv_q975 = quantile(b_conv[[ref]], 0.975),
      of_media = mean(b_of[[ref]]), of_q025 = quantile(b_of[[ref]], 0.025), of_q975 = quantile(b_of[[ref]], 0.975))
  }
  dif_conv <- b_conv$destino - b_conv$origen
  dif_of <- b_of$destino - b_of$origen
  filas[[length(filas) + 1]] <- tibble(
    tipo = tipo, cantidad = "destino - origen",
    conv_media = mean(dif_conv), conv_q025 = quantile(dif_conv, 0.025), conv_q975 = quantile(dif_conv, 0.975),
    of_media = mean(dif_of), of_q025 = quantile(dif_of, 0.025), of_q975 = quantile(dif_of, 0.975))

  # omega_prop (con medias posteriores) y Delta de destino y origen
  ob <- omega$barrier
  prop <- list()
  for (modelo in c("completo", "similitud", "sin_destino", "sin_origen")) {
    prop[[modelo]] <- (colMeans(ob) - colMeans(omega[[modelo]])) / (colMeans(ob) - 1)
  }
  prop_sim_d <- rowMeans((ob - omega$similitud) / (ob - 1))
  por_k[[tipo]] <- ocup %>% transmute(tipo = tipo, k, label_isei,
                                      prop_oficial = prop$completo, prop_similitud = prop$similitud)
  filas[[length(filas) + 1]] <- tibble(tipo = tipo, cantidad = "omega_prop promedio",
                                       conv_media = mean(prop$similitud), of_media = mean(prop$completo))
  for (bloque in c("destino", "origen")) {
    sin <- prop[[paste0("sin_", bloque)]]
    filas[[length(filas) + 1]] <- tibble(tipo = tipo, cantidad = paste("Delta", bloque),
                                         conv_media = mean(prop$similitud - sin), of_media = mean(prop$completo - sin))
  }

  # Filas para el resumen de la robustez (s7_9), con beta en la escala de 10 puntos
  resumen[[tipo]] <- tibble(
    especificacion = "Similitud SAOM (β en escala de 10 puntos)", grupo = "Métrica",
    cantidad = c("β destino", "β origen", "β destino − β origen", "ω_prop promedio"),
    tipo = lazo,
    media = c(mean(b_conv$destino), mean(b_conv$origen), mean(dif_conv), mean(prop$similitud)),
    q025 = c(quantile(b_conv$destino, 0.025), quantile(b_conv$origen, 0.025), quantile(dif_conv, 0.025), quantile(prop_sim_d, 0.025)),
    q975 = c(quantile(b_conv$destino, 0.975), quantile(b_conv$origen, 0.975), quantile(dif_conv, 0.975), quantile(prop_sim_d, 0.975)))
}
res <- bind_rows(filas)
pk <- bind_rows(por_k)
write_csv(res, file.path(carpeta_tab, "similitud_saom.csv"))
write_csv(pk, file.path(carpeta_tab, "similitud_saom_por_ocupacion.csv"))
write_csv(bind_rows(resumen), "03_outputs/tablas/material_suplementario/s7_7_similitud_saom/resumen_robustez.csv")
print(res, width = Inf)


# 3. TABLA S7.9 (LaTeX) -------------------------------------------------------------------------
coma <- function(x, d = 3) {
  texto <- formatC(round(x, d), format = "f", digits = d, decimal.mark = ",", big.mark = ".")
  texto <- gsub("^-", "$-$", texto)
  texto[is.na(x)] <- "--"
  texto
}
nombres <- c("beta destino" = "$\\beta$ destino", "beta origen" = "$\\beta$ origen",
             "destino - origen" = "$\\beta_d-\\beta_o$", "omega_prop promedio" = "$\\omega^{\\text{prop}}$ promedio",
             "Delta destino" = "$\\Delta\\omega^{\\text{prop}}$ destino", "Delta origen" = "$\\Delta\\omega^{\\text{prop}}$ origen")
# Celda "media [q2,5; q97,5]" cuando hay intervalo; solo la media cuando no lo hay.
t <- res %>% mutate(
  Cantidad = nombres[cantidad],
  Sim  = ifelse(is.na(sim_media), "--", paste0(coma(sim_media), " [", coma(sim_q025), "; ", coma(sim_q975), "]")),
  Conv = ifelse(is.na(conv_q025), coma(conv_media), paste0(coma(conv_media), " [", coma(conv_q025), "; ", coma(conv_q975), "]")),
  Of   = ifelse(is.na(of_q025), coma(of_media), paste0(coma(of_media), " [", coma(of_q025), "; ", coma(of_q975), "]")))
filas_tex <- c()
for (tipo in c("f", "w")) {
  if (length(filas_tex) > 0) filas_tex <- c(filas_tex, "\\addlinespace")
  filas_tex <- c(filas_tex, paste0("\\multicolumn{4}{l}{\\textit{", ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), "}} \\\\"))
  d <- t %>% filter(tipo == !!tipo)
  filas_tex <- c(filas_tex, paste0(d$Cantidad, " & ", d$Sim, " & ", d$Conv, " & ", d$Of, " \\\\"))
}
writeLines(c(
  "\\begin{table}[!htbp]", "\\centering", "\\scriptsize",
  "\\caption{Sensibilidad: similitud de los SAOM en lugar de la distancia absoluta}",
  "\\label{tab:S7_similitud}",
  "\\begin{adjustbox}{max width=\\linewidth}", "\\begin{threeparttable}",
  "\\begin{tabular}{lccc}", "\\toprule",
  "\\textbf{Cantidad} & \\textbf{Similitud (escala propia)} & \\textbf{Similitud, por 10 pts de distancia} & \\textbf{Oficial (distancia / 10)} \\\\",
  "\\midrule", filas_tex, "\\bottomrule", "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  "\\item \\textit{Nota:} Similitud $=1-|\\text{ISEI}_k-\\text{ISEI}_{\\text{ref}}|/R$, con $R=79$ (rango de la escala ISEI-08), centrada en su media y con el mismo $R$ para destino y origen; prior $\\beta\\sim N(0;\\,7{,}9)$, equivalente al oficial. Segunda columna: $-(10/R)\\,\\beta_{\\text{sim}}$, comparable con la tercera. Los $\\Delta\\omega^{\\text{prop}}$ usan los modelos oficiales sin destino y sin origen, que no dependen de la métrica. Medias posteriores e IC al 95\\%.",
  "\\end{tablenotes}", "\\end{threeparttable}", "\\end{adjustbox}", "\\end{table}"
), "03_outputs/latex/supmat/S7_9_similitud.tex", useBytes = TRUE)


# 4. FIGURA S7.7: omega_prop por ocupación con ambas métricas --------------------------------------
d <- pk %>% mutate(lazo = factor(ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), levels = c("Lazos cercanos", "Conocidos")))
fig <- ggplot(d, aes(x = prop_oficial, y = prop_similitud, colour = lazo)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", linewidth = 0.3, colour = "grey30") +
  geom_point(size = 1.1) +
  scale_colour_manual(values = c("Lazos cercanos" = "#9C2B1B", "Conocidos" = "#002B5B")) +
  coord_equal() +
  scale_x_continuous(labels = function(x) gsub("^-", "\u2212", format(x, decimal.mark = ","))) +
  scale_y_continuous(labels = function(x) gsub("^-", "\u2212", format(x, decimal.mark = ","))) +
  labs(x = "ω_prop, distancia absoluta (oficial)", y = "ω_prop, similitud SAOM", caption = "Fuente: SSCNPA (2025)") +
  theme_bw(base_size = 7, base_family = "serif") +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom", legend.title = element_blank())
ggsave("03_outputs/figuras/supmat/S7_7_similitud.pdf", fig, device = cairo_pdf, width = 10, height = 8, units = "cm")
ggsave("03_outputs/figuras/supmat/S7_7_similitud.png", fig, width = 10, height = 8, units = "cm", dpi = 400, bg = "white")
