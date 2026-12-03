# =============================================================================
# s7_4_ocupaciones_servicio.R
#
# Sensibilidad: exclusión de ocupaciones de servicio de uso cotidiano.
# Material suplementario, sección S7.4 (Tablas S7.5 y S7.6, Figura S7.4).
#
# Electricistas, mecánicos y contadores son ocupaciones a las que se recurre como
# clientes, de modo que el contacto con ellas puede depender poco de la posición
# del ego. Se reestiman los modelos de barrera y completo sin esas tres
# ocupaciones y se comparan con el modelo oficial en las mismas ocupaciones.
# Además se revisa si la forma de U de la sobredispersión basal por estrato
# (hipótesis H2: el estrato medio es el menos segregado) depende de ellas.
#
# Modelo Stan: 01_scripts/stan/modelo_ard_general.stan.
# Ajustes: 03_outputs/estimaciones/material_suplementario/s7_4_servicios (4 ajustes).
# Salidas: 03_outputs/tablas/material_suplementario/s7_4_servicios/{servicios_resumen,servicios_por_ocupacion,
#          forma_U_con_sin_servicios}.csv,
#          03_outputs/tablas/material_suplementario/s7_4_servicios/resumen_robustez.csv (para s7_9),
#          03_outputs/latex/supmat/S7_5_servicios.tex y S7_6_forma_U_servicios.tex,
#          03_outputs/figuras/supmat/S7_4_servicios (.pdf y .png)
# Tiempo: alrededor de 20 minutos (los cuatro ajustes).
# =============================================================================

library(tidyverse)
library(cmdstanr)
library(posterior)

carpeta_aj  <- "03_outputs/estimaciones/material_suplementario/s7_4_servicios"
carpeta_tab <- "03_outputs/tablas/material_suplementario/s7_4_servicios"
for (d in c(carpeta_aj, carpeta_tab, "03_outputs/latex/supmat", "03_outputs/figuras/supmat")) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}
datos <- readRDS("03_outputs/datos/datos_modelo.rds")
ocup <- datos$ocupaciones

excluidas <- c("electr", "mecanico", "contador")
ks <- which(!(ocup$ocupacion %in% excluidas))          # 24 ocupaciones que se conservan
etiqueta <- "Sin electricistas, mecánicos y contadores"
semillas <- c(barrera = 20263342, completo = 20263474) # en conocidos se suma 1


# 1. ESTIMACIÓN ----------------------------------------------------------------------------------
modelo_stan <- cmdstan_model("01_scripts/stan/modelo_ard_general.stan", stanc_options = list("O1"))
socio <- c("Escolaridad", "Mujer", "Edad", "Tiene_hijos", "Pareja")

for (tipo in c("f", "w")) {
  for (modelo in c("barrera", "completo")) {
    archivo <- file.path(carpeta_aj, paste0("ajuste_", tipo, "_", modelo, "_sin_servicios.rds"))
    if (file.exists(archivo)) next

    Y <- datos$Y_f[, ks]
    if (tipo == "w") Y <- datos$Y_w[, ks]
    if (modelo == "barrera") {
      X_soc  <- datos$X_soc[, 0, drop = FALSE]
      X_zona <- datos$X_zona[, 0, drop = FALSE]
      D <- list()
    }
    if (modelo == "completo") {
      X_soc  <- datos$X_soc[, socio]
      X_zona <- datos$X_zona
      D <- list(datos$Dabs_dest[, ks] / 10, datos$Dabs_orig[, ks] / 10)
    }
    datos_stan <- list(
      N = datos$N, K = length(ks), L_soc = ncol(X_soc), L_zona = ncol(X_zona), Y = t(Y),
      X_soc = X_soc, X_zona = X_zona, J = length(D), D = D,
      log_mk = ocup$log_mk[ks],
      nb = 1, G_om = length(ks), grupo_om = 1:length(ks), prior_omega = 1,
      sd_pi = 2, sd_sigma_alpha = 2, sd_beta = 1)

    ajuste <- modelo_stan$sample(
      data = datos_stan, chains = 4, parallel_chains = 4,
      iter_warmup = 1000, iter_sampling = 1000, adapt_delta = 0.95, max_treedepth = 12,
      init = 0.5, seed = semillas[[modelo]] + (tipo == "w"), refresh = 200)

    variables <- c("mu_alpha", "sigma_alpha", "mu_alpha_norm", "C_norm", "pi_k", "pi_k_norm",
                   "b_marg", "tau_zona", "omega")
    if (modelo == "completo") variables <- c(variables, "beta", "tau_soc", "delta_soc", "delta_zona")
    saveRDS(list(id = paste0(modelo, "_sin_servicios"), tipo = tipo, ocupaciones = ks,
                 draws = ajuste$draws(variables = variables, format = "draws_array"),
                 sampler_diag = ajuste$sampler_diagnostics(format = "df"),
                 diag_summary = ajuste$diagnostic_summary(quiet = TRUE),
                 tiempo = ajuste$time()), archivo)
    file.remove(ajuste$output_files())
  }
}


# 2. COMPARACIÓN CON EL MODELO OFICIAL --------------------------------------------------------
filas <- list(); por_k <- list(); resumen <- list(); forma_u <- list()
for (tipo in c("f", "w")) {
  lazo <- ifelse(tipo == "f", "Lazos cercanos", "Conocidos")
  ob <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_barrier.rds"))
  oc <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_completo.rds"))
  omega_b <- unclass(as_draws_matrix(subset_draws(ob$draws, variable = "omega")))
  omega_c <- unclass(as_draws_matrix(subset_draws(oc$draws, variable = "omega")))
  prop_oficial <- (colMeans(omega_b) - colMeans(omega_c)) / (colMeans(omega_b) - 1)

  ab <- readRDS(file.path(carpeta_aj, paste0("ajuste_", tipo, "_barrera_sin_servicios.rds")))
  ac <- readRDS(file.path(carpeta_aj, paste0("ajuste_", tipo, "_completo_sin_servicios.rds")))
  sb <- unclass(as_draws_matrix(subset_draws(ab$draws, variable = "omega")))
  sc <- unclass(as_draws_matrix(subset_draws(ac$draws, variable = "omega")))
  prop_m <- (colMeans(sb) - colMeans(sc)) / (colMeans(sb) - 1)
  prop_d <- rowMeans((sb - sc) / (sb - 1))
  beta <- unclass(as_draws_matrix(subset_draws(ac$draws, variable = "beta")))   # 1 destino, 2 origen

  por_k[[tipo]] <- tibble(tipo = tipo, variante = "sin_servicios", k = ks, prop_sens = prop_m,
                          prop_oficial = prop_oficial[ks])
  filas[[tipo]] <- tibble(
    tipo = tipo, variante = "sin_servicios", n_ocup = length(ks),
    prop_sens = mean(prop_m), prop_sens_q025 = quantile(prop_d, 0.025), prop_sens_q975 = quantile(prop_d, 0.975),
    prop_oficial_mismas = mean(prop_oficial[ks]),
    b_destino = mean(beta[, 1]), b_destino_q025 = quantile(beta[, 1], 0.025),
    b_destino_q975 = quantile(beta[, 1], 0.975),
    b_destino_oficial = mean(as.numeric(subset_draws(oc$draws, variable = "beta_dest"))),
    b_origen = mean(beta[, 2]), b_origen_q025 = quantile(beta[, 2], 0.025),
    b_origen_q975 = quantile(beta[, 2], 0.975),
    b_origen_oficial = mean(as.numeric(subset_draws(oc$draws, variable = "beta_orig"))))

  dif <- beta[, 1] - beta[, 2]
  resumen[[tipo]] <- tibble(
    especificacion = etiqueta, grupo = "Sensibilidad: exclusión de ocupaciones de servicio de uso cotidiano",
    cantidad = c("β destino", "β origen", "β destino − β origen", "ω_prop promedio"),
    tipo = lazo,
    media = c(mean(beta[, 1]), mean(beta[, 2]), mean(dif), mean(prop_m)),
    q025 = c(quantile(beta[, 1], 0.025), quantile(beta[, 2], 0.025), quantile(dif, 0.025), quantile(prop_d, 0.025)),
    q975 = c(quantile(beta[, 1], 0.975), quantile(beta[, 2], 0.975), quantile(dif, 0.975), quantile(prop_d, 0.975)))

  # Forma de U: promedio de las medias posteriores de omega_k basal en cada estrato (7/9/11),
  # con las 27 ocupaciones y sin las de servicio.
  for (e in c("Alto", "Medio", "Bajo")) {
    forma_u[[length(forma_u) + 1]] <- tibble(
      tipo = tipo, estrato = e,
      omega_oficial = mean(colMeans(omega_b)[ocup$estrato == e]),
      omega_sin_servicios = mean(colMeans(sb)[ocup$estrato[ks] == e]))
  }
}
res <- bind_rows(filas)
forma_u <- bind_rows(forma_u)
write_csv(res, file.path(carpeta_tab, "servicios_resumen.csv"))
write_csv(bind_rows(por_k), file.path(carpeta_tab, "servicios_por_ocupacion.csv"))
write_csv(forma_u, file.path(carpeta_tab, "forma_U_con_sin_servicios.csv"))
write_csv(bind_rows(resumen), "03_outputs/tablas/material_suplementario/s7_4_servicios/resumen_robustez.csv")
print(res, width = Inf); print(forma_u)


# 3. TABLAS S7.5 Y S7.6 (LaTeX) ----------------------------------------------------------------
coma <- function(x, d = 3) {
  texto <- formatC(round(x, d), format = "f", digits = d, decimal.mark = ",", big.mark = ".")
  texto <- gsub("^-", "$-$", texto)
  texto[is.na(x)] <- "--"
  texto
}
filas_tex <- c()
for (tipo in c("f", "w")) {
  if (length(filas_tex) > 0) filas_tex <- c(filas_tex, "\\addlinespace")
  filas_tex <- c(filas_tex, paste0("\\multicolumn{6}{l}{\\textit{", ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), "}} \\\\"))
  d <- res %>% filter(tipo == !!tipo)
  filas_tex <- c(filas_tex, paste0(
    etiqueta, " & ", d$n_ocup, " & ",
    coma(d$b_destino), " [", coma(d$b_destino_q025), "; ", coma(d$b_destino_q975), "] & ",
    coma(d$b_origen), " [", coma(d$b_origen_q025), "; ", coma(d$b_origen_q975), "] & ",
    coma(d$prop_sens), " [", coma(d$prop_sens_q025), "; ", coma(d$prop_sens_q975), "] & ",
    coma(d$prop_oficial_mismas), " \\\\"))
}
nota_beta <- paste0("cercanos: ", coma(res$b_destino_oficial[1]), " y ", coma(res$b_origen_oficial[1]),
                    "; conocidos: ", coma(res$b_destino_oficial[2]), " y ", coma(res$b_origen_oficial[2]))
writeLines(c(
  "\\begin{table}[!htbp]", "\\centering", "\\scriptsize",
  "\\caption{Sensibilidad: exclusión de ocupaciones de servicio de uso cotidiano}",
  "\\label{tab:S7_servicios}",
  "\\begin{adjustbox}{max width=\\linewidth}", "\\begin{threeparttable}",
  "\\begin{tabular}{lccccc}", "\\toprule",
  "\\textbf{Variante} & \\textbf{$K$} & \\textbf{$\\beta$ destino} & \\textbf{$\\beta$ origen} & \\textbf{$\\omega^{\\text{prop}}$ promedio} & \\textbf{Oficial, mismas ocup.} \\\\",
  "\\midrule", filas_tex, "\\bottomrule", "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  paste0("\\item \\textit{Nota:} Modelos de barrera y completo reestimados sin las ocupaciones indicadas ($K$ = ocupaciones restantes). $\\omega^{\\text{prop}}$ promedio: media sobre las $K$ ocupaciones restantes; la última columna promedia el $\\omega^{\\text{prop}}_k$ del modelo oficial en esas mismas ocupaciones. $\\beta$ del modelo oficial (destino y origen): ",
         nota_beta, ". "),
  "\\end{tablenotes}", "\\end{threeparttable}", "\\end{adjustbox}", "\\end{table}"
), "03_outputs/latex/supmat/S7_5_servicios.tex", useBytes = TRUE)

filas_tex <- c()
for (e in c("Alto", "Medio", "Bajo")) {
  f <- forma_u %>% filter(tipo == "f", estrato == e)
  w <- forma_u %>% filter(tipo == "w", estrato == e)
  filas_tex <- c(filas_tex, paste0(e, " & ", coma(f$omega_oficial, 2), " & ", coma(f$omega_sin_servicios, 2), " & ",
                                   coma(w$omega_oficial, 2), " & ", coma(w$omega_sin_servicios, 2), " \\\\"))
}
writeLines(c(
  "\\begin{table}[!htbp]", "\\centering", "\\footnotesize",
  "\\caption{Sobredispersión basal promedio por estrato, con y sin ocupaciones de servicio}",
  "\\label{tab:S7_formaU}",
  "\\begin{adjustbox}{max width=\\linewidth}", "\\begin{threeparttable}",
  "\\begin{tabular}{lcccc}", "\\toprule",
  "& \\multicolumn{2}{c}{\\textbf{Lazos cercanos}} & \\multicolumn{2}{c}{\\textbf{Conocidos}} \\\\\\cmidrule(lr){2-3}\\cmidrule(lr){4-5} \\textbf{Estrato (7/9/11)} & 27 ocup. & Sin servicio & 27 ocup. & Sin servicio \\\\",
  "\\midrule", filas_tex, "\\bottomrule", "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  "\\item \\textit{Nota:} Promedio de las medias posteriores de $\\omega_k$ del modelo de barrera en cada estrato. Sin servicio: modelo reestimado sin electricistas y contadores (estrato medio) ni mecánicos (estrato bajo). Si la forma de U de H2 dependiera de estas ocupaciones, el estrato medio dejaría de ser el menos segregado.",
  "\\end{tablenotes}", "\\end{threeparttable}", "\\end{adjustbox}", "\\end{table}"
), "03_outputs/latex/supmat/S7_6_forma_U_servicios.tex", useBytes = TRUE)


# 4. FIGURA S7.4: omega_prop por ocupación, con y sin las ocupaciones de servicio -------------
d <- bind_rows(por_k) %>%
  mutate(lazo = factor(ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), levels = c("Lazos cercanos", "Conocidos")))
fig <- ggplot(d, aes(x = prop_oficial, y = prop_sens)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", linewidth = 0.3, colour = "grey30") +
  geom_point(size = 1.1, colour = "#9C2B1B") +
  scale_x_continuous(labels = function(x) gsub("^-", "\u2212", format(x, decimal.mark = ","))) +
  scale_y_continuous(labels = function(x) gsub("^-", "\u2212", format(x, decimal.mark = ","))) +
  facet_wrap(~lazo) + coord_equal() +
  labs(x = "ω_prop, modelo oficial (27 ocupaciones)", y = "ω_prop, sin las ocupaciones de servicio",
       caption = "Fuente: SSCNPA (2025)") +
  theme_bw(base_size = 7, base_family = "serif") +
  theme(panel.grid.minor = element_blank(),
        strip.background = element_rect(fill = "grey70", colour = NA), strip.text = element_text(colour = "white"))
ggsave("03_outputs/figuras/supmat/S7_4_servicios.pdf", fig, device = cairo_pdf, width = 15.9, height = 8.5, units = "cm")
ggsave("03_outputs/figuras/supmat/S7_4_servicios.png", fig, width = 15.9, height = 8.5, units = "cm", dpi = 400, bg = "white")
