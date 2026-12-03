# =============================================================================
# s7_3_ocupaciones_influyentes.R
#
# Sensibilidad: exclusión de ocupaciones influyentes.
# Material suplementario, sección S7.3 (Tabla S7.4, Figura S7.3).
#
# Algunas ocupaciones concentran la segregación explicada (abogados e ingenieros
# en lazos cercanos) o la sobredispersión basal (trabajadores agrícolas). Se
# reestiman los modelos de barrera y completo sin cada una de ellas y sin las
# siete ocupaciones de estatus alto (ISEI >= 66). Para cada variante se
# comparan los coeficientes de distancia y el omega_prop promedio de las
# ocupaciones restantes con el del modelo oficial en esas mismas ocupaciones.
#
# Modelo Stan: 01_scripts/stan/modelo_ard_general.stan.
# Ajustes: 03_outputs/estimaciones/material_suplementario/s7_3_influyentes (16 ajustes).
# Salidas: 03_outputs/tablas/material_suplementario/s7_3_influyentes/{influyentes_resumen,influyentes_por_ocupacion}.csv,
#          03_outputs/tablas/material_suplementario/s7_3_influyentes/resumen_robustez.csv (para s7_9),
#          03_outputs/latex/supmat/S7_4_influyentes.tex,
#          03_outputs/figuras/supmat/S7_3_influyentes (.pdf y .png)
# Tiempo: alrededor de 2 horas y 20 minutos (los 16 ajustes).
# =============================================================================

library(tidyverse)
library(cmdstanr)
library(posterior)

carpeta_aj  <- "03_outputs/estimaciones/material_suplementario/s7_3_influyentes"
carpeta_tab <- "03_outputs/tablas/material_suplementario/s7_3_influyentes"
for (d in c(carpeta_aj, carpeta_tab, "03_outputs/latex/supmat", "03_outputs/figuras/supmat")) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}
datos <- readRDS("03_outputs/datos/datos_modelo.rds")
ocup <- datos$ocupaciones


# 1. VARIANTES ---------------------------------------------------------------------------------
# Ocupaciones que se excluyen en cada variante (códigos de datos$ocupaciones$ocupacion)
# y semillas de los modelos de barrera y completo (en conocidos se suma 1).
variantes <- list(
  sin_abogados     = "abogad",
  sin_ingenieros   = "ing",
  sin_agricolas    = "trabajagric",
  sin_estatus_alto = ocup$ocupacion[ocup$ISEI_j >= 66]
)
etiquetas <- c(sin_abogados = "Sin abogados/as", sin_ingenieros = "Sin ingenieros/as",
               sin_agricolas = "Sin trabajadores/as agrícolas", sin_estatus_alto = "Sin las 7 de estatus alto")
semillas <- list(sin_abogados = c(barrera = 20263191, completo = 20263323),
                 sin_ingenieros = c(barrera = 20263434, completo = 20263566),
                 sin_agricolas = c(barrera = 20263308, completo = 20263440),
                 sin_estatus_alto = c(barrera = 20263663, completo = 20263795))


# 2. ESTIMACIÓN ----------------------------------------------------------------------------------
modelo_stan <- cmdstan_model("01_scripts/stan/modelo_ard_general.stan", stanc_options = list("O1"))
socio <- c("Escolaridad", "Mujer", "Edad", "Tiene_hijos", "Pareja")

for (v in names(variantes)) {
  ks <- which(!(ocup$ocupacion %in% variantes[[v]]))      # ocupaciones que se conservan
  for (tipo in c("f", "w")) {
    for (modelo in c("barrera", "completo")) {
      archivo <- file.path(carpeta_aj, paste0("ajuste_", tipo, "_", modelo, "_", v, ".rds"))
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
        init = 0.5, seed = semillas[[v]][[modelo]] + (tipo == "w"), refresh = 200)

      variables <- c("mu_alpha", "sigma_alpha", "mu_alpha_norm", "C_norm", "pi_k", "pi_k_norm",
                     "b_marg", "tau_zona", "omega")
      if (modelo == "completo") variables <- c(variables, "beta", "tau_soc", "delta_soc", "delta_zona")
      saveRDS(list(id = paste(modelo, v, sep = "_"), tipo = tipo, ocupaciones = ks,
                   draws = ajuste$draws(variables = variables, format = "draws_array"),
                   sampler_diag = ajuste$sampler_diagnostics(format = "df"),
                   diag_summary = ajuste$diagnostic_summary(quiet = TRUE),
                   tiempo = ajuste$time()), archivo)
      file.remove(ajuste$output_files())
    }
  }
}


# 3. COMPARACIÓN CON EL MODELO OFICIAL --------------------------------------------------------
# omega_prop: valor puntual con medias posteriores; intervalo del promedio draw a draw.
filas <- list(); por_k <- list(); resumen <- list()
for (tipo in c("f", "w")) {
  lazo <- ifelse(tipo == "f", "Lazos cercanos", "Conocidos")
  ob <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_barrier.rds"))
  oc <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_completo.rds"))
  omega_b <- unclass(as_draws_matrix(subset_draws(ob$draws, variable = "omega")))
  omega_c <- unclass(as_draws_matrix(subset_draws(oc$draws, variable = "omega")))
  prop_oficial <- (colMeans(omega_b) - colMeans(omega_c)) / (colMeans(omega_b) - 1)
  b_oficial <- c(destino = mean(as.numeric(subset_draws(oc$draws, variable = "beta_dest"))),
                 origen  = mean(as.numeric(subset_draws(oc$draws, variable = "beta_orig"))))

  for (v in names(variantes)) {
    ks <- which(!(ocup$ocupacion %in% variantes[[v]]))
    ab <- readRDS(file.path(carpeta_aj, paste0("ajuste_", tipo, "_barrera_", v, ".rds")))
    ac <- readRDS(file.path(carpeta_aj, paste0("ajuste_", tipo, "_completo_", v, ".rds")))
    sb <- unclass(as_draws_matrix(subset_draws(ab$draws, variable = "omega")))
    sc <- unclass(as_draws_matrix(subset_draws(ac$draws, variable = "omega")))
    prop_m <- (colMeans(sb) - colMeans(sc)) / (colMeans(sb) - 1)
    prop_d <- rowMeans((sb - sc) / (sb - 1))
    beta <- unclass(as_draws_matrix(subset_draws(ac$draws, variable = "beta")))   # 1 destino, 2 origen

    por_k[[length(por_k) + 1]] <- tibble(tipo = tipo, variante = v, k = ks, prop_sens = prop_m,
                                         prop_oficial = prop_oficial[ks])
    filas[[length(filas) + 1]] <- tibble(
      tipo = tipo, variante = v, n_ocup = length(ks),
      prop_sens = mean(prop_m), prop_sens_q025 = quantile(prop_d, 0.025), prop_sens_q975 = quantile(prop_d, 0.975),
      prop_oficial_mismas = mean(prop_oficial[ks]),
      b_destino = mean(beta[, 1]), b_destino_q025 = quantile(beta[, 1], 0.025),
      b_destino_q975 = quantile(beta[, 1], 0.975), b_destino_oficial = b_oficial[["destino"]],
      b_origen = mean(beta[, 2]), b_origen_q025 = quantile(beta[, 2], 0.025),
      b_origen_q975 = quantile(beta[, 2], 0.975), b_origen_oficial = b_oficial[["origen"]])

    # Filas para el resumen de la robustez (s7_9)
    dif <- beta[, 1] - beta[, 2]
    resumen[[length(resumen) + 1]] <- tibble(
      especificacion = etiquetas[[v]], grupo = "Sensibilidad: exclusión de ocupaciones influyentes",
      cantidad = c("β destino", "β origen", "β destino − β origen", "ω_prop promedio"),
      tipo = lazo,
      media = c(mean(beta[, 1]), mean(beta[, 2]), mean(dif), mean(prop_m)),
      q025 = c(quantile(beta[, 1], 0.025), quantile(beta[, 2], 0.025), quantile(dif, 0.025), quantile(prop_d, 0.025)),
      q975 = c(quantile(beta[, 1], 0.975), quantile(beta[, 2], 0.975), quantile(dif, 0.975), quantile(prop_d, 0.975)))
  }
}
res <- bind_rows(filas)
write_csv(res, file.path(carpeta_tab, "influyentes_resumen.csv"))
write_csv(bind_rows(por_k), file.path(carpeta_tab, "influyentes_por_ocupacion.csv"))
write_csv(bind_rows(resumen), "03_outputs/tablas/material_suplementario/s7_3_influyentes/resumen_robustez.csv")
print(res, width = Inf)


# 4. TABLA S7.4 (LaTeX) ------------------------------------------------------------------------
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
    etiquetas[d$variante], " & ", d$n_ocup, " & ",
    coma(d$b_destino), " [", coma(d$b_destino_q025), "; ", coma(d$b_destino_q975), "] & ",
    coma(d$b_origen), " [", coma(d$b_origen_q025), "; ", coma(d$b_origen_q975), "] & ",
    coma(d$prop_sens), " [", coma(d$prop_sens_q025), "; ", coma(d$prop_sens_q975), "] & ",
    coma(d$prop_oficial_mismas), " \\\\"))
}
b_of <- res %>% distinct(tipo, b_destino_oficial, b_origen_oficial)
nota_beta <- paste0("cercanos: ", coma(b_of$b_destino_oficial[1]), " y ", coma(b_of$b_origen_oficial[1]),
                    "; conocidos: ", coma(b_of$b_destino_oficial[2]), " y ", coma(b_of$b_origen_oficial[2]))
writeLines(c(
  "\\begin{table}[!htbp]", "\\centering", "\\scriptsize",
  "\\caption{Sensibilidad: exclusión de ocupaciones influyentes}",
  "\\label{tab:S7_influyentes}",
  "\\begin{adjustbox}{max width=\\linewidth}", "\\begin{threeparttable}",
  "\\begin{tabular}{lccccc}", "\\toprule",
  "\\textbf{Variante} & \\textbf{$K$} & \\textbf{$\\beta$ destino} & \\textbf{$\\beta$ origen} & \\textbf{$\\omega^{\\text{prop}}$ promedio} & \\textbf{Oficial, mismas ocup.} \\\\",
  "\\midrule", filas_tex, "\\bottomrule", "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  paste0("\\item \\textit{Nota:} Modelos de barrera y completo reestimados sin las ocupaciones indicadas ($K$ = ocupaciones restantes). $\\omega^{\\text{prop}}$ promedio: media sobre las $K$ ocupaciones restantes; la última columna promedia el $\\omega^{\\text{prop}}_k$ del modelo oficial en esas mismas ocupaciones. $\\beta$ del modelo oficial (destino y origen): ",
         nota_beta, ". Abogados e ingenieros tienen la mayor $\\omega^{\\text{prop}}$ en lazos cercanos; los trabajadores agrícolas, la mayor sobredispersión basal."),
  "\\end{tablenotes}", "\\end{threeparttable}", "\\end{adjustbox}", "\\end{table}"
), "03_outputs/latex/supmat/S7_4_influyentes.tex", useBytes = TRUE)


# 5. FIGURA S7.3: omega_prop por ocupación, con y sin las ocupaciones excluidas ---------------
d <- bind_rows(por_k) %>%
  mutate(lazo = factor(ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), levels = c("Lazos cercanos", "Conocidos")),
         variante = factor(etiquetas[variante], levels = etiquetas))
fig <- ggplot(d, aes(x = prop_oficial, y = prop_sens, colour = variante, shape = variante)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", linewidth = 0.3, colour = "grey30") +
  geom_point(size = 1.1, alpha = 0.85) +
  scale_colour_manual(values = c("#9C2B1B", "#002B5B", "#7A7A7A", "#C9A227")) +
  scale_x_continuous(labels = function(x) gsub("^-", "\u2212", format(x, decimal.mark = ","))) +
  scale_y_continuous(labels = function(x) gsub("^-", "\u2212", format(x, decimal.mark = ","))) +
  facet_wrap(~lazo) + coord_equal() +
  guides(colour = guide_legend(nrow = 2), shape = guide_legend(nrow = 2)) +
  labs(x = "ω_prop, modelo oficial (27 ocupaciones)", y = "ω_prop, sin las ocupaciones excluidas",
       caption = "Fuente: SSCNPA (2025)") +
  theme_bw(base_size = 7, base_family = "serif") +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom", legend.title = element_blank(),
        strip.background = element_rect(fill = "grey70", colour = NA), strip.text = element_text(colour = "white"))
ggsave("03_outputs/figuras/supmat/S7_3_influyentes.pdf", fig, device = cairo_pdf, width = 15.9, height = 8.5, units = "cm")
ggsave("03_outputs/figuras/supmat/S7_3_influyentes.png", fig, width = 15.9, height = 8.5, units = "cm", dpi = 400, bg = "white")
