# =============================================================================
# s7_5_prior_omega.R
#
# Sensibilidad: prior de la sobredispersión.
# Material suplementario, sección S7.5 (Tabla S7.7, Figura S7.5).
#
# El prior oficial, omega - 1 ~ Gamma(2; 0,5), pone poca probabilidad cerca de la
# mezcla aleatoria (P(omega < 2) = 0,09). Zheng et al. (2006) y DiPrete et al.
# (2011) usan 1/omega ~ Uniforme(0, 1), que pone la mitad de la probabilidad en
# omega < 2. Se reestiman los modelos de barrera y completo con este segundo prior
# y se comparan omega_k, omega_prop y los coeficientes de distancia.
#
# Modelo Stan: 01_scripts/stan/modelo_ard_general.stan (opción prior_omega = 2).
# Ajustes: 03_outputs/estimaciones/material_suplementario/s7_5_prior_omega (4 ajustes).
# Salidas: 03_outputs/tablas/material_suplementario/s7_5_prior_omega/prior_omega_por_ocupacion.csv,
#          03_outputs/tablas/material_suplementario/s7_5_prior_omega/resumen_robustez.csv (para s7_9),
#          03_outputs/latex/supmat/S7_7_prior_omega.tex,
#          03_outputs/figuras/supmat/S7_5_prior_omega (.pdf y .png)
# Tiempo: alrededor de 45 minutos (los cuatro ajustes).
# =============================================================================

library(tidyverse)
library(cmdstanr)
library(posterior)

carpeta_aj  <- "03_outputs/estimaciones/material_suplementario/s7_5_prior_omega"
carpeta_tab <- "03_outputs/tablas/material_suplementario/s7_5_prior_omega"
for (d in c(carpeta_aj, carpeta_tab, "03_outputs/latex/supmat", "03_outputs/figuras/supmat")) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}
datos <- readRDS("03_outputs/datos/datos_modelo.rds")
ocup <- datos$ocupaciones %>% mutate(label_isei = paste0(label, " (", ISEI_j, ")"))


# 1. ESTIMACIÓN ----------------------------------------------------------------------------------
semillas <- c(barrera = 20262474, completo = 20262606)    # en conocidos se suma 1
modelo_stan <- cmdstan_model("01_scripts/stan/modelo_ard_general.stan", stanc_options = list("O1"))
socio <- c("Escolaridad", "Mujer", "Edad", "Tiene_hijos", "Pareja")

for (tipo in c("f", "w")) {
  for (modelo in c("barrera", "completo")) {
    archivo <- file.path(carpeta_aj, paste0("ajuste_", tipo, "_", modelo, "_zheng.rds"))
    if (file.exists(archivo)) next

    Y <- datos$Y_f
    if (tipo == "w") Y <- datos$Y_w
    if (modelo == "barrera") {
      X_soc  <- datos$X_soc[, 0, drop = FALSE]
      X_zona <- datos$X_zona[, 0, drop = FALSE]
      D <- list()
    }
    if (modelo == "completo") {
      X_soc  <- datos$X_soc[, socio]
      X_zona <- datos$X_zona
      D <- list(datos$Dabs_dest / 10, datos$Dabs_orig / 10)
    }
    datos_stan <- list(
      N = datos$N, K = 27, L_soc = ncol(X_soc), L_zona = ncol(X_zona), Y = t(Y),
      X_soc = X_soc, X_zona = X_zona, J = length(D), D = D,
      log_mk = ocup$log_mk,
      nb = 1, G_om = 27, grupo_om = 1:27,
      prior_omega = 2,                                    # 1/omega ~ Uniforme(0, 1)
      sd_pi = 2, sd_sigma_alpha = 2, sd_beta = 1)

    ajuste <- modelo_stan$sample(
      data = datos_stan, chains = 4, parallel_chains = 4,
      iter_warmup = 1000, iter_sampling = 1000, adapt_delta = 0.95, max_treedepth = 12,
      init = 0.5, seed = semillas[[modelo]] + (tipo == "w"), refresh = 200)

    variables <- c("mu_alpha", "sigma_alpha", "mu_alpha_norm", "C_norm", "pi_k", "pi_k_norm",
                   "b_marg", "tau_zona", "omega")
    if (modelo == "completo") variables <- c(variables, "beta", "tau_soc", "delta_soc", "delta_zona")
    saveRDS(list(id = paste0(modelo, "_zheng"), tipo = tipo,
                 draws = ajuste$draws(variables = variables, format = "draws_array"),
                 sampler_diag = ajuste$sampler_diagnostics(format = "df"),
                 diag_summary = ajuste$diagnostic_summary(quiet = TRUE),
                 tiempo = ajuste$time()), archivo)
    file.remove(ajuste$output_files())
  }
}


# 2. COMPARACIÓN CON EL PRIOR OFICIAL ----------------------------------------------------------
coma <- function(x, d = 3) {
  texto <- formatC(round(x, d), format = "f", digits = d, decimal.mark = ",", big.mark = ".")
  texto <- gsub("^-", "$-$", texto)
  texto[is.na(x)] <- "--"
  texto
}
filas <- list(); por_k <- list(); resumen <- list()
for (tipo in c("f", "w")) {
  lazo <- ifelse(tipo == "f", "Lazos cercanos", "Conocidos")
  ob <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_barrier.rds"))
  oc <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_completo.rds"))
  zb <- readRDS(file.path(carpeta_aj, paste0("ajuste_", tipo, "_barrera_zheng.rds")))
  zc <- readRDS(file.path(carpeta_aj, paste0("ajuste_", tipo, "_completo_zheng.rds")))
  om_ob <- unclass(as_draws_matrix(subset_draws(ob$draws, variable = "omega")))
  om_oc <- unclass(as_draws_matrix(subset_draws(oc$draws, variable = "omega")))
  om_zb <- unclass(as_draws_matrix(subset_draws(zb$draws, variable = "omega")))
  om_zc <- unclass(as_draws_matrix(subset_draws(zc$draws, variable = "omega")))

  pk <- ocup %>% transmute(
    tipo = tipo, k, label_isei,
    omega_oficial = colMeans(om_ob), omega_zheng = colMeans(om_zb),
    omegac_oficial = colMeans(om_oc), omegac_zheng = colMeans(om_zc),
    prop_oficial = (colMeans(om_ob) - colMeans(om_oc)) / (colMeans(om_ob) - 1),
    prop_zheng = (colMeans(om_zb) - colMeans(om_zc)) / (colMeans(om_zb) - 1))
  por_k[[tipo]] <- pk

  # Coeficientes de distancia: beta_dest / beta_orig (oficial) y beta[1] / beta[2] (Zheng)
  b_of <- list(destino = as.numeric(subset_draws(oc$draws, variable = "beta_dest")),
               origen  = as.numeric(subset_draws(oc$draws, variable = "beta_orig")))
  b_zh <- list(destino = as.numeric(subset_draws(zc$draws, variable = "beta[1]")),
               origen  = as.numeric(subset_draws(zc$draws, variable = "beta[2]")))
  for (ref in c("destino", "origen")) {
    filas[[length(filas) + 1]] <- tibble(
      tipo = tipo, cantidad = paste0("$\\beta$ ", ref),
      oficial = paste0(coma(mean(b_of[[ref]])), " [", coma(quantile(b_of[[ref]], 0.025)), "; ", coma(quantile(b_of[[ref]], 0.975)), "]"),
      zheng   = paste0(coma(mean(b_zh[[ref]])), " [", coma(quantile(b_zh[[ref]], 0.025)), "; ", coma(quantile(b_zh[[ref]], 0.975)), "]"))
  }
  filas[[length(filas) + 1]] <- tibble(
    tipo = tipo,
    cantidad = c("$\\omega_k$ basal, promedio", "$\\omega_k$ basal, mínimo (ocupación)",
                 "$\\omega^{\\text{prop}}$ promedio", "Correlación de $\\omega^{\\text{prop}}_k$ entre priors"),
    oficial = c(coma(mean(pk$omega_oficial), 2),
                paste0(coma(min(pk$omega_oficial), 2), " (", pk$label_isei[which.min(pk$omega_oficial)], ")"),
                coma(mean(pk$prop_oficial)), coma(cor(pk$prop_oficial, pk$prop_zheng))),
    zheng = c(coma(mean(pk$omega_zheng), 2),
              paste0(coma(min(pk$omega_zheng), 2), " (", pk$label_isei[which.min(pk$omega_zheng)], ")"),
              coma(mean(pk$prop_zheng)), "--"))

  # Filas para el resumen de la robustez (s7_9)
  dif <- b_zh$destino - b_zh$origen
  prop_d <- rowMeans((om_zb - om_zc) / (om_zb - 1))
  resumen[[tipo]] <- tibble(
    especificacion = "Prior de Zheng: 1/ω ~ U(0, 1)", grupo = "Priors",
    cantidad = c("β destino", "β origen", "β destino − β origen", "ω_prop promedio"),
    tipo = lazo,
    media = c(mean(b_zh$destino), mean(b_zh$origen), mean(dif), mean(pk$prop_zheng)),
    q025 = c(quantile(b_zh$destino, 0.025), quantile(b_zh$origen, 0.025), quantile(dif, 0.025), quantile(prop_d, 0.025)),
    q975 = c(quantile(b_zh$destino, 0.975), quantile(b_zh$origen, 0.975), quantile(dif, 0.975), quantile(prop_d, 0.975)))
}
res <- bind_rows(filas)
pk <- bind_rows(por_k)
write_csv(pk, file.path(carpeta_tab, "prior_omega_por_ocupacion.csv"))
write_csv(bind_rows(resumen), "03_outputs/tablas/material_suplementario/s7_5_prior_omega/resumen_robustez.csv")


# 3. TABLA S7.7 (LaTeX) -------------------------------------------------------------------------
filas_tex <- c()
for (tipo in c("f", "w")) {
  if (length(filas_tex) > 0) filas_tex <- c(filas_tex, "\\addlinespace")
  filas_tex <- c(filas_tex, paste0("\\multicolumn{3}{l}{\\textit{", ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), "}} \\\\"))
  d <- res %>% filter(tipo == !!tipo)
  filas_tex <- c(filas_tex, paste0(d$cantidad, " & ", d$oficial, " & ", d$zheng, " \\\\"))
}
writeLines(c(
  "\\begin{table}[!htbp]", "\\centering", "\\scriptsize",
  "\\caption{Sensibilidad al prior de la sobredispersión}",
  "\\label{tab:S7_prior_omega}",
  "\\begin{adjustbox}{max width=\\linewidth}", "\\begin{threeparttable}",
  "\\begin{tabular}{lcc}", "\\toprule",
  "\\textbf{Cantidad} & \\textbf{$\\omega_k-1\\sim\\mathrm{Gamma}(2;\\,0{,}5)$ (oficial)} & \\textbf{$1/\\omega_k\\sim\\mathrm{U}(0,1)$} \\\\",
  "\\midrule", filas_tex, "\\bottomrule", "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  "\\item \\textit{Nota:} Mismos modelos, datos y configuración de muestreo; solo cambia el prior de $\\omega_k$ (Sección~\\ref{sec:S2}). Medias posteriores e IC al 95\\%.",
  "\\end{tablenotes}", "\\end{threeparttable}", "\\end{adjustbox}", "\\end{table}"
), "03_outputs/latex/supmat/S7_7_prior_omega.tex", useBytes = TRUE)


# 4. FIGURA S7.5: omega_k basal y omega_prop_k bajo ambos priors ---------------------------------
d <- bind_rows(
  pk %>% transmute(tipo, medida = "ω_k basal", oficial = omega_oficial, zheng = omega_zheng),
  pk %>% transmute(tipo, medida = "ω_prop_k", oficial = prop_oficial, zheng = prop_zheng)) %>%
  mutate(lazo = factor(ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), levels = c("Lazos cercanos", "Conocidos")),
         medida = factor(medida, levels = c("ω_k basal", "ω_prop_k")))
fig <- ggplot(d, aes(x = oficial, y = zheng, colour = lazo)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", linewidth = 0.3, colour = "grey30") +
  geom_point(size = 1.1) +
  scale_colour_manual(values = c("Lazos cercanos" = "#9C2B1B", "Conocidos" = "#002B5B")) +
  facet_wrap(~medida, scales = "free") +
  scale_x_continuous(labels = function(x) gsub("^-", "\u2212", format(x, decimal.mark = ","))) +
  scale_y_continuous(labels = function(x) gsub("^-", "\u2212", format(x, decimal.mark = ","))) +
  labs(x = "Prior oficial: ω − 1 ~ Gamma(2; 0,5)", y = "Prior de Zheng: 1/ω ~ U(0, 1)",
       caption = "Fuente: SSCNPA (2025)") +
  theme_bw(base_size = 7, base_family = "serif") +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom", legend.title = element_blank(),
        strip.background = element_rect(fill = "grey70", colour = NA), strip.text = element_text(colour = "white"))
ggsave("03_outputs/figuras/supmat/S7_5_prior_omega.pdf", fig, device = cairo_pdf, width = 15.9, height = 7.5, units = "cm")
ggsave("03_outputs/figuras/supmat/S7_5_prior_omega.png", fig, width = 15.9, height = 7.5, units = "cm", dpi = 400, bg = "white")
