# =============================================================================
# s7_6_priors.R
#
# Sensibilidad: priors de pi_k, sigma_alpha y beta.
# Material suplementario, sección S7.6 (Tabla S7.8, Figura S7.6).
#
# ¿Cambian los coeficientes de distancia y la segregación explicada si los priors
# débilmente informativos son más estrechos o más anchos? Priors oficiales:
#   pi_k ~ N(0, 2)      sigma_alpha ~ N+(0, 2)      beta ~ N(0, 1)
# Se prueban dos variantes, cambiando los tres a la vez:
#   Más estrechos:  pi_k ~ N(0, 1)   sigma_alpha ~ N+(0, 1)   beta ~ N(0; 0,5)
#   Más anchos:     pi_k ~ N(0, 5)   sigma_alpha ~ N+(0, 5)   beta ~ N(0; 2,5)
# El prior de omega se evalúa aparte (s7_5_prior_omega.R) y mu_alpha ~ N(0, 5) no cambia. Se
# estiman el modelo de barrera y el completo, porque los priors de pi y de
# sigma_alpha también afectan al modelo de barrera, que es el denominador de omega_prop.
#
# Modelo Stan: 01_scripts/stan/modelo_ard_general.stan.
# Ajustes: 03_outputs/estimaciones/material_suplementario/s7_6_priors (8 ajustes).
# Salidas: 03_outputs/tablas/material_suplementario/s7_6_priors/{priors_resumen,priors_por_ocupacion}.csv,
#          03_outputs/tablas/material_suplementario/s7_6_priors/resumen_robustez.csv (para s7_9),
#          03_outputs/latex/supmat/S7_8_priors.tex,
#          03_outputs/figuras/supmat/S7_6_priors (.pdf y .png)
# Tiempo: alrededor de una hora (los ocho ajustes).
# =============================================================================

library(tidyverse)
library(cmdstanr)
library(posterior)

carpeta_aj  <- "03_outputs/estimaciones/material_suplementario/s7_6_priors"
carpeta_tab <- "03_outputs/tablas/material_suplementario/s7_6_priors"
for (d in c(carpeta_aj, carpeta_tab, "03_outputs/latex/supmat", "03_outputs/figuras/supmat")) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}
datos <- readRDS("03_outputs/datos/datos_modelo.rds")


# 1. VARIANTES Y ESTIMACIÓN ----------------------------------------------------------------------
# Semillas de lazos cercanos; en conocidos se suma 1.
variantes <- tribble(
  ~variante,   ~sd_pi, ~sd_sigma_alpha, ~sd_beta, ~semilla_barrera, ~semilla_completo,
  "estrechos", 1,      1,               0.5,      20262910,         20263042,
  "anchos",    5,      5,               2.5,      20262570,         20262702
)
etiquetas <- c(estrechos = "Priors más estrechos: π ~ N(0, 1), σ_α ~ N⁺(0, 1), β ~ N(0; 0,5)",
               anchos    = "Priors más anchos: π ~ N(0, 5), σ_α ~ N⁺(0, 5), β ~ N(0; 2,5)")

modelo_stan <- cmdstan_model("01_scripts/stan/modelo_ard_general.stan", stanc_options = list("O1"))
socio <- c("Escolaridad", "Mujer", "Edad", "Tiene_hijos", "Pareja")

for (i in 1:nrow(variantes)) {
  for (tipo in c("f", "w")) {
    for (modelo in c("barrera", "completo")) {
      archivo <- file.path(carpeta_aj, paste0("ajuste_", tipo, "_", modelo, "_", variantes$variante[i], ".rds"))
      if (file.exists(archivo)) next

      Y <- datos$Y_f
      if (tipo == "w") Y <- datos$Y_w
      if (modelo == "barrera") {
        X_soc  <- datos$X_soc[, 0, drop = FALSE]
        X_zona <- datos$X_zona[, 0, drop = FALSE]
        D <- list()
        semilla <- variantes$semilla_barrera[i]
        sd_beta <- 1                                # sin distancias, este prior no se usa
      }
      if (modelo == "completo") {
        X_soc  <- datos$X_soc[, socio]
        X_zona <- datos$X_zona
        D <- list(datos$Dabs_dest / 10, datos$Dabs_orig / 10)
        semilla <- variantes$semilla_completo[i]
        sd_beta <- variantes$sd_beta[i]
      }
      datos_stan <- list(
        N = datos$N, K = 27, L_soc = ncol(X_soc), L_zona = ncol(X_zona), Y = t(Y),
        X_soc = X_soc, X_zona = X_zona, J = length(D), D = D,
        log_mk = datos$ocupaciones$log_mk,
        nb = 1, G_om = 27, grupo_om = 1:27, prior_omega = 1,
        sd_pi = variantes$sd_pi[i], sd_sigma_alpha = variantes$sd_sigma_alpha[i], sd_beta = sd_beta)

      ajuste <- modelo_stan$sample(
        data = datos_stan, chains = 4, parallel_chains = 4,
        iter_warmup = 1000, iter_sampling = 1000, adapt_delta = 0.95, max_treedepth = 12,
        init = 0.5, seed = semilla + (tipo == "w"), refresh = 200)

      variables <- c("mu_alpha", "sigma_alpha", "mu_alpha_norm", "C_norm", "pi_k", "pi_k_norm",
                     "b_marg", "tau_zona", "omega")
      if (modelo == "completo") variables <- c(variables, "beta", "tau_soc", "delta_soc", "delta_zona")
      saveRDS(list(id = paste(modelo, variantes$variante[i], sep = "_"), tipo = tipo,
                   draws = ajuste$draws(variables = variables, format = "draws_array"),
                   sampler_diag = ajuste$sampler_diagnostics(format = "df"),
                   diag_summary = ajuste$diagnostic_summary(quiet = TRUE),
                   tiempo = ajuste$time()), archivo)
      file.remove(ajuste$output_files())
    }
  }
}


# 2. COMPARACIÓN CON LOS PRIORS OFICIALES -----------------------------------------------------------
coma <- function(x, d = 3) {
  texto <- formatC(round(x, d), format = "f", digits = d, decimal.mark = ",", big.mark = ".")
  texto <- gsub("^-", "$-$", texto)
  texto[is.na(x)] <- "--"
  texto
}
filas <- list(); por_k <- list(); resumen <- list()
for (tipo in c("f", "w")) {
  lazo <- ifelse(tipo == "f", "Lazos cercanos", "Conocidos")
  # Barrera y completo de cada versión: oficial, estrechos y anchos
  archivos <- list(
    oficial   = paste0("03_outputs/estimaciones/principales/ajuste_", tipo, c("_barrier.rds", "_completo.rds")),
    estrechos = file.path(carpeta_aj, paste0("ajuste_", tipo, c("_barrera_estrechos.rds", "_completo_estrechos.rds"))),
    anchos    = file.path(carpeta_aj, paste0("ajuste_", tipo, c("_barrera_anchos.rds", "_completo_anchos.rds"))))
  prop <- list()
  for (version in names(archivos)) {
    ab <- readRDS(archivos[[version]][1])
    ac <- readRDS(archivos[[version]][2])
    omega_b <- unclass(as_draws_matrix(subset_draws(ab$draws, variable = "omega")))
    omega_c <- unclass(as_draws_matrix(subset_draws(ac$draws, variable = "omega")))
    prop[[version]] <- (colMeans(omega_b) - colMeans(omega_c)) / (colMeans(omega_b) - 1)
    prop_d <- rowMeans((omega_b - omega_c) / (omega_b - 1))
    if (version == "oficial") {
      bd <- as.numeric(subset_draws(ac$draws, variable = "beta_dest"))
      bo <- as.numeric(subset_draws(ac$draws, variable = "beta_orig"))
    } else {
      bd <- as.numeric(subset_draws(ac$draws, variable = "beta[1]"))
      bo <- as.numeric(subset_draws(ac$draws, variable = "beta[2]"))
    }
    sa <- as.numeric(subset_draws(ac$draws, variable = "sigma_alpha"))
    correlacion <- "--"
    if (version != "oficial") correlacion <- coma(cor(prop[[version]], prop$oficial))
    filas[[length(filas) + 1]] <- tibble(
      tipo = tipo, modelo = version,
      cantidad = c("$\\beta$ destino", "$\\beta$ origen", "$\\beta_d-\\beta_o$",
                   "$\\sigma_\\alpha$", "$\\omega_k$ basal, promedio", "$\\omega^{\\text{prop}}$ promedio",
                   "Correlación de $\\omega^{\\text{prop}}_k$ con el oficial"),
      valor = c(paste0(coma(mean(bd)), " [", coma(quantile(bd, 0.025)), "; ", coma(quantile(bd, 0.975)), "]"),
                paste0(coma(mean(bo)), " [", coma(quantile(bo, 0.025)), "; ", coma(quantile(bo, 0.975)), "]"),
                paste0(coma(mean(bd - bo)), " [", coma(quantile(bd - bo, 0.025)), "; ", coma(quantile(bd - bo, 0.975)), "]"),
                paste0(coma(mean(sa)), " [", coma(quantile(sa, 0.025)), "; ", coma(quantile(sa, 0.975)), "]"),
                coma(mean(colMeans(omega_b)), 2), coma(mean(prop[[version]])), correlacion))
    if (version != "oficial") {
      por_k[[length(por_k) + 1]] <- tibble(tipo = tipo, variante = version, k = 1:27,
                                           prop_oficial = prop$oficial, prop_variante = prop[[version]])
      resumen[[length(resumen) + 1]] <- tibble(
        especificacion = etiquetas[[version]], grupo = "Priors",
        cantidad = c("β destino", "β origen", "β destino − β origen", "ω_prop promedio"),
        tipo = lazo,
        media = c(mean(bd), mean(bo), mean(bd - bo), mean(prop[[version]])),
        q025 = c(quantile(bd, 0.025), quantile(bo, 0.025), quantile(bd - bo, 0.025), quantile(prop_d, 0.025)),
        q975 = c(quantile(bd, 0.975), quantile(bo, 0.975), quantile(bd - bo, 0.975), quantile(prop_d, 0.975)))
    }
  }
}
res <- bind_rows(filas)
pk <- bind_rows(por_k)
write_csv(res, file.path(carpeta_tab, "priors_resumen.csv"))
write_csv(pk, file.path(carpeta_tab, "priors_por_ocupacion.csv"))
write_csv(bind_rows(resumen), "03_outputs/tablas/material_suplementario/s7_6_priors/resumen_robustez.csv")


# 3. TABLA S7.8 (LaTeX) -------------------------------------------------------------------------
t <- res %>% pivot_wider(names_from = modelo, values_from = valor)
filas_tex <- c()
for (tipo in c("f", "w")) {
  if (length(filas_tex) > 0) filas_tex <- c(filas_tex, "\\addlinespace")
  filas_tex <- c(filas_tex, paste0("\\multicolumn{4}{l}{\\textit{", ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), "}} \\\\"))
  d <- t %>% filter(tipo == !!tipo)
  filas_tex <- c(filas_tex, paste0(d$cantidad, " & ", d$oficial, " & ", d$estrechos, " & ", d$anchos, " \\\\"))
}
writeLines(c(
  "\\begin{table}[!htbp]", "\\centering", "\\scriptsize",
  "\\caption{Sensibilidad a los priors de $\\pi_k$, $\\sigma_\\alpha$ y $\\beta$}",
  "\\label{tab:S7_priors}",
  "\\begin{adjustbox}{max width=\\linewidth}", "\\begin{threeparttable}",
  "\\begin{tabular}{lccc}", "\\toprule",
  "\\textbf{Cantidad} & \\textbf{Oficial} & \\textbf{Más estrechos} & \\textbf{Más anchos} \\\\",
  "\\midrule", filas_tex, "\\bottomrule", "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  "\\item \\textit{Nota:} Oficial: $\\pi_k\\sim N(0,2)$, $\\sigma_\\alpha\\sim N^{+}(0,2)$, $\\beta\\sim N(0,1)$. Más estrechos: $N(0,1)$, $N^{+}(0,1)$ y $N(0;\\,0{,}5)$. Más anchos: $N(0,5)$, $N^{+}(0,5)$ y $N(0;\\,2{,}5)$. Los tres priors cambian a la vez; el prior de $\\omega_k$ y $\\mu_\\alpha\\sim N(0,5)$ no cambian. Se reestiman los modelos de barrera y completo. Medias posteriores e IC al 95\\%.",
  "\\end{tablenotes}", "\\end{threeparttable}", "\\end{adjustbox}", "\\end{table}"
), "03_outputs/latex/supmat/S7_8_priors.tex", useBytes = TRUE)


# 4. FIGURA S7.6: omega_prop por ocupación, oficial frente a cada variante ---------------------
d <- pk %>% mutate(
  lazo = factor(ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), levels = c("Lazos cercanos", "Conocidos")),
  variante = factor(ifelse(variante == "estrechos", "Priors más estrechos", "Priors más anchos"),
                    levels = c("Priors más estrechos", "Priors más anchos")))
fig <- ggplot(d, aes(x = prop_oficial, y = prop_variante, colour = lazo)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", linewidth = 0.3, colour = "grey30") +
  geom_point(size = 1.1) +
  scale_colour_manual(values = c("Lazos cercanos" = "#9C2B1B", "Conocidos" = "#002B5B")) +
  facet_wrap(~variante) + coord_equal() +
  scale_x_continuous(labels = function(x) gsub("^-", "\u2212", format(x, decimal.mark = ","))) +
  scale_y_continuous(labels = function(x) gsub("^-", "\u2212", format(x, decimal.mark = ","))) +
  labs(x = "ω_prop, priors oficiales", y = "ω_prop, priors alternativos", caption = "Fuente: SSCNPA (2025)") +
  theme_bw(base_size = 7, base_family = "serif") +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom", legend.title = element_blank(),
        strip.background = element_rect(fill = "grey70", colour = NA), strip.text = element_text(colour = "white"))
ggsave("03_outputs/figuras/supmat/S7_6_priors.pdf", fig, device = cairo_pdf, width = 15.9, height = 8, units = "cm")
ggsave("03_outputs/figuras/supmat/S7_6_priors.png", fig, width = 15.9, height = 8, units = "cm", dpi = 400, bg = "white")
