# =============================================================================
# s7_8_interaccion_origen.R
#
# Sensibilidad: interacción origen x destino.
# Material suplementario, sección S7.8 (Tabla S7.10, Figura S7.8) y panel A de la
# Figura 5 del texto principal.
#
# El modelo oficial tiene una pendiente de destino y una de origen comunes a todos
# los egos. Aquí se permite que ambas pendientes cambien según el estrato de
# ORIGEN del ego (ISEI del sostenedor a los 15 años: alto >= 66, medio 41-65,
# bajo <= 40), lo que da seis pendientes en el modelo completo.
# El script:
#   1. Describe cuántos egos hay en cada estrato de origen y cuánto varía su destino.
#   2. Revisa la correlación posterior entre beta de destino y de origen en el
#      modelo oficial (colinealidad).
#   3. Estima el modelo completo con seis pendientes (lazos cercanos y conocidos).
#   4. Compara las seis pendientes con la pendiente común y con un promedio
#      ponderado de ellas.
#   5. Compara omega_prop con el modelo oficial.
#   6-7. Tabla S7.10 y Figura S7.8.
#
# Modelo Stan: 01_scripts/stan/modelo_ard_general.stan.
# Ajustes: 03_outputs/estimaciones/material_suplementario/s7_8_interaccion_origen (2 ajustes).
# Salidas: 03_outputs/tablas/material_suplementario/s7_8_interaccion_origen/*.csv,
#          03_outputs/latex/supmat/S7_10_interaccion_origen.tex,
#          03_outputs/figuras/supmat/S7_8_interaccion_origen (.pdf y .png)
# Tiempo: alrededor de 35 minutos (los dos ajustes).
# =============================================================================

library(tidyverse)
library(cmdstanr)
library(posterior)

carpeta_aj  <- "03_outputs/estimaciones/material_suplementario/s7_8_interaccion_origen"
carpeta_tab <- "03_outputs/tablas/material_suplementario/s7_8_interaccion_origen"
for (d in c(carpeta_aj, carpeta_tab, "03_outputs/latex/supmat", "03_outputs/figuras/supmat")) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}
datos <- readRDS("03_outputs/datos/datos_modelo.rds")
base <- datos$base_modelo
estratos <- c("Alto", "Medio", "Bajo")

# Estrato de origen de cada ego (mismos cortes que las ocupaciones: 7/9/11)
estrato_origen <- ifelse(base$ISEI_sos_15 >= 66, "Alto", ifelse(base$ISEI_sos_15 >= 41, "Medio", "Bajo"))
estrato_origen <- factor(estrato_origen, levels = estratos)


# 1. DESCRIPTIVOS POR ESTRATO DE ORIGEN --------------------------------------------------------
# peso: aporte aproximado de cada estrato a la pendiente común,
#   w_o = P(O = o) * Var(D | O = o), normalizado para sumar 1.
# La fórmula es exacta en una regresión lineal con O y D; aquí es una aproximación.
descriptivos <- tibble(destino = base$ISEI, origen = base$ISEI_sos_15, estrato = estrato_origen) %>%
  group_by(estrato) %>%
  summarise(n_egos = n(),
            prop_egos = n() / datos$N,
            inmoviles = mean(destino == origen),        # mismo ISEI de destino y de origen
            sd_destino = sd(destino)) %>%
  mutate(peso_bucca = prop_egos * sd_destino^2 / sum(prop_egos * sd_destino^2))
write_csv(descriptivos, file.path(carpeta_tab, "descriptivos_estrato_origen.csv"))
print(descriptivos)


# 2. COLINEALIDAD EN EL MODELO OFICIAL ------------------------------------------------------------
# Si destino y origen fueran muy colineales, la correlación posterior entre sus
# beta sería cercana a -1 y los intervalos serían anchos.
filas <- list()
for (tipo in c("f", "w")) {
  of <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_completo.rds"))
  bd <- as.numeric(subset_draws(of$draws, variable = "beta_dest"))
  bo <- as.numeric(subset_draws(of$draws, variable = "beta_orig"))
  filas[[tipo]] <- tibble(tipo = tipo, cor_posterior = cor(bd, bo), sd_destino = sd(bd), sd_origen = sd(bo),
                          suma = mean(bd + bo), sd_suma = sd(bd + bo),
                          diferencia = mean(bd - bo), sd_diferencia = sd(bd - bo))
}
write_csv(bind_rows(filas), file.path(carpeta_tab, "colinealidad_posterior_oficial.csv"))


# 3. ESTIMACIÓN: PENDIENTES POR ESTRATO DE ORIGEN DEL EGO -------------------------------------------
# Seis matrices de distancia: la distancia se anula en las filas (egos) que no
# pertenecen al estrato. Orden: destino alto, medio, bajo; origen alto, medio, bajo.
D <- list()
for (ancla in list(datos$Dabs_dest / 10, datos$Dabs_orig / 10)) {
  for (e in estratos) D[[length(D) + 1]] <- ancla * as.numeric(estrato_origen == e)
}

modelo_stan <- cmdstan_model("01_scripts/stan/modelo_ard_general.stan", stanc_options = list("O1"))
socio <- c("Escolaridad", "Mujer", "Edad", "Tiene_hijos", "Pareja")

for (tipo in c("f", "w")) {
  archivo <- file.path(carpeta_aj, paste0("ajuste_", tipo, "_completo_interaccion_origen.rds"))
  if (file.exists(archivo)) next
  Y <- datos$Y_f
  if (tipo == "w") Y <- datos$Y_w
  datos_stan <- list(
    N = datos$N, K = 27, L_soc = 5, L_zona = 2, Y = t(Y),
    X_soc = datos$X_soc[, socio], X_zona = datos$X_zona, J = 6, D = D,
    log_mk = datos$ocupaciones$log_mk,
    nb = 1, G_om = 27, grupo_om = 1:27, prior_omega = 1,
    sd_pi = 2, sd_sigma_alpha = 2, sd_beta = 1)

  ajuste <- modelo_stan$sample(
    data = datos_stan, chains = 4, parallel_chains = 4,
    iter_warmup = 1000, iter_sampling = 1000, adapt_delta = 0.95, max_treedepth = 12,
    init = 0.5, seed = 20263972 + (tipo == "w"), refresh = 200)

  saveRDS(list(id = "completo_interaccion_origen", tipo = tipo,
               draws = ajuste$draws(variables = c("mu_alpha", "sigma_alpha", "mu_alpha_norm", "C_norm", "pi_k",
                                                  "pi_k_norm", "b_marg", "tau_soc", "tau_zona", "delta_soc",
                                                  "delta_zona", "beta", "omega"), format = "draws_array"),
               sampler_diag = ajuste$sampler_diagnostics(format = "df"),
               diag_summary = ajuste$diagnostic_summary(quiet = TRUE),
               tiempo = ajuste$time()), archivo)
  file.remove(ajuste$output_files())
}


# 4. LAS SEIS PENDIENTES FRENTE A LA PENDIENTE COMÚN ------------------------------------------------
peso <- setNames(descriptivos$peso_bucca, as.character(descriptivos$estrato))
filas <- list(); prop <- list()
for (tipo in c("f", "w")) {
  aj <- readRDS(file.path(carpeta_aj, paste0("ajuste_", tipo, "_completo_interaccion_origen.rds")))
  of <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_completo.rds"))
  beta <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "beta")))     # draws x 6
  comun <- list(destino = as.numeric(subset_draws(of$draws, variable = "beta_dest")),
                origen  = as.numeric(subset_draws(of$draws, variable = "beta_orig")))

  for (ancla in c("destino", "origen")) {
    columnas <- 1:3
    if (ancla == "origen") columnas <- 4:6
    # (a) pendiente común del modelo oficial
    x <- comun[[ancla]]
    filas[[length(filas) + 1]] <- tibble(media = mean(x), q025 = quantile(x, 0.025), q975 = quantile(x, 0.975),
                                         tipo = tipo, ancla = ancla, estrato = "Común (oficial)")
    # (b) una pendiente por estrato de origen
    for (e in 1:3) {
      x <- beta[, columnas[e]]
      filas[[length(filas) + 1]] <- tibble(media = mean(x), q025 = quantile(x, 0.025), q975 = quantile(x, 0.975),
                                           tipo = tipo, ancla = ancla, estrato = estratos[e])
    }
    # (c) promedio ponderado con los pesos de la sección 1
    x <- peso[["Alto"]] * beta[, columnas[1]] + peso[["Medio"]] * beta[, columnas[2]] + peso[["Bajo"]] * beta[, columnas[3]]
    filas[[length(filas) + 1]] <- tibble(media = mean(x), q025 = quantile(x, 0.025), q975 = quantile(x, 0.975),
                                         tipo = tipo, ancla = ancla, estrato = "Promedio ponderado")
  }
  # (d) contraste destino - origen dentro de cada estrato y en el modelo oficial
  for (e in 1:3) {
    x <- beta[, e] - beta[, e + 3]
    filas[[length(filas) + 1]] <- tibble(media = mean(x), q025 = quantile(x, 0.025), q975 = quantile(x, 0.975),
                                         tipo = tipo, ancla = "destino - origen", estrato = estratos[e])
  }
  x <- comun$destino - comun$origen
  filas[[length(filas) + 1]] <- tibble(media = mean(x), q025 = quantile(x, 0.025), q975 = quantile(x, 0.975),
                                       tipo = tipo, ancla = "destino - origen", estrato = "Común (oficial)")

  # 5. omega_prop promedio con el modelo de interacción y con el oficial
  ob <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_barrier.rds"))
  omega_b <- colMeans(unclass(as_draws_matrix(subset_draws(ob$draws, variable = "omega"))))
  omega_c <- colMeans(unclass(as_draws_matrix(subset_draws(of$draws, variable = "omega"))))
  omega_i <- colMeans(unclass(as_draws_matrix(subset_draws(aj$draws, variable = "omega"))))
  prop[[tipo]] <- tibble(tipo = tipo,
                         prop_interaccion = mean((omega_b - omega_i) / (omega_b - 1)),
                         prop_oficial = mean((omega_b - omega_c) / (omega_b - 1)))
}
res <- bind_rows(filas)
prop <- bind_rows(prop)
write_csv(res, file.path(carpeta_tab, "pendientes_por_estrato_origen.csv"))
write_csv(prop, file.path(carpeta_tab, "omega_prop_interaccion.csv"))
print(res, n = Inf); print(prop)


# 6. TABLA S7.10 (LaTeX) ------------------------------------------------------------------------
coma <- function(x, d = 3) {
  texto <- formatC(round(x, d), format = "f", digits = d, decimal.mark = ",", big.mark = ".")
  texto <- gsub("^-", "$-$", texto)
  texto[is.na(x)] <- "--"
  texto
}
t <- res %>%
  mutate(celda = paste0(coma(media), " [", coma(q025), "; ", coma(q975), "]")) %>%
  select(tipo, ancla, estrato, celda) %>%
  pivot_wider(names_from = ancla, values_from = celda) %>%
  mutate(`destino - origen` = ifelse(is.na(`destino - origen`), "--", `destino - origen`))
n_egos <- setNames(descriptivos$n_egos, as.character(descriptivos$estrato))
filas_tex <- c()
for (tipo in c("f", "w")) {
  if (length(filas_tex) > 0) filas_tex <- c(filas_tex, "\\addlinespace")
  filas_tex <- c(filas_tex, paste0("\\multicolumn{4}{l}{\\textit{", ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), "}} \\\\"))
  for (e in c(estratos, "Promedio ponderado", "Común (oficial)")) {
    d <- t %>% filter(tipo == !!tipo, estrato == e)
    nombre <- e
    if (e %in% estratos) nombre <- paste0(e, " ($n=", n_egos[[e]], "$)")
    filas_tex <- c(filas_tex, paste0(nombre, " & ", d$destino, " & ", d$origen, " & ", d$`destino - origen`, " \\\\"))
  }
}
texto_prop <- paste0(" $\\omega^{\\text{prop}}$ promedio: cercanos ", coma(prop$prop_interaccion[1]),
                     " (oficial ", coma(prop$prop_oficial[1]), "); conocidos ", coma(prop$prop_interaccion[2]),
                     " (oficial ", coma(prop$prop_oficial[2]), ").")
writeLines(c(
  "\\begin{table}[!htbp]", "\\centering", "\\scriptsize",
  "\\caption{Interacción origen $\\times$ destino: pendientes según el estrato de origen del ego}",
  "\\label{tab:S7_interaccion}",
  "\\begin{adjustbox}{max width=\\linewidth}", "\\begin{threeparttable}",
  "\\begin{tabular}{lccc}", "\\toprule",
  "\\textbf{Estrato de origen del ego} & \\textbf{$\\beta$ destino} & \\textbf{$\\beta$ origen} & \\textbf{$\\beta_d-\\beta_o$} \\\\",
  "\\midrule", filas_tex, "\\bottomrule", "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  paste0("\\item \\textit{Nota:} Modelo completo con pendientes de destino y de origen distintas según el ISEI del sostenedor del ego a los 15 años (alto $\\geq 66$, medio 41--65, bajo $\\leq 40$). Por cada 10 puntos ISEI de distancia. Promedio ponderado: $\\sum_o w_o\\,\\beta(o)$ con $w_o\\propto P(O=o)\\,\\mathrm{Var}(D\\mid O=o)$, una aproximación al promedio que resume la pendiente común.",
         texto_prop, " Medias posteriores e IC al 95\\%."),
  "\\end{tablenotes}", "\\end{threeparttable}", "\\end{adjustbox}", "\\end{table}"
), "03_outputs/latex/supmat/S7_10_interaccion_origen.tex", useBytes = TRUE)


# 7. FIGURA S7.8 ------------------------------------------------------------------------------------
d <- res %>%
  filter(ancla %in% c("destino", "origen"), estrato != "Promedio ponderado") %>%
  mutate(lazo = factor(ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), levels = c("Lazos cercanos", "Conocidos")),
         ancla = factor(ifelse(ancla == "destino", "Destino", "Origen"), levels = c("Destino", "Origen")),
         estrato = factor(estrato, levels = rev(c("Común (oficial)", estratos))))
fig <- ggplot(d, aes(x = media, y = estrato, colour = lazo)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_pointrange(aes(xmin = q025, xmax = q975), size = 0.25, linewidth = 0.4, position = position_dodge(width = 0.5)) +
  scale_colour_manual(values = c("Lazos cercanos" = "#9C2B1B", "Conocidos" = "#002B5B")) +
  facet_wrap(~ancla) +
  scale_x_continuous(labels = function(x) gsub("^-", "\u2212", format(x, decimal.mark = ","))) +
  labs(x = "Coeficiente por 10 puntos ISEI de distancia", y = "Estrato de origen del ego", caption = "Fuente: SSCNPA (2025)") +
  theme_bw(base_size = 7, base_family = "serif") +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom", legend.title = element_blank(),
        strip.background = element_rect(fill = "grey70", colour = NA), strip.text = element_text(colour = "white"))
ggsave("03_outputs/figuras/supmat/S7_8_interaccion_origen.pdf", fig, device = cairo_pdf, width = 15.9, height = 7, units = "cm")
ggsave("03_outputs/figuras/supmat/S7_8_interaccion_origen.png", fig, width = 15.9, height = 7, units = "cm", dpi = 400, bg = "white")
