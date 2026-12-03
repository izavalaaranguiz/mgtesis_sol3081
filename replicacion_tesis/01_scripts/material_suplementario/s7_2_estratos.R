# =============================================================================
# s7_2_estratos.R
#
# Sensibilidad: gradiente y sobredispersión por estrato de estatus de la ocupación.
# Material suplementario, sección S7.2 (Tablas S7.2 y S7.3, Figuras S7.1 y S7.2).
#
# El modelo principal supone un gradiente de distancia común a las 27 ocupaciones.
# Aquí se relajan dos supuestos, con dos formas de cortar la jerarquía de
# ocupaciones (7/9/11: ISEI >= 66, 41-65, <= 40; y terciles 9/9/9):
#   (a) Gradiente por estrato: el modelo completo con seis pendientes, una de
#       destino y una de origen para las ocupaciones de estatus alto, medio y bajo.
#   (b) Sobredispersión agrupada: una sola omega para todas las ocupaciones de un
#       estrato, en el modelo de barrera y en el completo. Se compara con el
#       promedio de las omega_k del modelo oficial, que es lo que se informa en el
#       texto principal.
#
# Modelo Stan: 01_scripts/stan/modelo_ard_general.stan.
# Ajustes: 03_outputs/estimaciones/material_suplementario/s7_2_estratos (12 ajustes).
# Salidas: 03_outputs/tablas/material_suplementario/s7_2_estratos/{gradiente_por_estrato,omega_agrupada}.csv,
#          03_outputs/latex/supmat/S7_2_gradiente_estrato.tex y S7_3_omega_agrupada.tex,
#          03_outputs/figuras/supmat/S7_1_gradiente_estrato y S7_2_omega_agrupada (.pdf y .png)
# Tiempo: alrededor de 2 horas y 45 minutos (los 12 ajustes).
# =============================================================================

library(tidyverse)
library(cmdstanr)
library(posterior)

carpeta_aj  <- "03_outputs/estimaciones/material_suplementario/s7_2_estratos"
carpeta_tab <- "03_outputs/tablas/material_suplementario/s7_2_estratos"
for (d in c(carpeta_aj, carpeta_tab, "03_outputs/latex/supmat", "03_outputs/figuras/supmat")) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}
datos <- readRDS("03_outputs/datos/datos_modelo.rds")
estratos <- c("Alto", "Medio", "Bajo")

# Estrato de cada ocupación según cada corte (1 = alto, 2 = medio, 3 = bajo)
grupo_k <- list(corte_7_9_11 = as.integer(datos$ocupaciones$estrato),
                corte_9_9_9  = as.integer(datos$ocupaciones$tercil))
nombres_corte <- c(corte_7_9_11 = "Corte 7/9/11", corte_9_9_9 = "Terciles 9/9/9")


# 1. ESTIMACIÓN ----------------------------------------------------------------------------
# modelo: "gradiente" (completo con 6 pendientes), "barrera_omegagrupo" (barrera con
# una omega por estrato) o "completo_omegagrupo" (completo con una omega por estrato).
# La semilla de lazos cercanos es la de la tabla; la de conocidos, esa más 1.
especificaciones <- tribble(
  ~id,                                 ~modelo,               ~corte,         ~semilla,
  "gradiente_corte_7_9_11",            "gradiente",           "corte_7_9_11", 20263182,
  "barrera_omegagrupo_corte_7_9_11",   "barrera_omegagrupo",  "corte_7_9_11", 20264143,
  "completo_omegagrupo_corte_7_9_11",  "completo_omegagrupo", "corte_7_9_11", 20264275,
  "gradiente_corte_9_9_9",             "gradiente",           "corte_9_9_9",  20263143,
  "barrera_omegagrupo_corte_9_9_9",    "barrera_omegagrupo",  "corte_9_9_9",  20264104,
  "completo_omegagrupo_corte_9_9_9",   "completo_omegagrupo", "corte_9_9_9",  20264236
)

modelo_stan <- cmdstan_model("01_scripts/stan/modelo_ard_general.stan", stanc_options = list("O1"))
socio <- c("Escolaridad", "Mujer", "Edad", "Tiene_hijos", "Pareja")

for (i in 1:nrow(especificaciones)) {
  for (tipo in c("f", "w")) {
    archivo <- file.path(carpeta_aj, paste0("ajuste_", tipo, "_", especificaciones$id[i], ".rds"))
    if (file.exists(archivo)) next
    g <- grupo_k[[especificaciones$corte[i]]]
    modelo <- especificaciones$modelo[i]

    # Distancias en unidades de 10 puntos ISEI
    Dd <- datos$Dabs_dest / 10
    Do <- datos$Dabs_orig / 10
    if (modelo == "gradiente") {
      # Seis matrices: la distancia se anula en las columnas (ocupaciones) que no
      # pertenecen al estrato. Orden: destino alto, medio, bajo; origen alto, medio, bajo.
      D <- list()
      for (ancla in list(Dd, Do)) {
        for (e in 1:3) D[[length(D) + 1]] <- sweep(ancla, 2, as.numeric(g == e), "*")
      }
    }
    if (modelo == "completo_omegagrupo") D <- list(Dd, Do)
    if (modelo == "barrera_omegagrupo")  D <- list()

    # Covariables: el modelo de barrera no tiene ninguna
    X_soc  <- datos$X_soc[, socio]
    X_zona <- datos$X_zona
    if (modelo == "barrera_omegagrupo") {
      X_soc  <- datos$X_soc[, 0, drop = FALSE]
      X_zona <- datos$X_zona[, 0, drop = FALSE]
    }

    # Grupos de sobredispersión: uno por ocupación o uno por estrato
    grupo_om <- 1:27
    if (modelo != "gradiente") grupo_om <- g

    Y <- datos$Y_f
    if (tipo == "w") Y <- datos$Y_w
    datos_stan <- list(
      N = datos$N, K = 27, L_soc = ncol(X_soc), L_zona = ncol(X_zona), Y = t(Y),
      X_soc = X_soc, X_zona = X_zona, J = length(D), D = D,
      log_mk = datos$ocupaciones$log_mk,
      nb = 1, G_om = length(unique(grupo_om)), grupo_om = grupo_om, prior_omega = 1,
      sd_pi = 2, sd_sigma_alpha = 2, sd_beta = 1)

    ajuste <- modelo_stan$sample(
      data = datos_stan, chains = 4, parallel_chains = 4,
      iter_warmup = 1000, iter_sampling = 1000, adapt_delta = 0.95, max_treedepth = 12,
      init = 0.5, seed = especificaciones$semilla[i] + (tipo == "w"), refresh = 200)

    variables <- c("mu_alpha", "sigma_alpha", "mu_alpha_norm", "C_norm", "pi_k", "pi_k_norm",
                   "b_marg", "tau_zona", "omega")
    if (length(D) > 0)    variables <- c(variables, "beta")
    if (ncol(X_soc) > 0)  variables <- c(variables, "tau_soc", "delta_soc")
    if (ncol(X_zona) > 0) variables <- c(variables, "delta_zona")
    saveRDS(list(id = especificaciones$id[i], tipo = tipo,
                 draws = ajuste$draws(variables = variables, format = "draws_array"),
                 sampler_diag = ajuste$sampler_diagnostics(format = "df"),
                 diag_summary = ajuste$diagnostic_summary(quiet = TRUE),
                 tiempo = ajuste$time()), archivo)
    file.remove(ajuste$output_files())
  }
}


# 2. (a) GRADIENTE POR ESTRATO ------------------------------------------------------------
filas <- list()
for (tipo in c("f", "w")) {
  # Gradiente común del modelo oficial
  of <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_completo.rds"))
  for (ancla in c("destino", "origen")) {
    x <- as.numeric(subset_draws(of$draws, variable = ifelse(ancla == "destino", "beta_dest", "beta_orig")))
    filas[[length(filas) + 1]] <- tibble(media = mean(x), q025 = quantile(x, 0.025), q975 = quantile(x, 0.975),
                                         tipo = tipo, corte = "Comun", ancla = ancla, estrato = "Todas")
  }
  # Seis pendientes de cada corte (beta[1] a beta[6])
  for (corte in names(grupo_k)) {
    aj <- readRDS(file.path(carpeta_aj, paste0("ajuste_", tipo, "_gradiente_", corte, ".rds")))
    beta <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "beta")))
    for (a in 1:2) {
      for (e in 1:3) {
        x <- beta[, 3 * (a - 1) + e]
        filas[[length(filas) + 1]] <- tibble(media = mean(x), q025 = quantile(x, 0.025), q975 = quantile(x, 0.975),
                                             tipo = tipo, corte = corte, ancla = c("destino", "origen")[a],
                                             estrato = estratos[e])
      }
    }
  }
}
gradiente <- bind_rows(filas)
write_csv(gradiente, file.path(carpeta_tab, "gradiente_por_estrato.csv"))


# 3. (b) SOBREDISPERSIÓN AGRUPADA FRENTE AL PROMEDIO DE LAS omega_k --------------------------
filas <- list()
for (tipo in c("f", "w")) {
  ob <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_barrier.rds"))
  oc <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_completo.rds"))
  omega_b <- unclass(as_draws_matrix(subset_draws(ob$draws, variable = "omega")))
  omega_c <- unclass(as_draws_matrix(subset_draws(oc$draws, variable = "omega")))
  prop_oficial <- (colMeans(omega_b) - colMeans(omega_c)) / (colMeans(omega_b) - 1)
  for (corte in names(grupo_k)) {
    gb <- readRDS(file.path(carpeta_aj, paste0("ajuste_", tipo, "_barrera_omegagrupo_", corte, ".rds")))
    gc <- readRDS(file.path(carpeta_aj, paste0("ajuste_", tipo, "_completo_omegagrupo_", corte, ".rds")))
    agr_b <- unclass(as_draws_matrix(subset_draws(gb$draws, variable = "omega")))
    agr_c <- unclass(as_draws_matrix(subset_draws(gc$draws, variable = "omega")))
    g <- grupo_k[[corte]]
    for (e in 1:3) {
      # En el modelo agrupado todas las ocupaciones del estrato tienen la misma omega:
      # basta con tomar la primera ocupación del estrato.
      k1 <- which(g == e)[1]
      prom_b <- rowMeans(omega_b[, g == e, drop = FALSE])        # promedio de las omega_k, draw a draw
      prop_agr <- (agr_b[, k1] - agr_c[, k1]) / (agr_b[, k1] - 1)
      filas[[length(filas) + 1]] <- tibble(
        tipo = tipo, corte = corte, estrato = estratos[e],
        prom_barrera = mean(prom_b), prom_barrera_q025 = quantile(prom_b, 0.025), prom_barrera_q975 = quantile(prom_b, 0.975),
        prom_prop = mean(prop_oficial[g == e]),
        agr_barrera = mean(agr_b[, k1]), agr_barrera_q025 = quantile(agr_b[, k1], 0.025),
        agr_barrera_q975 = quantile(agr_b[, k1], 0.975),
        agr_completo = mean(agr_c[, k1]),
        agr_prop = (mean(agr_b[, k1]) - mean(agr_c[, k1])) / (mean(agr_b[, k1]) - 1),
        agr_prop_q025 = quantile(prop_agr, 0.025), agr_prop_q975 = quantile(prop_agr, 0.975))
    }
  }
}
agrupada <- bind_rows(filas)
write_csv(agrupada, file.path(carpeta_tab, "omega_agrupada.csv"))
print(agrupada, width = Inf)


# 4. TABLAS S7.2 Y S7.3 (LaTeX) --------------------------------------------------------------
coma <- function(x, d = 3) {
  texto <- formatC(round(x, d), format = "f", digits = d, decimal.mark = ",", big.mark = ".")
  texto <- gsub("^-", "$-$", texto)
  texto[is.na(x)] <- "--"
  texto
}

# Tabla S7.2: una fila por estrato, columnas destino y origen de cada tipo de lazo
t74 <- gradiente %>%
  mutate(celda = paste0(coma(media), " [", coma(q025), "; ", coma(q975), "]")) %>%
  select(corte, estrato, ancla, tipo, celda) %>%
  pivot_wider(names_from = c(ancla, tipo), values_from = celda)
filas_tex <- c()
for (corte in c("Comun", names(grupo_k))) {
  titulo <- "Gradiente común (modelo oficial)"
  if (corte != "Comun") titulo <- paste("Gradiente por estrato:", nombres_corte[[corte]])
  if (length(filas_tex) > 0) filas_tex <- c(filas_tex, "\\addlinespace")
  filas_tex <- c(filas_tex, paste0("\\multicolumn{5}{l}{\\textit{", titulo, "}} \\\\"))
  d <- t74 %>% filter(corte == !!corte)
  filas_tex <- c(filas_tex, paste0(d$estrato, " & ", d$destino_f, " & ", d$origen_f, " & ",
                                   d$destino_w, " & ", d$origen_w, " \\\\"))
}
writeLines(c(
  "\\begin{table}[!htbp]", "\\centering", "\\scriptsize",
  "\\caption{Coeficientes de distancia por estrato de estatus de la ocupación}",
  "\\label{tab:S7_gradiente}",
  "\\begin{adjustbox}{max width=\\linewidth}", "\\begin{threeparttable}",
  "\\begin{tabular}{lcccc}", "\\toprule",
  "& \\multicolumn{2}{c}{\\textbf{Lazos cercanos}} & \\multicolumn{2}{c}{\\textbf{Conocidos}} \\\\\\cmidrule(lr){2-3}\\cmidrule(lr){4-5} \\textbf{Estrato de la ocupación} & Destino & Origen & Destino & Origen \\\\",
  "\\midrule", filas_tex, "\\bottomrule", "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  "\\item \\textit{Nota:} Modelo completo con seis pendientes: la distancia al destino y al origen tiene un coeficiente distinto según el estrato de la ocupación de contacto. Medias posteriores e IC al 95\\%, por cada 10 puntos ISEI.",
  "\\end{tablenotes}", "\\end{threeparttable}", "\\end{adjustbox}", "\\end{table}"
), "03_outputs/latex/supmat/S7_2_gradiente_estrato.tex", useBytes = TRUE)

# Tabla S7.3: promedio de omega_k frente a omega agrupada, y lo mismo para omega_prop
filas_tex <- c()
for (tipo in c("f", "w")) {
  for (corte in names(grupo_k)) {
    titulo <- paste0(ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), " --- ", nombres_corte[[corte]])
    if (length(filas_tex) > 0) filas_tex <- c(filas_tex, "\\addlinespace")
    filas_tex <- c(filas_tex, paste0("\\multicolumn{5}{l}{\\textit{", titulo, "}} \\\\"))
    d <- agrupada %>% filter(tipo == !!tipo, corte == !!corte)
    filas_tex <- c(filas_tex, paste0(
      d$estrato, " & ",
      coma(d$prom_barrera, 2), " [", coma(d$prom_barrera_q025, 2), "; ", coma(d$prom_barrera_q975, 2), "] & ",
      coma(d$agr_barrera, 2), " [", coma(d$agr_barrera_q025, 2), "; ", coma(d$agr_barrera_q975, 2), "] & ",
      coma(d$prom_prop, 3), " & ",
      coma(d$agr_prop, 3), " [", coma(d$agr_prop_q025, 3), "; ", coma(d$agr_prop_q975, 3), "] \\\\"))
  }
}
writeLines(c(
  "\\begin{table}[!htbp]", "\\centering", "\\scriptsize",
  "\\caption{Sobredispersión por estrato: promedio de las $\\omega_k$ frente a una $\\omega$ común al estrato}",
  "\\label{tab:S7_omega_agrupada}",
  "\\begin{adjustbox}{max width=\\linewidth}", "\\begin{threeparttable}",
  "\\begin{tabular}{lcccc}", "\\toprule",
  "& \\multicolumn{2}{c}{\\textbf{$\\omega$ basal (barrera)}} & \\multicolumn{2}{c}{\\textbf{$\\omega^{\\text{prop}}$}} \\\\\\cmidrule(lr){2-3}\\cmidrule(lr){4-5} \\textbf{Estrato} & Promedio de $\\omega_k$ & $\\omega$ agrupada & Promedio de $\\omega^{\\text{prop}}_k$ & $\\omega^{\\text{prop}}$ agrupada \\\\",
  "\\midrule", filas_tex, "\\bottomrule", "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  "\\item \\textit{Nota:} ``Promedio'': media sobre las ocupaciones del estrato de las $\\omega_k$ del modelo oficial (una por ocupación), calculada draw a draw. ``Agrupada'': modelo en que todas las ocupaciones del estrato comparten una sola $\\omega$ (en el modelo de barrera y en el completo). IC al 95\\%.",
  "\\end{tablenotes}", "\\end{threeparttable}", "\\end{adjustbox}", "\\end{table}"
), "03_outputs/latex/supmat/S7_3_omega_agrupada.tex", useBytes = TRUE)


# 5. FIGURAS S7.1 Y S7.2 -----------------------------------------------------------------------
colores <- c("Lazos cercanos" = "#9C2B1B", "Conocidos" = "#002B5B")
estilo <- theme_bw(base_size = 7, base_family = "serif") +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        strip.background = element_rect(fill = "grey70", colour = NA), strip.text = element_text(colour = "white"),
        legend.position = "bottom", legend.title = element_blank(),
        plot.caption = element_text(hjust = 1, colour = "grey25"))

# Figura S7.1: pendientes por estrato y pendiente común
d <- gradiente %>%
  mutate(corte = factor(ifelse(corte == "Comun", "Común", nombres_corte[corte]), levels = c("Común", nombres_corte)),
         estrato = factor(estrato, levels = rev(c("Todas", estratos))),
         lazo = factor(ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), levels = names(colores)),
         panel = paste0(str_to_sentence(ancla), " — ", corte),
         y = as.numeric(estrato) + ifelse(lazo == "Lazos cercanos", 0.15, -0.15))
fig <- ggplot(d, aes(y = y, colour = lazo)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey30") +
  geom_segment(aes(x = q025, xend = q975, yend = y), linewidth = 0.4) +
  geom_point(aes(x = media), size = 1.1) +
  scale_colour_manual(values = colores) +
  scale_y_continuous(breaks = 1:4, labels = levels(d$estrato)) +
  scale_x_continuous(labels = function(x) gsub("^-", "\u2212", format(x, decimal.mark = ","))) +
  facet_wrap(~panel, ncol = 3) +
  labs(x = "β (por cada 10 puntos ISEI)", y = "Estrato de la ocupación", caption = "Fuente: SSCNPA (2025)") +
  estilo
ggsave("03_outputs/figuras/supmat/S7_1_gradiente_estrato.pdf", fig, device = cairo_pdf, width = 15.9, height = 9.5, units = "cm")
ggsave("03_outputs/figuras/supmat/S7_1_gradiente_estrato.png", fig, width = 15.9, height = 9.5, units = "cm", dpi = 400, bg = "white")

# Figura S7.2: omega basal, promedio de las omega_k frente a omega agrupada
d <- bind_rows(
  agrupada %>% transmute(tipo, corte, estrato, version = "Promedio de ω_k", media = prom_barrera,
                         q025 = prom_barrera_q025, q975 = prom_barrera_q975),
  agrupada %>% transmute(tipo, corte, estrato, version = "ω agrupada", media = agr_barrera,
                         q025 = agr_barrera_q025, q975 = agr_barrera_q975)) %>%
  mutate(lazo = factor(ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), levels = names(colores)),
         corte = factor(nombres_corte[corte], levels = nombres_corte),
         estrato = factor(estrato, levels = rev(estratos)),
         y = as.numeric(estrato) + ifelse(version == "ω agrupada", -0.15, 0.15))
fig <- ggplot(d, aes(y = y, colour = version)) +
  geom_vline(xintercept = 1, linetype = "dashed", linewidth = 0.3, colour = "grey30") +
  geom_segment(aes(x = q025, xend = q975, yend = y), linewidth = 0.4) +
  geom_point(aes(x = media), size = 1.1) +
  scale_colour_manual(values = c("#002B5B", "#9C2B1B"), breaks = c("Promedio de ω_k", "ω agrupada")) +
  scale_y_continuous(breaks = 1:3, labels = rev(estratos)) +
  scale_x_continuous(labels = function(x) gsub("^-", "\u2212", format(x, decimal.mark = ","))) +
  facet_grid(corte ~ lazo, scales = "free_x") +
  labs(x = "ω basal (modelo de barrera)", y = "Estrato de la ocupación", caption = "Fuente: SSCNPA (2025)") +
  estilo
ggsave("03_outputs/figuras/supmat/S7_2_omega_agrupada.pdf", fig, device = cairo_pdf, width = 15.9, height = 8.5, units = "cm")
ggsave("03_outputs/figuras/supmat/S7_2_omega_agrupada.png", fig, width = 15.9, height = 8.5, units = "cm", dpi = 400, bg = "white")
