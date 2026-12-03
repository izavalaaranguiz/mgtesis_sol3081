# =============================================================================
# 04_tablas_figuras_tesis.R
#
# Genera las tablas (LaTeX) y figuras del texto principal de la tesis a partir de
# los resultados de 03_resultados_modelos.R. No estima modelos.
#
# Qué produce:
#   Paso 2   tabla1_ocupaciones.tex      Ocupaciones, ISEI, CASEN y descriptivos de los conteos
#   Paso 3   fig1_coef_distancias        Coeficientes de distancia (netos y brutos)
#   Paso 4   fig2_omega_ocupaciones      Sobredispersión basal y con covariables, por ocupación
#   Paso 5   tabla2_omega_estatus.tex    Sobredispersión y omega_prop por estrato de estatus
#   Paso 6   tabla3_omega_prop.tex       Segregación explicada por ocupación (omega_prop y Delta)
#   Paso 7   fig3_omega_prop             omega_prop por ocupación, cercanos y conocidos
#   Paso 8   fig4_delta_bloques          Aporte único promedio de cada bloque de covariables
#   Paso 9   tabla4_sensibilidad.tex     Resumen de la robustez
#   Paso 10  cifras_clave.txt            Cifras que se citan en el texto
#   Paso 11  f2_cohen_*.csv              f2 de Cohen para omega_prop y Delta omega_prop
#   Paso 12  descomposicion_aportes*.csv Aporte único y compartido de destino y origen
#   Paso 13  fig5_heterogeneidad         Gradiente según el estrato de origen del ego y de la ocupación
#
# Las tablas .tex y cifras_clave.txt quedan en 03_outputs/latex/tesis; las figuras
# (.pdf y .png) en 03_outputs/figuras/tesis; los .csv en 03_outputs/tablas/principales.
#
# Los pasos 9, 10 y 13 usan además resultados del material suplementario
# (carpeta 01_scripts/material_suplementario): resumen_especificaciones.csv
# (s7_9), la tabla de LOO (s5) y los ajustes de s7_2 y s7_8. Esos resultados ya
# están en 03_outputs, así que este script se puede correr sin rehacerlos.
# Tiempo de ejecución: alrededor de un minuto.
# =============================================================================

library(tidyverse)
library(posterior)


# PASO 1. DATOS, CARPETAS Y FORMATO ------------------------------------------------------

dir.create("03_outputs/latex/tesis", showWarnings = FALSE, recursive = TRUE)
dir.create("03_outputs/figuras/tesis", showWarnings = FALSE, recursive = TRUE)
salida_tex <- "03_outputs/latex/tesis"
salida_fig <- "03_outputs/figuras/tesis"
tablas     <- "03_outputs/tablas/principales"
ajustes    <- "03_outputs/estimaciones/principales"

datos <- readRDS("03_outputs/datos/datos_modelo.rds")

# Números con coma decimal y punto de miles, como en el texto: coma(-0.1864, 3) da "$-$0,186".
coma <- function(x, d = 2) {
  texto <- formatC(round(x, d), format = "f", digits = d, decimal.mark = ",", big.mark = ".")
  texto <- gsub("^-", "$-$", texto)      # signo menos de LaTeX
  texto[is.na(x)] <- "--"
  texto
}
# Misma función sin el signo menos de LaTeX, para el archivo de texto cifras_clave.txt.
coma_txt <- function(x, d = 3) gsub("\\$-\\$", "-", coma(x, d))

# Estilo de las figuras
ROJO <- "#9C2B1B"    # lazos cercanos
AZUL <- "#002B5B"    # conocidos
LETRA <- "serif"     # en Windows corresponde a Times New Roman
estilo <- theme_bw(base_size = 8, base_family = LETRA) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(linewidth = 0.2, colour = "grey90"),
        panel.border = element_rect(colour = "grey60", linewidth = 0.3),
        strip.background = element_rect(fill = "grey70", colour = NA),
        strip.text = element_text(colour = "white"),
        axis.text = element_text(colour = "black"),
        legend.position = "bottom", legend.title = element_blank(),
        legend.box.background = element_rect(colour = "black", linewidth = 0.3),
        plot.caption = element_text(size = 7, hjust = 1, colour = "grey25"))

# Ocupaciones con su estrato de estatus (corte del texto: 7 / 9 / 11), ordenadas
# de mayor a menor ISEI, que es el orden de todas las tablas y figuras.
ocupaciones <- datos$ocupaciones %>%
  mutate(titulo_estrato = recode(as.character(estrato),
                                 Alto  = "Estatus alto (ISEI $\\geq$ 66)",
                                 Medio = "Estatus medio (41 $\\leq$ ISEI $\\leq$ 65)",
                                 Bajo  = "Estatus bajo (ISEI $\\leq$ 40)"),
         etiqueta = paste0(label, " (", ISEI_j, ")")) %>%
  arrange(desc(ISEI_j), label)


# PASO 2. TABLA 1: OCUPACIONES Y DESCRIPTIVOS DE LOS CONTEOS ------------------------------
# Para cada ocupación: media, DE, mínimo, máximo y porcentaje de egos con al menos
# un contacto, en conocidos (w) y en lazos cercanos (f).
t1 <- ocupaciones %>%
  left_join(tibble(k = 1:27,
                   media_w = colMeans(datos$Y_w), de_w = apply(datos$Y_w, 2, sd),
                   min_w = apply(datos$Y_w, 2, min), max_w = apply(datos$Y_w, 2, max),
                   acceso_w = 100 * colMeans(datos$Y_w > 0),
                   media_f = colMeans(datos$Y_f), de_f = apply(datos$Y_f, 2, sd),
                   min_f = apply(datos$Y_f, 2, min), max_f = apply(datos$Y_f, 2, max),
                   acceso_f = 100 * colMeans(datos$Y_f > 0)), by = "k")

filas <- c()
for (e in levels(t1$estrato)) {
  d <- t1 %>% filter(estrato == e)
  filas <- c(filas, paste0("\\multicolumn{12}{l}{\\textit{", d$titulo_estrato[1], "}} \\\\[2pt]"))
  filas <- c(filas, paste0(
    d$label, " & ", d$isco_final, " & ", d$ISEI_j, " & ", coma(d$N_k, 0), " & ",
    coma(d$media_w), " & ", coma(d$de_w), " & [", d$min_w, ", ", d$max_w, "] & ", coma(d$acceso_w, 1), " & ",
    coma(d$media_f), " & ", coma(d$de_f), " & [", d$min_f, ", ", d$max_f, "] & ", coma(d$acceso_f, 1), " \\\\"))
  filas <- c(filas, "\\addlinespace")
}
writeLines(c(
  "\\begin{landscape}",
  "\\begin{table}[ht!]",
  "\\caption{Ocupaciones del generador de posición y estadísticos descriptivos}",
  "\\label{tab:tabla1}",
  "\\centering\\footnotesize",
  "\\begin{threeparttable}",
  "\\begin{tabular}{lccccccccccc}",
  "\\toprule",
  " & & & & \\multicolumn{4}{c}{\\textbf{Conocidos} ($w_{ik}$)} & \\multicolumn{4}{c}{\\textbf{Lazos cercanos} ($f_{ik}$)} \\\\",
  "\\cmidrule(lr){5-8}\\cmidrule(lr){9-12}",
  "\\textbf{Ocupación} & \\textbf{ISCO-08} & \\textbf{ISEI} & \\textbf{Población (CASEN)} & \\textbf{Media} & \\textbf{DE} & \\textbf{[Mín, Máx]} & \\textbf{\\% acceso} & \\textbf{Media} & \\textbf{DE} & \\textbf{[Mín, Máx]} & \\textbf{\\% acceso} \\\\",
  "\\midrule",
  filas,
  "\\bottomrule",
  "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  paste0("\\item \\textit{Nota:} $N$ = ", coma(datos$N, 0), " egos. $w_{ik}$ = conocidos (contactos totales menos lazos cercanos); $f_{ik}$ = familiares y amigos cercanos. \\% acceso = porcentaje de egos con al menos un contacto en la ocupación. Población = ocupados en la Región Metropolitana según CASEN 2024 (factor de expansión regional). Conteos truncados en 30."),
  "\\end{tablenotes}",
  "\\end{threeparttable}",
  "\\end{table}",
  "\\end{landscape}"
), file.path(salida_tex, "tabla1_ocupaciones.tex"), useBytes = TRUE)


# PASO 3. FIGURA 1: COEFICIENTES DE DISTANCIA ----------------------------------------------
# Punto lleno: beta del modelo completo (neto). Punto hueco: beta del modelo sin
# la otra distancia (bruto). La distancia entre ambos muestra cuánto del gradiente
# comparten el origen y el destino.
netos <- read_csv(file.path(tablas, "tabla_betas_oficial.csv"), show_col_types = FALSE) %>%
  filter(modelo == "completo") %>%
  transmute(tipo, referencia, media = beta_10pts, q025, q975, estimacion = "Neto (modelo completo)")
brutos <- read_csv(file.path(tablas, "tabla_bruto_vs_neto.csv"), show_col_types = FALSE) %>%
  transmute(tipo, referencia, media = beta_bruto, q025 = beta_bruto_q025, q975 = beta_bruto_q975,
            estimacion = "Bruto (sin la otra ancla)")
betas <- bind_rows(netos, brutos) %>%
  mutate(lazo = factor(ifelse(tipo == "f_ij", "Lazos cercanos", "Conocidos"), levels = c("Lazos cercanos", "Conocidos")),
         estimacion = factor(estimacion, levels = c("Neto (modelo completo)", "Bruto (sin la otra ancla)")),
         # cuatro filas por ancla: cercanos neto, cercanos bruto, conocidos neto, conocidos bruto
         y = ifelse(referencia == "destino", 2, 1) +
             ifelse(lazo == "Lazos cercanos", 0.27, -0.09) - ifelse(estimacion == "Neto (modelo completo)", 0, 0.18))

fig1 <- ggplot(betas, aes(y = y, colour = lazo)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey30") +
  geom_segment(aes(x = q025, xend = q975, yend = y), linewidth = 0.4) +
  geom_point(aes(x = media, shape = estimacion), size = 1.6, fill = "white", stroke = 0.6) +
  scale_colour_manual(values = c("Lazos cercanos" = ROJO, "Conocidos" = AZUL)) +
  scale_shape_manual(values = c("Neto (modelo completo)" = 16, "Bruto (sin la otra ancla)" = 21)) +
  scale_y_continuous(breaks = c(1, 2), labels = c("Origen (hogar a los 15 años)", "Destino (posición actual)"),
                     limits = c(0.55, 2.45)) +
  scale_x_continuous(labels = function(x) gsub("^-", "−", format(x, decimal.mark = ","))) +
  guides(colour = guide_legend(order = 1), shape = guide_legend(order = 2)) +
  labs(x = "β (cambio en la log-tasa de contacto por cada 10 puntos de distancia ISEI)", y = NULL,
       caption = "Fuente: SSCNPA (2025). Puntos: media posterior; barras: IC 95%.") +
  estilo
ggsave(file.path(salida_fig, "fig1_coef_distancias.pdf"), fig1, device = cairo_pdf, width = 15.9, height = 7, units = "cm")
ggsave(file.path(salida_fig, "fig1_coef_distancias.png"), fig1, width = 15.9, height = 7, units = "cm", dpi = 400, bg = "white")


# PASO 4. FIGURA 2: SOBREDISPERSIÓN POR OCUPACIÓN ------------------------------------------
# omega_k del modelo de barrera (basal) y del modelo completo, con IC al 95%.
filas <- list()
for (tipo in c("f", "w")) {
  for (modelo in c("barrier", "completo")) {
    aj <- readRDS(file.path(ajustes, paste0("ajuste_", tipo, "_", modelo, ".rds")))
    om <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "omega")))
    filas[[length(filas) + 1]] <- tibble(k = 1:27, tipo = tipo, modelo = modelo, mean = colMeans(om),
                                         q025 = apply(om, 2, quantile, 0.025), q975 = apply(om, 2, quantile, 0.975))
  }
}
omegas <- bind_rows(filas) %>%
  left_join(ocupaciones %>% select(k, etiqueta, ISEI_j, estrato), by = "k") %>%
  mutate(lazo = factor(ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), levels = c("Lazos cercanos", "Conocidos")),
         serie = ifelse(modelo == "barrier", "Sin covariables (Basal, ω)", "Con covariables (Completo, ω′)"),
         serie = factor(serie, levels = c("Sin covariables (Basal, ω)", "Con covariables (Completo, ω′)")),
         fila = match(etiqueta, rev(ocupaciones$etiqueta)),                 # 1 = abajo (menor ISEI)
         y = fila + ifelse(modelo == "barrier", 0.2, -0.2))
separadores <- c(sum(ocupaciones$estrato == "Bajo"), sum(ocupaciones$estrato != "Alto")) + 0.5

fig2 <- ggplot(omegas, aes(y = y, colour = serie)) +
  geom_vline(xintercept = 1, linetype = "dashed", linewidth = 0.3, colour = "grey30") +
  geom_hline(yintercept = separadores, colour = "grey75", linewidth = 0.3) +
  geom_segment(aes(x = q025, xend = q975, yend = y), linewidth = 0.3) +
  geom_point(aes(x = mean), size = 0.9) +
  scale_colour_manual(values = c(AZUL, ROJO)) +
  scale_y_continuous(breaks = 1:27, labels = rev(ocupaciones$etiqueta), expand = c(0.01, 0.01)) +
  facet_wrap(~lazo) +
  labs(x = "ω (sobredispersión; ω = 1 indica mezcla aleatoria)", y = NULL, caption = "Fuente: SSCNPA (2025)") +
  estilo + theme(text = element_text(size = 6), axis.text = element_text(size = 5),
                 legend.text = element_text(size = 6), legend.key.height = unit(0.6, "lines"),
                 plot.caption = element_text(size = 5.5))
ggsave(file.path(salida_fig, "fig2_omega_ocupaciones.pdf"), fig2, device = cairo_pdf, width = 15.9, height = 9, units = "cm")
ggsave(file.path(salida_fig, "fig2_omega_ocupaciones.png"), fig2, width = 15.9, height = 9, units = "cm", dpi = 400, bg = "white")


# PASO 5. TABLA 2: SOBREDISPERSIÓN Y omega_prop POR ESTRATO --------------------------------
omega_prop <- read_csv(file.path(tablas, "tabla_omega_prop_oficial.csv"), show_col_types = FALSE) %>%
  filter(modelo == "completo") %>%
  mutate(tipo = substr(tipo, 1, 1)) %>%
  left_join(ocupaciones %>% select(k, estrato), by = "k")

t2 <- omega_prop %>%
  group_by(tipo, estrato) %>%
  summarise(n = n(),
            w_media = mean(omega_barrier), w_mediana = median(omega_barrier),
            wc_media = mean(omega_modelo), wc_mediana = median(omega_modelo),
            prop = mean(omega_prop), .groups = "drop") %>%
  arrange(desc(tipo == "f"), estrato)   # primero lazos cercanos, luego conocidos

filas <- paste0(
  ifelse(t2$estrato == "Alto", ifelse(t2$tipo == "f", "Lazos cercanos", "Conocidos"), ""), " & ",
  as.character(t2$estrato), " & ", t2$n, " & ",
  coma(t2$w_media), " & ", coma(t2$w_mediana), " & ", coma(t2$wc_media), " & ", coma(t2$wc_mediana), " & ",
  coma(t2$prop, 3), " \\\\")
filas <- append(filas, "\\midrule", after = 3)
writeLines(c(
  "\\begin{table}[ht!]",
  "\\caption{Sobredispersión basal ($\\omega$), con covariables ($\\omega'$) y proporción explicada según estatus de la ocupación}",
  "\\label{tab:omega_estatus}",
  "\\centering",
  "\\begin{threeparttable}",
  "\\begin{tabular}{llcccccc}",
  "\\toprule",
  " & & & \\multicolumn{2}{c}{$\\omega_k$ basal} & \\multicolumn{2}{c}{$\\omega'_k$ completo} & $\\omega^{\\text{prop}}_k$ \\\\",
  "\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}\\cmidrule(lr){8-8}",
  "\\textbf{Vínculo} & \\textbf{Estatus} & \\textbf{$n_k$} & Media & Mediana & Media & Mediana & Media \\\\",
  "\\midrule",
  filas,
  "\\bottomrule",
  "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  "\\item \\textit{Nota:} Medias posteriores de $\\omega_k$ y $\\omega'_k$, promediadas (media y mediana) sobre las ocupaciones de cada nivel de estatus (alto $\\geq$ 66; medio 41--65; bajo $\\leq$ 40). $\\omega^{\\text{prop}}_k=(\\omega_k-\\omega'_k)/(\\omega_k-1)$, promediada sobre las ocupaciones. $\\omega$ no es comparable en nivel entre vínculos.",
  "\\end{tablenotes}",
  "\\end{threeparttable}",
  "\\end{table}"
), file.path(salida_tex, "tabla2_omega_estatus.tex"), useBytes = TRUE)


# PASO 6. TABLA 3: SEGREGACIÓN EXPLICADA POR OCUPACIÓN ----------------------------------------
# Exceso basal (omega - 1), residuo (omega' - 1), omega_prop y aporte único de la
# distancia al destino, de la distancia al origen y de ambas distancias.
bloques <- read_csv(file.path(tablas, "tabla_delta_bloques_por_ocupacion.csv"), show_col_types = FALSE)

t3 <- bloques %>%
  filter(bloque == "omega_prop completo") %>%
  transmute(tipo, k, exceso = omega_barrier - 1, residuo = omega_completo - 1, prop = delta) %>%
  left_join(bloques %>% filter(bloque == "Destino (ISEI propio)") %>% select(tipo, k, d_dest = delta), by = c("tipo", "k")) %>%
  left_join(bloques %>% filter(bloque == "Origen (ISEI sost. 15)") %>% select(tipo, k, d_orig = delta), by = c("tipo", "k")) %>%
  left_join(bloques %>% filter(bloque == "Distancias (ambas)") %>% select(tipo, k, d_amb = delta), by = c("tipo", "k")) %>%
  pivot_wider(names_from = tipo, values_from = c(exceso, residuo, prop, d_dest, d_orig, d_amb)) %>%
  left_join(ocupaciones %>% select(k, label, ISEI_j, estrato, titulo_estrato), by = "k") %>%
  arrange(desc(ISEI_j), label)

columnas <- c("exceso_f", "residuo_f", "prop_f", "d_dest_f", "d_orig_f", "d_amb_f",
              "exceso_w", "residuo_w", "prop_w", "d_dest_w", "d_orig_w", "d_amb_w")
decimales <- c(2, 2, 2, 3, 3, 3, 2, 2, 2, 3, 3, 3)

filas <- c()
for (e in levels(t3$estrato)) {
  d <- t3 %>% filter(estrato == e)
  filas <- c(filas, paste0("\\multicolumn{14}{l}{\\textit{", d$titulo_estrato[1], "}} \\\\[2pt]"))
  for (i in 1:nrow(d)) {
    valores <- c()
    for (j in 1:12) valores <- c(valores, coma(d[[columnas[j]]][i], decimales[j]))
    filas <- c(filas, paste0(d$label[i], " & ", d$ISEI_j[i], " & ", paste(valores, collapse = " & "), " \\\\"))
  }
  promedios <- c()
  for (j in 1:12) promedios <- c(promedios, coma(mean(d[[columnas[j]]]), decimales[j]))
  filas <- c(filas, paste0("\\textit{Promedio} &  & ", paste(promedios, collapse = " & "), " \\\\"), "\\addlinespace")
}
promedios <- c()
for (j in 1:12) promedios <- c(promedios, coma(mean(t3[[columnas[j]]]), decimales[j]))
filas <- c(filas, "\\midrule", paste0("\\textbf{Todas las ocupaciones (promedio)} &  & ", paste(promedios, collapse = " & "), " \\\\"))

writeLines(c(
  "\\begin{landscape}",
  "\\begin{table}[ht!]",
  "\\caption{Segregación explicada por las covariables y aporte único de la similitud de estatus, por ocupación y tipo de lazo}",
  "\\label{tab:omega_prop_ocupaciones}",
  "\\centering\\scriptsize",
  "\\begin{threeparttable}",
  "\\begin{tabular}{lc cccccc cccccc}",
  "\\toprule",
  " & & \\multicolumn{6}{c}{\\textbf{Lazos cercanos} ($f_{ik}$)} & \\multicolumn{6}{c}{\\textbf{Conocidos} ($w_{ik}$)} \\\\",
  "\\cmidrule(lr){3-8}\\cmidrule(lr){9-14}",
  " & & \\textbf{Exceso} & \\textbf{Residual} & & \\multicolumn{3}{c}{$\\boldsymbol{\\Delta\\omega^{\\text{prop}}}$} & \\textbf{Exceso} & \\textbf{Residual} & & \\multicolumn{3}{c}{$\\boldsymbol{\\Delta\\omega^{\\text{prop}}}$} \\\\",
  "\\cmidrule(lr){6-8}\\cmidrule(lr){12-14}",
  "\\textbf{Ocupación} & \\textbf{ISEI} & $\\omega-1$ & $\\omega'-1$ & $\\boldsymbol{\\omega^{\\text{prop}}}$ & Destino & Origen & Ambas & $\\omega-1$ & $\\omega'-1$ & $\\boldsymbol{\\omega^{\\text{prop}}}$ & Destino & Origen & Ambas \\\\",
  "\\midrule",
  filas,
  "\\bottomrule",
  "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  "\\item \\textit{Nota:} Medias posteriores. El exceso sobre la mezcla aleatoria ($\\omega-1$) se divide en una parte explicada por el conjunto de covariables y una parte residual ($\\omega'-1$); $\\omega^{\\text{prop}}=(\\omega-\\omega')/(\\omega-1)$. $\\Delta\\omega^{\\text{prop}}$: aporte único de la distancia al destino, de la distancia al origen y de ambas distancias en conjunto. El aporte de ambas no equivale a la suma de los aportes individuales, pues incluye la parte que destino y origen explican indistintamente. Valores negativos: las covariables no reducen la sobredispersión. $\\omega$ no es comparable en nivel entre tipos de lazo.",
  "\\end{tablenotes}",
  "\\end{threeparttable}",
  "\\end{table}",
  "\\end{landscape}"
), file.path(salida_tex, "tabla3_omega_prop.tex"), useBytes = TRUE)


# PASO 7. FIGURA 3: omega_prop POR OCUPACIÓN ------------------------------------------------
d7 <- omega_prop %>%
  left_join(ocupaciones %>% select(k, etiqueta), by = "k") %>%
  mutate(lazo = factor(ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), levels = c("Lazos cercanos", "Conocidos")),
         fila = match(etiqueta, rev(ocupaciones$etiqueta)))
promedios_lazo <- d7 %>% group_by(lazo) %>% summarise(m = mean(omega_prop))

fig3 <- ggplot(d7, aes(x = omega_prop, y = fila, colour = lazo, shape = lazo)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey30") +
  geom_vline(data = promedios_lazo, aes(xintercept = m, colour = lazo), linetype = "dashed", linewidth = 0.3, show.legend = FALSE) +
  geom_hline(yintercept = separadores, colour = "grey75", linewidth = 0.3) +
  geom_point(size = 1.3) +
  scale_colour_manual(values = c("Lazos cercanos" = ROJO, "Conocidos" = AZUL)) +
  scale_y_continuous(breaks = 1:27, labels = rev(ocupaciones$etiqueta), expand = c(0.01, 0.01)) +
  scale_x_continuous(labels = function(x) gsub("^-", "−", format(x, decimal.mark = ","))) +
  labs(x = "ω_prop (proporción de la sobredispersión explicada por las covariables)", y = NULL,
       caption = "Fuente: SSCNPA (2025). Líneas punteadas: promedio de las 27 ocupaciones.") +
  estilo + theme(text = element_text(size = 6), axis.text = element_text(size = 5.5),
                 legend.text = element_text(size = 6), legend.key.height = unit(0.6, "lines"),
                 plot.caption = element_text(size = 5.5))
ggsave(file.path(salida_fig, "fig3_omega_prop.pdf"), fig3, device = cairo_pdf, width = 13, height = 10, units = "cm")
ggsave(file.path(salida_fig, "fig3_omega_prop.png"), fig3, width = 13, height = 10, units = "cm", dpi = 400, bg = "white")


# PASO 8. FIGURA 4: APORTE ÚNICO PROMEDIO DE CADA BLOQUE -------------------------------------
d8 <- read_csv(file.path(tablas, "tabla_delta_bloques_resumen.csv"), show_col_types = FALSE) %>%
  mutate(lazo = factor(ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), levels = c("Lazos cercanos", "Conocidos")),
         bloque = factor(bloque, levels = rev(c("Destino (ISEI propio)", "Origen (ISEI sost. 15)", "Distancias (ambas)",
                                                "Sociodemográfico (5)", "Escolaridad", "Sexo (mujer)", "Territorial"))),
         bloque_txt = recode(as.character(bloque),
                             "Destino (ISEI propio)" = "Distancia al destino", "Origen (ISEI sost. 15)" = "Distancia al origen",
                             "Distancias (ambas)" = "Ambas distancias", "Sociodemográfico (5)" = "Sociodemográficas (5)",
                             "Sexo (mujer)" = "Sexo", "Territorial" = "Tamaño de comuna"),
         y = as.numeric(bloque) + ifelse(lazo == "Lazos cercanos", 0.17, -0.17))
etiquetas_bloque <- d8 %>% distinct(bloque, bloque_txt) %>% arrange(bloque) %>% pull(bloque_txt)

fig4 <- ggplot(d8, aes(y = y, colour = lazo)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey30") +
  geom_segment(aes(x = q025, xend = q975, yend = y), linewidth = 0.4) +
  geom_point(aes(x = delta_prom), size = 1.6) +
  scale_colour_manual(values = c("Lazos cercanos" = ROJO, "Conocidos" = AZUL)) +
  scale_y_continuous(breaks = 1:7, labels = etiquetas_bloque) +
  scale_x_continuous(labels = function(x) gsub("^-", "−", format(x, decimal.mark = ","))) +
  labs(x = "Δω_prop (aporte único a la segregación explicada, promedio de las 27 ocupaciones)", y = NULL,
       caption = "Fuente: SSCNPA (2025). Puntos: media posterior; barras: IC 95%.") +
  estilo
ggsave(file.path(salida_fig, "fig4_delta_bloques.pdf"), fig4, device = cairo_pdf, width = 15.9, height = 7.5, units = "cm")
ggsave(file.path(salida_fig, "fig4_delta_bloques.png"), fig4, width = 15.9, height = 7.5, units = "cm", dpi = 400, bg = "white")


# PASO 9. TABLA 4: RESUMEN DE LA ROBUSTEZ ----------------------------------------------------
# Una fila por especificación, a partir de resumen_especificaciones.csv (script s7_9_resumen_robustez.R).
sens <- read_csv("03_outputs/tablas/material_suplementario/s7_9_resumen_robustez/resumen_especificaciones.csv", show_col_types = FALSE)
orden <- c("Modelo oficial (completo)", "Sin destinos imputados (N = 932)",
           "Prior de Zheng: 1/ω ~ U(0, 1)", "Similitud SAOM (β en escala de 10 puntos)",
           "Sin abogados/as", "Sin ingenieros/as", "Sin trabajadores/as agrícolas", "Sin las 7 de estatus alto",
           "Sin electricistas, mecánicos y contadores")
nombres_tex <- c("Modelo oficial", "Sin destinos asignados desde el sostenedor ($N$ = 932)",
                 "Prior de Zheng para $\\omega$: $1/\\omega\\sim U(0,1)$", "Similitud de los SAOM (escala de 10 puntos)",
                 "Sin abogados", "Sin ingenieros", "Sin trabajadores agrícolas", "Sin las 7 ocupaciones de estatus alto",
                 "Sin electricistas, mecánicos y contadores")
t4 <- sens %>%
  filter(especificacion %in% orden) %>%
  mutate(columna = paste(cantidad, tipo)) %>%
  select(especificacion, columna, media) %>%
  pivot_wider(names_from = columna, values_from = media) %>%
  mutate(especificacion = factor(especificacion, levels = orden)) %>%
  arrange(especificacion)
filas <- paste0(
  nombres_tex[match(t4$especificacion, orden)], " & ",
  coma(t4[["β destino Lazos cercanos"]], 3), " & ", coma(t4[["β origen Lazos cercanos"]], 3), " & ",
  coma(t4[["β destino Conocidos"]], 3), " & ", coma(t4[["β origen Conocidos"]], 3), " & ",
  coma(t4[["ω_prop promedio Lazos cercanos"]], 3), " & ", coma(t4[["ω_prop promedio Conocidos"]], 3), " \\\\")
filas <- append(filas, "\\midrule", after = 1)
writeLines(c(
  "\\begin{table}[ht!]",
  "\\caption{Robustez de los resultados principales}",
  "\\label{tab:sensibilidad}",
  "\\centering\\footnotesize",
  "\\begin{threeparttable}",
  "\\begin{tabular}{lcccccc}",
  "\\toprule",
  " & \\multicolumn{2}{c}{$\\beta$, lazos cercanos} & \\multicolumn{2}{c}{$\\beta$, conocidos} & \\multicolumn{2}{c}{$\\omega^{\\text{prop}}$ promedio} \\\\",
  "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}",
  "\\textbf{Especificación} & Destino & Origen & Destino & Origen & Cercanos & Conocidos \\\\",
  "\\midrule",
  filas,
  "\\bottomrule",
  "\\end{tabular}",
  "\\begin{tablenotes}\\footnotesize",
  "\\item \\textit{Nota:} Medias posteriores. $\\beta$ por cada 10 puntos ISEI. En las filas que excluyen ocupaciones, $\\omega^{\\text{prop}}$ se promedia sobre las ocupaciones restantes. Intervalos y detalle en la Sección~S7 del material suplementario.",
  "\\end{tablenotes}",
  "\\end{threeparttable}",
  "\\end{table}"
), file.path(salida_tex, "tabla4_sensibilidad.tex"), useBytes = TRUE)


# PASO 10. CIFRAS CLAVE PARA EL TEXTO ----------------------------------------------------------
# Archivo de texto con las cifras que se citan en el capítulo de resultados.
# Los números se escriben con coma_txt(), sin el signo menos de LaTeX.
b   <- read_csv(file.path(tablas, "tabla_betas_oficial.csv"), show_col_types = FALSE)
cc  <- read_csv(file.path(tablas, "tabla_contrastes_oficial.csv"), show_col_types = FALSE)
bn  <- read_csv(file.path(tablas, "tabla_bruto_vs_neto.csv"), show_col_types = FALSE)
dr  <- read_csv(file.path(tablas, "tabla_delta_bloques_resumen.csv"), show_col_types = FALSE)
loo <- read_csv("03_outputs/tablas/material_suplementario/s5_loo/tabla_loo.csv", show_col_types = FALSE)
lazo_txt <- c(f = "Cercanos", w = "Conocidos", f_ij = "Cercanos", w_ij = "Conocidos")

lineas <- c("CIFRAS CLAVE DE LA TESIS", paste("Generado:", Sys.time()), "")

lineas <- c(lineas, "== Coeficientes de distancia (modelo completo, por 10 puntos ISEI) ==")
for (i in which(b$modelo == "completo")) {
  lineas <- c(lineas, sprintf("%s, %s: beta = %s [%s; %s]; %s%% por 10 pts; %s%% a 30 pts",
    lazo_txt[b$tipo[i]], b$referencia[i],
    coma_txt(b$beta_10pts[i], 3), coma_txt(b$q025[i], 3),
    coma_txt(b$q975[i], 3), coma_txt(b$pct_10pts[i], 1),
    coma_txt(b$pct_30pts[i], 1)))
}
lineas <- c(lineas, "", "== Contrastes (modelo completo) ==")
for (i in which(cc$modelo == "completo")) {
  lineas <- c(lineas, sprintf("%s | %s | %s: diferencia = %s [%s; %s]; P = %s",
    cc$contraste[i], cc$tipo[i], cc$referencia[i],
    coma_txt(cc$dif_media[i], 3), coma_txt(cc$q025[i], 3),
    coma_txt(cc$q975[i], 3), coma_txt(cc$prob_x_mas_empinado[i], 3)))
}
lineas <- c(lineas, "", "== Gradiente bruto (sin la otra ancla) vs neto (modelo completo) ==")
for (i in 1:nrow(bn)) {
  lineas <- c(lineas, sprintf("%s, %s: bruto = %s; neto = %s; conserva el %s%%",
    lazo_txt[bn$tipo[i]], bn$referencia[i],
    coma_txt(bn$beta_bruto[i], 3), coma_txt(bn$beta_neto[i], 3),
    coma_txt(100 * bn$razon_neto_bruto[i], 0)))
}
lineas <- c(lineas, "", "== Sobredispersión y omega_prop por estrato (Tabla 2) ==")
for (i in 1:nrow(t2)) {
  lineas <- c(lineas, sprintf("%s, %s: omega = %s (mediana %s); omega' = %s; omega_prop = %s",
    lazo_txt[t2$tipo[i]], t2$estrato[i], coma_txt(t2$w_media[i], 2), coma_txt(t2$w_mediana[i], 2),
    coma_txt(t2$wc_media[i], 2), coma_txt(t2$prop[i], 3)))
}
for (tipo in c("f", "w")) {
  d <- omega_prop %>% filter(tipo == !!tipo)
  lineas <- c(lineas, sprintf("%s: omega_prop promedio de las 27 = %s; correlación omega_prop-ISEI = %s; mayor: %s (%s); menor: %s (%s)",
    lazo_txt[tipo], coma_txt(mean(d$omega_prop), 3), coma_txt(cor(d$omega_prop, d$ISEI_j), 2),
    d$label[which.max(d$omega_prop)], coma_txt(max(d$omega_prop), 3),
    d$label[which.min(d$omega_prop)], coma_txt(min(d$omega_prop), 3)))
}
pf <- omega_prop %>% select(k, tipo, omega_prop) %>% pivot_wider(names_from = tipo, values_from = omega_prop)
lineas <- c(lineas, sprintf("omega_prop mayor en cercanos que en conocidos en %d de 27 ocupaciones; correlación entre ambos = %s",
                            sum(pf$f > pf$w), coma_txt(cor(pf$f, pf$w), 2)))
lineas <- c(lineas, "", "== Aporte único promedio de cada bloque (Figura 4) ==")
for (i in 1:nrow(dr)) {
  lineas <- c(lineas, sprintf("%s, %s: Delta = %s [%s; %s]; P(>0) = %s",
    lazo_txt[dr$tipo[i]], dr$bloque[i], coma_txt(dr$delta_prom[i], 3),
    coma_txt(dr$q025[i], 3), coma_txt(dr$q975[i], 3), coma_txt(dr$p_pos[i], 2)))
}
lineas <- c(lineas, "", "== Comparación de modelos (LOO-CV) ==")
for (i in 1:nrow(loo)) {
  lineas <- c(lineas, sprintf("%s, %s: LOO-CV = %s; diferencia de elpd con el completo = %s (EE %s)",
    lazo_txt[loo$tipo[i]], loo$modelo[i], coma_txt(loo$looic[i], 0),
    coma_txt(loo$dif_elpd[i], 0), coma_txt(loo$dif_se[i], 0)))
}
lineas <- c(lineas, "", "== Robustez: rango de beta y omega_prop entre especificaciones (Tabla 4) ==")
for (cantidad in c("β destino", "β origen", "ω_prop promedio")) {
  for (lazo in c("Lazos cercanos", "Conocidos")) {
    v <- sens$media[sens$cantidad == cantidad & sens$tipo == lazo]
    lineas <- c(lineas, sprintf("%s, %s: entre %s y %s", cantidad, lazo,
                                coma_txt(min(v), 3), coma_txt(max(v), 3)))
  }
}


# PASO 11. f2 DE COHEN PARA omega_prop Y Delta omega_prop -------------------------------------
# omega_prop funciona como un R2 (proporción del exceso de sobredispersión que
# explican las covariables) y Delta omega_prop como un R2 incremental. Por eso se
# traducen a f2 de Cohen (Cohen 1988; Selya et al. 2012):
#   f2 global      = omega_prop / (1 - omega_prop): parte explicada sobre parte residual
#   f2 incremental = Delta omega_prop / (1 - omega_prop): aporte de un bloque sobre lo no explicado
# Umbrales convencionales: 0,02 pequeño; 0,15 mediano; 0,35 grande. El f2 crece
# mucho cuando omega' está cerca de 1 y es negativo si omega_prop < 0.
# Valor puntual con las medias posteriores; intervalos con las draws.
bloques_sin <- c(destino = "sin_destino", origen = "sin_origen", ambas = "sin_distancias",
                 socio = "sin_socio", escolaridad = "sin_escolaridad", sexo = "sin_mujer", comuna = "sin_zona")
estrato_k <- datos$ocupaciones$estrato                          # estrato de k = 1, ..., 27
grupos <- list(Todas = 1:27, Alto = which(estrato_k == "Alto"),
               Medio = which(estrato_k == "Medio"), Bajo = which(estrato_k == "Bajo"))

omega_aj <- list()      # draws de omega de cada ajuste (4.000 x 27)
for (tipo in c("f", "w")) {
  for (modelo in c("barrier", "completo", bloques_sin)) {
    aj <- readRDS(file.path(ajustes, paste0("ajuste_", tipo, "_", modelo, ".rds")))
    omega_aj[[paste(tipo, modelo, sep = "_")]] <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "omega")))
  }
}

f2_ocup <- list(); f2_prom <- list(); deltas <- list()
for (tipo in c("f", "w")) {
  w_bar <- omega_aj[[paste0(tipo, "_barrier")]]
  w_com <- omega_aj[[paste0(tipo, "_completo")]]
  prop_d <- (w_bar - w_com) / (w_bar - 1)                                   # draws x 27
  prop_m <- (colMeans(w_bar) - colMeans(w_com)) / (colMeans(w_bar) - 1)     # medias (como la Tabla 3)
  ocup <- tibble(tipo = tipo, k = 1:27, exceso_residual = colMeans(w_com) - 1,
                 omega_prop = prop_m, f2_global = prop_m / (1 - prop_m))

  # f2 global de los promedios
  for (g in names(grupos)) {
    p <- rowMeans(prop_d[, grupos[[g]], drop = FALSE])
    p_punto <- mean(prop_m[grupos[[g]]])
    f2_prom[[length(f2_prom) + 1]] <- tibble(
      tipo = tipo, grupo = g, bloque = "Todas las covariables", cantidad = c("omega_prop", "f2"),
      media = c(p_punto, p_punto / (1 - p_punto)),
      q025 = c(quantile(p, 0.025), quantile(p / (1 - p), 0.025)),
      q975 = c(quantile(p, 0.975), quantile(p / (1 - p), 0.975)))
  }

  # f2 incremental de cada bloque
  for (bl in names(bloques_sin)) {
    w_sin <- omega_aj[[paste(tipo, bloques_sin[[bl]], sep = "_")]]
    delta_d <- (w_sin - w_com) / (w_bar - 1)
    delta_m <- (colMeans(w_sin) - colMeans(w_com)) / (colMeans(w_bar) - 1)
    ocup[[paste0("delta_", bl)]] <- delta_m
    ocup[[paste0("f2_", bl)]]    <- delta_m / (1 - prop_m)
    deltas[[paste(tipo, bl)]] <- list(draws = delta_d, medias = delta_m)          # se usa en el paso 12
    for (g in names(grupos)) {
      p <- rowMeans(prop_d[, grupos[[g]], drop = FALSE])
      d <- rowMeans(delta_d[, grupos[[g]], drop = FALSE])
      p_punto <- mean(prop_m[grupos[[g]]])
      d_punto <- mean(delta_m[grupos[[g]]])
      f2_prom[[length(f2_prom) + 1]] <- tibble(
        tipo = tipo, grupo = g, bloque = bl, cantidad = c("delta", "f2"),
        media = c(d_punto, d_punto / (1 - p_punto)),
        q025 = c(quantile(d, 0.025), quantile(d / (1 - p), 0.025)),
        q975 = c(quantile(d, 0.975), quantile(d / (1 - p), 0.975)))
    }
  }
  f2_ocup[[tipo]] <- ocup
}
f2_ocup <- bind_rows(f2_ocup) %>% left_join(ocupaciones %>% select(k, label, ISEI_j, estrato), by = "k")
f2_prom <- bind_rows(f2_prom)
write_csv(f2_ocup, file.path(tablas, "f2_cohen_por_ocupacion.csv"))
write_csv(f2_prom, file.path(tablas, "f2_cohen_promedios.csv"))

lineas <- c(lineas, "", "== f² de Cohen (PASO 11) ==",
            "f² global = omega_prop / (1 - omega_prop); f² incremental = Delta / (1 - omega_prop). Umbrales: 0,02 / 0,15 / 0,35")
for (i in which(f2_prom$cantidad == "f2" &
                f2_prom$bloque %in% c("Todas las covariables", "destino", "origen", "ambas", "socio", "escolaridad"))) {
  tamano <- "grande"
  if (f2_prom$media[i] < 0.35) tamano <- "mediano"
  if (f2_prom$media[i] < 0.15) tamano <- "pequeño"
  if (f2_prom$media[i] < 0.02) tamano <- "despreciable"
  lineas <- c(lineas, sprintf("%s | %s | %s: f² = %s [%s; %s] (%s)",
    lazo_txt[f2_prom$tipo[i]], f2_prom$grupo[i], f2_prom$bloque[i],
    coma_txt(f2_prom$media[i], 3), coma_txt(f2_prom$q025[i], 3),
    coma_txt(f2_prom$q975[i], 3), tamano))
}
d <- f2_ocup %>% filter(f2_global >= 0.35) %>% arrange(tipo, desc(f2_global))
lineas <- c(lineas, "Ocupaciones con f² global >= 0,35 (y su exceso residual omega'-1):",
            sprintf("  %s, %s: f² global = %s; f² destino = %s; f² origen = %s; omega'-1 = %s",
                    lazo_txt[d$tipo], d$label, coma_txt(d$f2_global, 3), coma_txt(d$f2_destino, 3),
                    coma_txt(d$f2_origen, 3), coma_txt(d$exceso_residual, 2)))


# PASO 12. APORTE ÚNICO Y COMPARTIDO DE DESTINO Y ORIGEN ---------------------------------------
# El aporte único de un bloque es lo que se pierde al sacarlo solo a él. Lo que dos
# bloques correlacionados explican indistintamente no se pierde al sacar uno (el
# otro lo cubre), así que no aparece en ninguno de los dos aportes únicos:
#   Delta(ambas distancias) = Delta(destino) + Delta(origen) + compartido
# Lo mismo vale para la escolaridad dentro del bloque sociodemográfico.
aportes <- list()
for (tipo in c("f", "w")) {
  for (g in names(grupos)) {
    ks <- grupos[[g]]
    # promedio de cada Delta sobre las ocupaciones del grupo: valor puntual y draws
    pt <- list(); dw <- list()
    for (bl in c("destino", "origen", "ambas", "socio", "escolaridad")) {
      pt[[bl]] <- mean(deltas[[paste(tipo, bl)]]$medias[ks])
      dw[[bl]] <- rowMeans(deltas[[paste(tipo, bl)]]$draws[, ks, drop = FALSE])
    }
    puntos <- c(pt$destino, pt$origen, pt$destino + pt$origen, pt$ambas,
                pt$ambas - pt$destino - pt$origen, pt$socio, pt$escolaridad)
    draws_c <- list(dw$destino, dw$origen, dw$destino + dw$origen, dw$ambas,
                    dw$ambas - dw$destino - dw$origen, dw$socio, dw$escolaridad)
    aportes[[length(aportes) + 1]] <- tibble(
      tipo = tipo, grupo = g,
      cantidad = c("Único destino", "Único origen", "Suma de los únicos", "Ambas distancias (posición)",
                   "Compartido origen-destino", "Sociodemográficas (bloque)", "Escolaridad (único)"),
      media = puntos,
      q025 = sapply(draws_c, quantile, 0.025), q975 = sapply(draws_c, quantile, 0.975))
  }
}
aportes <- bind_rows(aportes)
por_ocup <- f2_ocup %>%
  transmute(tipo, k, label, ISEI_j, estrato, delta_destino, delta_origen, delta_ambas,
            compartido = delta_ambas - delta_destino - delta_origen,
            delta_socio, delta_escolaridad,
            escolaridad_sobre_socio = ifelse(delta_socio > 0.02, delta_escolaridad / delta_socio, NA))
write_csv(aportes, file.path(tablas, "descomposicion_aportes.csv"))
write_csv(por_ocup, file.path(tablas, "descomposicion_aportes_por_ocupacion.csv"))

lineas <- c(lineas, "", "== Lo único y lo compartido (PASO 12) ==",
            "Delta(ambas distancias) = Delta(destino) + Delta(origen) + compartido")
for (i in which(aportes$grupo == "Todas")) {
  lineas <- c(lineas, sprintf("%s | %s: %s [%s; %s]", lazo_txt[aportes$tipo[i]], aportes$cantidad[i],
    coma_txt(aportes$media[i], 3), coma_txt(aportes$q025[i], 3),
    coma_txt(aportes$q975[i], 3)))
}
for (tipo in c("f", "w")) {
  s <- aportes %>% filter(tipo == !!tipo, grupo == "Todas")
  lineas <- c(lineas, sprintf("%s: la escolaridad es el %s%% del aporte sociodemográfico promedio; lo compartido es el %s%% del aporte de la posición",
    lazo_txt[tipo],
    coma_txt(100 * s$media[s$cantidad == "Escolaridad (único)"] / s$media[s$cantidad == "Sociodemográficas (bloque)"], 0),
    coma_txt(100 * s$media[s$cantidad == "Compartido origen-destino"] / s$media[s$cantidad == "Ambas distancias (posición)"], 0)))
}
d <- por_ocup %>% filter(!is.na(escolaridad_sobre_socio), escolaridad_sobre_socio >= 0.5) %>% arrange(tipo, desc(delta_socio))
lineas <- c(lineas, "Ocupaciones donde la escolaridad es al menos la mitad del aporte sociodemográfico (bloque >= 0,02):",
  sprintf("  %s, %s: bloque = %s; escolaridad = %s (%s%%)", lazo_txt[d$tipo], d$label,
          coma_txt(d$delta_socio, 3), coma_txt(d$delta_escolaridad, 3), coma_txt(100 * d$escolaridad_sobre_socio, 0)))
d <- por_ocup %>% arrange(tipo, desc(delta_ambas)) %>% group_by(tipo) %>% slice_head(n = 5) %>% ungroup()
lineas <- c(lineas, "Las 5 ocupaciones con mayor aporte de la posición (ambas distancias), por lazo:",
  sprintf("  %s, %s: ambas = %s; destino = %s; origen = %s; compartido = %s", lazo_txt[d$tipo], d$label,
          coma_txt(d$delta_ambas, 3), coma_txt(d$delta_destino, 3),
          coma_txt(d$delta_origen, 3), coma_txt(d$compartido, 3)))


# PASO 13. FIGURA 5: HETEROGENEIDAD DEL GRADIENTE ------------------------------------------------
# Panel A: pendientes según el estrato de ORIGEN del ego (s7_8_interaccion_origen.R).
# Panel B: pendientes según el estrato de estatus de la OCUPACIÓN (s7_2_estratos.R, corte 7/9/11).
# En ambos ajustes hay seis pendientes, en este orden: destino_Alto, destino_Medio,
# destino_Bajo, origen_Alto, origen_Medio, origen_Bajo (beta[1] a beta[6]).
# "Común" es el modelo oficial. Los contrastes entre estratos se calculan draw a draw.
archivos <- c(A = "03_outputs/estimaciones/material_suplementario/s7_8_interaccion_origen/ajuste_%s_completo_interaccion_origen.rds",
              B = "03_outputs/estimaciones/material_suplementario/s7_2_estratos/ajuste_%s_gradiente_corte_7_9_11.rds")
paneles <- c(A = "A. Origen del ego", B = "B. Estatus de la ocupación")
estratos <- c("Alto", "Medio", "Bajo")

d13 <- list(); contrastes <- list()
for (tipo in c("f", "w")) {
  of <- readRDS(file.path(ajustes, paste0("ajuste_", tipo, "_completo.rds")))
  comun <- list(destino = as.numeric(subset_draws(of$draws, variable = "beta_dest")),
                origen  = as.numeric(subset_draws(of$draws, variable = "beta_orig")))
  for (pn in names(archivos)) {
    aj <- readRDS(sprintf(archivos[[pn]], tipo))
    beta <- unclass(as_draws_matrix(subset_draws(aj$draws, variable = "beta")))   # draws x 6
    for (ancla in c("destino", "origen")) {
      columnas <- 1:3
      if (ancla == "origen") columnas <- 4:6
      b <- list(Alto = beta[, columnas[1]], Medio = beta[, columnas[2]], Bajo = beta[, columnas[3]],
                "Común" = comun[[ancla]])
      for (g in names(b)) {
        d13[[length(d13) + 1]] <- tibble(media = mean(b[[g]]), q025 = quantile(b[[g]], 0.025),
                                         q975 = quantile(b[[g]], 0.975),
                                         tipo = tipo, panel = pn, ancla = ancla, estrato = g)
      }
      for (par in list(c("Alto", "Medio"), c("Alto", "Bajo"), c("Medio", "Bajo"))) {
        dif <- b[[par[1]]] - b[[par[2]]]
        contrastes[[length(contrastes) + 1]] <- tibble(
          media = mean(dif), q025 = quantile(dif, 0.025), q975 = quantile(dif, 0.975),
          tipo = tipo, panel = pn, ancla = ancla, contraste = paste(par, collapse = " - "),
          p_menor_que_0 = mean(dif < 0))
      }
    }
    for (g in 1:3) {                 # destino - origen dentro de cada estrato
      dif <- beta[, g] - beta[, g + 3]
      contrastes[[length(contrastes) + 1]] <- tibble(
        media = mean(dif), q025 = quantile(dif, 0.025), q975 = quantile(dif, 0.975),
        tipo = tipo, panel = pn, ancla = "destino - origen", contraste = estratos[g],
        p_menor_que_0 = mean(dif < 0))
    }
  }
}
d13 <- bind_rows(d13); contrastes <- bind_rows(contrastes)
write_csv(d13, file.path(tablas, "heterogeneidad_pendientes.csv"))
write_csv(contrastes, file.path(tablas, "contrastes_estratos.csv"))

d13 <- d13 %>%
  mutate(lazo  = factor(ifelse(tipo == "f", "Lazos cercanos", "Conocidos"), levels = c("Lazos cercanos", "Conocidos")),
         panel = factor(paneles[panel], levels = paneles),
         ancla = factor(ifelse(ancla == "destino", "Destino", "Origen"), levels = c("Destino", "Origen")),
         fila  = match(estrato, c("Bajo", "Medio", "Alto", "Común")),             # 4 = arriba
         y     = fila + ifelse(lazo == "Lazos cercanos", 0.15, -0.15))
fig5 <- ggplot(d13, aes(y = y, colour = lazo)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey30") +
  geom_hline(yintercept = 3.5, colour = "grey75", linewidth = 0.3) +             # separa "Común" de los estratos
  geom_segment(aes(x = q025, xend = q975, yend = y), linewidth = 0.4) +
  geom_point(aes(x = media), size = 1.3) +
  scale_colour_manual(values = c("Lazos cercanos" = ROJO, "Conocidos" = AZUL)) +
  scale_y_continuous(breaks = 1:4, labels = c("Bajo", "Medio", "Alto", "Común (oficial)")) +
  scale_x_continuous(labels = function(x) gsub("^-", "−", format(x, decimal.mark = ","))) +
  facet_grid(panel ~ ancla) +
  labs(x = "β (por cada 10 puntos de distancia ISEI)", y = NULL,
       caption = "Fuente: SSCNPA (2025). Puntos: media posterior; barras: IC 95%. Estratos: alto ≥ 66, medio 41–65, bajo ≤ 40.") +
  estilo + theme(strip.text.y = element_text(size = 7))
ggsave(file.path(salida_fig, "fig5_heterogeneidad.pdf"), fig5, device = cairo_pdf, width = 15.9, height = 11, units = "cm")
ggsave(file.path(salida_fig, "fig5_heterogeneidad.png"), fig5, width = 15.9, height = 11, units = "cm", dpi = 400, bg = "white")

lineas <- c(lineas, "", "== Heterogeneidad del gradiente (PASO 13, Figura 5) ==")
for (i in 1:nrow(d13)) {
  lineas <- c(lineas, sprintf("%s | %s | %s | %s: beta = %s [%s; %s]",
    substr(as.character(d13$panel[i]), 1, 1), d13$lazo[i], d13$ancla[i], d13$estrato[i],
    coma_txt(d13$media[i], 3), coma_txt(d13$q025[i], 3),
    coma_txt(d13$q975[i], 3)))
}
lineas <- c(lineas, "Contrastes (draw a draw, dentro de cada ajuste):")
for (i in 1:nrow(contrastes)) {
  lineas <- c(lineas, sprintf("%s | %s | %s | %s: %s [%s; %s]; P(<0) = %s",
    contrastes$panel[i], lazo_txt[contrastes$tipo[i]], contrastes$ancla[i], contrastes$contraste[i],
    coma_txt(contrastes$media[i], 3), coma_txt(contrastes$q025[i], 3),
    coma_txt(contrastes$q975[i], 3), coma_txt(contrastes$p_menor_que_0[i], 2)))
}

writeLines(lineas, file.path(salida_tex, "cifras_clave.txt"), useBytes = TRUE)
