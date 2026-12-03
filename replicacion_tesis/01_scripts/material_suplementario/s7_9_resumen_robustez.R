# =============================================================================
# s7_9_resumen_robustez.R
#
# Resumen de la robustez: junta en una tabla las cantidades clave de todas las
# especificaciones (beta de destino, beta de origen, su diferencia y omega_prop
# promedio, en lazos cercanos y conocidos) y dibuja la Figura S7.9 del material
# suplementario. La tabla resumen_especificaciones.csv es la base de la Tabla 4
# del texto principal (script 04_tablas_figuras_tesis.R).
#
# No estima modelos. Usa los ajustes oficiales (02) y los archivos resumen_robustez.csv
# que escriben los scripts s7_1, s7_3, s7_4, s7_5, s7_6 y s7_7,
# por lo que debe correrse después de ellos.
#
# Salidas: 03_outputs/tablas/material_suplementario/s7_9_resumen_robustez/resumen_especificaciones.csv,
#          03_outputs/figuras/supmat/S7_9_curva_especificaciones (.pdf y .png)
# Tiempo: menos de un minuto.
# =============================================================================

library(tidyverse)
library(posterior)

dir.create("03_outputs/figuras/supmat", showWarnings = FALSE, recursive = TRUE)
dir.create("03_outputs/tablas/material_suplementario/s7_9_resumen_robustez", showWarnings = FALSE, recursive = TRUE)


# 1. FILAS DEL MODELO OFICIAL ---------------------------------------------------------------------
filas <- list()
for (tipo in c("f", "w")) {
  lazo <- ifelse(tipo == "f", "Lazos cercanos", "Conocidos")
  ob <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_barrier.rds"))
  oc <- readRDS(paste0("03_outputs/estimaciones/principales/ajuste_", tipo, "_completo.rds"))
  bd <- as.numeric(subset_draws(oc$draws, variable = "beta_dest"))
  bo <- as.numeric(subset_draws(oc$draws, variable = "beta_orig"))
  omega_b <- unclass(as_draws_matrix(subset_draws(ob$draws, variable = "omega")))
  omega_c <- unclass(as_draws_matrix(subset_draws(oc$draws, variable = "omega")))
  prop_m <- (colMeans(omega_b) - colMeans(omega_c)) / (colMeans(omega_b) - 1)
  prop_d <- rowMeans((omega_b - omega_c) / (omega_b - 1))
  filas[[tipo]] <- tibble(
    especificacion = "Modelo oficial (completo)", grupo = "Oficial",
    cantidad = c("β destino", "β origen", "β destino − β origen", "ω_prop promedio"),
    tipo = lazo,
    media = c(mean(bd), mean(bo), mean(bd - bo), mean(prop_m)),
    q025 = c(quantile(bd, 0.025), quantile(bo, 0.025), quantile(bd - bo, 0.025), quantile(prop_d, 0.025)),
    q975 = c(quantile(bd, 0.975), quantile(bo, 0.975), quantile(bd - bo, 0.975), quantile(prop_d, 0.975)))
}
oficial <- bind_rows(filas)


# 2. FILAS DE CADA ANÁLISIS DE SENSIBILIDAD ----------------------------------------------------------
# Cada script deja sus filas en resumen_robustez.csv, dentro de su carpeta de tablas.
carpetas <- c("s7_1_sin_imputados", "s7_3_influyentes", "s7_4_servicios",
              "s7_5_prior_omega", "s7_6_priors", "s7_7_similitud_saom")
sensibilidad <- list()
for (carpeta in carpetas) {
  sensibilidad[[carpeta]] <- read_csv(file.path("03_outputs/tablas/material_suplementario", carpeta, "resumen_robustez.csv"),
                                      show_col_types = FALSE)
}
resumen <- bind_rows(oficial, bind_rows(sensibilidad))
write_csv(resumen, "03_outputs/tablas/material_suplementario/s7_9_resumen_robustez/resumen_especificaciones.csv")


# 3. FIGURA S7.9: CANTIDADES CLAVE EN TODAS LAS ESPECIFICACIONES ---------------------------------------
# Cada fila es una especificación; la línea punteada marca el modelo oficial.
orden_grupos <- c("Oficial", "Muestra",
                  "Sensibilidad: exclusión de ocupaciones influyentes",
                  "Sensibilidad: exclusión de ocupaciones de servicio de uso cotidiano", "Priors", "Métrica")
especificaciones <- resumen %>% distinct(especificacion, grupo) %>%
  mutate(o = match(grupo, orden_grupos)) %>% arrange(o, especificacion) %>% pull(especificacion)
cantidades <- c("β destino", "β origen", "β destino − β origen", "ω_prop promedio")
d <- resumen %>%
  left_join(oficial %>% select(cantidad, tipo, referencia = media), by = c("cantidad", "tipo")) %>%
  mutate(especificacion = factor(especificacion, levels = rev(especificaciones)),
         cantidad = factor(cantidad, levels = cantidades),
         tipo = factor(tipo, levels = c("Lazos cercanos", "Conocidos")),
         es_oficial = grupo == "Oficial")
fig <- ggplot(d, aes(y = especificacion, colour = tipo)) +
  geom_vline(aes(xintercept = referencia), linetype = "dashed", linewidth = 0.3, colour = "grey30") +
  geom_segment(aes(x = q025, xend = q975, yend = especificacion), linewidth = 0.35) +
  geom_point(aes(x = media, shape = es_oficial), size = 1.1) +
  scale_colour_manual(values = c("Lazos cercanos" = "#9C2B1B", "Conocidos" = "#002B5B"), guide = "none") +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 15), guide = "none") +
  scale_x_continuous(breaks = scales::breaks_pretty(n = 3),
                     labels = function(x) gsub("^-", "\u2212", format(x, decimal.mark = ","))) +
  facet_grid(tipo ~ cantidad, scales = "free_x") +
  labs(x = NULL, y = NULL,
       caption = paste0("Fuente: SSCNPA (2025). Puntos: media posterior; barras: IC 95%; línea punteada: modelo oficial.\n",
                        "Las especificaciones que excluyen ocupaciones promedian ω_prop sobre las ocupaciones restantes.")) +
  theme_bw(base_size = 6, base_family = "serif") +
  theme(panel.grid.minor = element_blank(), panel.spacing.x = unit(0.6, "lines"),
        strip.background = element_rect(fill = "grey70", colour = NA), strip.text = element_text(colour = "white"),
        strip.text.y = element_text(angle = -90), plot.caption = element_text(hjust = 1, colour = "grey25"))
ggsave("03_outputs/figuras/supmat/S7_9_curva_especificaciones.pdf", fig, device = cairo_pdf, width = 15.9, height = 15, units = "cm")
ggsave("03_outputs/figuras/supmat/S7_9_curva_especificaciones.png", fig, width = 15.9, height = 15, units = "cm", dpi = 400, bg = "white")
