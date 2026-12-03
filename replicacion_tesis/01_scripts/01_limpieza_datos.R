# =============================================================================
# 01_limpieza_datos.R
#
# Construye los datos que usan todos los modelos de la tesis:
#   1. Tamaño de cada ocupación en la población (CASEN 2024, Región Metropolitana),
#      que entra en los modelos como offset log(m_k).
#   2. Conteos del generador de posiciones: lazos cercanos (f) y conocidos (w).
#   3. ISEI de destino (ego) y de origen (sostenedor del hogar a los 15 años).
#   4. Covariables del ego: escolaridad, sexo, edad, hijos, pareja y tamaño de
#      la comuna (población del Censo 2024).
#   5. Muestra analítica (N = 1.121 egos).
#   6. Matrices que reciben los modelos y archivo final datos_modelo.rds.
#
# Insumos (carpeta 00_inputs):
#   data_fondecyt.sav               Encuesta SSCNPA (2025)
#   ocupaciones_rm_casen2024.csv    Ocupados de la RM por código CIUO-08 a 4 dígitos (CASEN 2024)
#   ocupaciones_genpos.xlsx         Correspondencia entre las 27 ocupaciones del generador
#                                   de posiciones y los códigos CIUO-08
#   casen_2024.RData                (opcional) Microdato de la CASEN 2024. No se incluye en
#                                   la carpeta por su tamaño; solo se necesita para rehacer
#                                   ocupaciones_rm_casen2024.csv (sección 1.1).
#
# Salidas (carpeta 03_outputs/datos):
#   datos_modelo.rds                Lista con la muestra y las matrices de los modelos
#   tabla_mk_usada.csv              N_k, m_k y log(m_k) de cada ocupación
#   flujo_muestral.csv              Casos en cada paso de la construcción de la muestra
#   fuente_destino.csv              De dónde proviene el ISEI de destino de cada ego
#   cor_covariables.csv             Correlaciones entre las covariables del ego
#
# Todos los scripts suponen que el directorio de trabajo es la carpeta
# replicacion_tesis (por ejemplo, abriendo replicacion_tesis.Rproj en RStudio).
# Tiempo de ejecución: menos de un minuto.
# =============================================================================

library(tidyverse)
library(haven)
library(readxl)
library(DIGCLASS)    # conversión de códigos ISCO-08 a puntajes ISEI-08

dir.create("03_outputs/datos", showWarnings = FALSE, recursive = TRUE)


# 1. TAMAÑO DE LAS OCUPACIONES EN LA POBLACIÓN (CASEN 2024) ---------------------

# 1.1 Ocupados de la Región Metropolitana por ocupación (opcional).
# Esta sección rehace ocupaciones_rm_casen2024.csv desde el microdato de la
# CASEN 2024 (objeto casen_2024 dentro de casen_2024.RData). Se seleccionan las
# personas ocupadas (activ == 1) de la Región Metropolitana (region == 13) y se
# suma el factor de expansión regional (expr) por código de oficio CIUO-08 a
# cuatro dígitos (oficio4_08). Si el microdato no está en 00_inputs, se usa el
# archivo .csv ya construido.
if (file.exists("00_inputs/casen_2024.RData")) {
  load("00_inputs/casen_2024.RData")
  ocupados_rm <- casen_2024 %>%
    filter(as.numeric(region) == 13, as.numeric(activ) == 1) %>%
    mutate(oficio_codigo = as.integer(oficio4_08),
           oficio_descriptor = as.character(as_factor(oficio4_08)))
  tabla_casen <- ocupados_rm %>%
    count(oficio_codigo, oficio_descriptor, wt = expr, name = "personas_expandidas") %>%
    mutate(porcentaje = 100 * personas_expandidas / sum(personas_expandidas)) %>%
    arrange(desc(personas_expandidas))
  write_csv(tabla_casen, "00_inputs/ocupaciones_rm_casen2024.csv")
  rm(casen_2024, ocupados_rm, tabla_casen)
}

casen_rm <- read_csv("00_inputs/ocupaciones_rm_casen2024.csv", show_col_types = FALSE) %>%
  mutate(oficio_codigo = as.character(oficio_codigo))

# Total de ocupados de la Región Metropolitana: denominador de m_k
T_total <- sum(casen_rm$personas_expandidas)

# 1.2 Las 27 ocupaciones del generador de posiciones.
# Orden de las preguntas Q0101 a Q0127 (y Q0201 a Q0227), etiqueta y puntaje ISEI-08.
ocupaciones <- tibble(
  k = 1:27,
  ocupacion = c("gerente", "profesc", "mecanico", "vendedor", "ing", "cajero", "altofungob",
                "guardia", "profeuniv", "trabajagric", "comerciante", "delivery", "camionero",
                "medico", "secret", "enfermer", "chef", "vendeambu", "electr", "abogad",
                "obrero", "auxiliar", "arquitecto", "edparvulo", "policia", "trabsocial", "contador"),
  label = c("Gerentes/as grandes empresas", "Profesores/as ed. media/básica",
            "Mecánicos/as de autos", "Vendedores/as de tiendas",
            "Ingenieros/as civiles/industriales", "Cajeros/as de supermercado",
            "Altos funcionarios de gobierno", "Guardias de seguridad",
            "Profesores/as universitarios", "Trabajadores/as agrícolas",
            "Comerciantes/dueños de locales", "Repartidores/as (delivery)",
            "Conductores de camiones", "Médicos/as", "Secretarios/as",
            "Enfermeros/as / TENS", "Cocineros/as", "Vendedores/as ambulantes",
            "Electricistas", "Abogados/as", "Obreros/as construcción/fábricas",
            "Auxiliares/aseadores de oficina", "Arquitectos/as",
            "Educadores/as de párvulos", "Carabineros/as y policías",
            "Trabajadores/as sociales", "Contadores/as"),
  ISEI_j = c(70, 63, 39, 31, 72, 31, 70, 27, 76, 16, 45, 30, 36, 89,
             42, 48, 27, 26, 43, 85, 24, 16, 71, 47, 53, 59, 47),
  var_q = sprintf("Q01%02d", 1:27)
)

# 1.3 Correspondencia de cada ocupación con códigos CIUO-08 (planilla del generador).
crosswalk <- read_excel("00_inputs/ocupaciones_genpos.xlsx", sheet = 1)
colnames(crosswalk) <- c("var_q", "ocupacion_pg", "isei_minor", "isei_unit", "isei_final",
                         "isco_minor", "isco_unit", "isco_final", "status_3")
crosswalk <- crosswalk %>% mutate(var_q = str_trim(var_q))

# 1.4 N_k: ocupados de la RM en cada ocupación del generador.
# Para cada ocupación se suman los ocupados de sus códigos CIUO-08 a cuatro
# dígitos. Si un código no aparece en la CASEN, se usan todos los códigos de la
# CASEN que comparten sus primeros tres dígitos (el grupo menor de la CIUO-08).
crosswalk$N_k <- NA_real_
for (j in 1:nrow(crosswalk)) {
  codigos <- unique(str_split(as.character(crosswalk$isco_unit[j]), ",\\s*")[[1]])
  codigos_casen <- character(0)
  for (cod in codigos) {
    if (cod %in% casen_rm$oficio_codigo) {
      codigos_casen <- c(codigos_casen, cod)
    } else {
      codigos_casen <- c(codigos_casen, casen_rm$oficio_codigo[substr(casen_rm$oficio_codigo, 1, 3) == substr(cod, 1, 3)])
    }
  }
  crosswalk$N_k[j] <- sum(casen_rm$personas_expandidas[casen_rm$oficio_codigo %in% unique(codigos_casen)])
}

# 1.5 m_k = N_k / T: proporción de los ocupados de la RM que trabaja en la ocupación.
tabla_mk <- ocupaciones %>%
  left_join(crosswalk %>% select(var_q, isco_unit, isco_final, N_k), by = "var_q") %>%
  mutate(m_k = N_k / T_total, log_mk = log(m_k)) %>%
  arrange(k)

stopifnot(nrow(tabla_mk) == 27, all(tabla_mk$N_k > 0))

write_csv(tabla_mk %>% select(k, ocupacion, label, ISEI_j, N_k, m_k, log_mk),
          "03_outputs/datos/tabla_mk_usada.csv")


# 2. CONTEOS DEL GENERADOR DE POSICIONES -------------------------------------------

datos <- read_sav("00_inputs/data_fondecyt.sav")

# Q0101-Q0127: cuántas personas conoce el ego en cada ocupación (contactos totales).
# Q0201-Q0227: cuántas de ellas son familiares o amigos cercanos.
conteos <- datos %>% select(ID, sprintf("Q01%02d", 1:27), sprintf("Q02%02d", 1:27))
nombres_total  <- paste0("total_", ocupaciones$ocupacion)
nombres_f      <- paste0("f_", ocupaciones$ocupacion)
nombres_w      <- paste0("w_", ocupaciones$ocupacion)
colnames(conteos) <- c("ID", nombres_total, nombres_f)

for (j in 1:27) {
  total <- as.numeric(conteos[[nombres_total[j]]])
  f     <- as.numeric(conteos[[nombres_f[j]]])

  # Contactos totales: valores sobre 30 se truncan en 30; valores negativos son perdidos.
  total <- ifelse(total > 30, 30, total)
  total <- ifelse(total < 0, NA, total)

  # Lazos cercanos: sin respuesta = 0 (no tiene cercanos en la ocupación); se trunca en 30.
  f <- ifelse(is.na(f), 0, f)
  f <- ifelse(f > 30, 30, f)
  f <- ifelse(f < 0, NA, f)

  # Conocidos (w) = contactos totales menos lazos cercanos (nunca menor que cero).
  w <- pmax(0, ifelse(is.na(total), 0, total) - ifelse(is.na(f), 0, f))

  conteos[[nombres_f[j]]] <- f
  conteos[[nombres_w[j]]] <- w
}
conteos <- conteos %>% select(ID, all_of(nombres_f), all_of(nombres_w))


# 3. ISEI DE DESTINO Y DE ORIGEN ------------------------------------------------------

#   Q4501: ocupación actual del ego (ISCO-08)
#   Q4402: última ocupación del ego, si no trabaja
#   Q5103: ocupación del sostenedor del hogar
#   Q5201: última ocupación del sostenedor, si no trabaja (texto abierto)
#   Q6403: ocupación del sostenedor del hogar cuando el ego tenía 15 años (origen)
posicion <- datos %>%
  transmute(ID,
            isco_ego          = as.character(Q4501),
            isco_ego_ultima   = as.character(Q4402),
            isco_sost         = as.character(Q5103),
            texto_sost_ultima = Q5201,
            isco_sost_15      = as.character(Q6403))

# Codificación manual (ISCO-08) de las respuestas abiertas de Q5201.
posicion <- posicion %>%
  mutate(isco_sost_ultima = case_when(
    texto_sost_ultima == ""                                                     ~ NA_character_,
    texto_sost_ultima %in% c("guardia seguridad", "guardia", "seguridad")       ~ "5414",
    texto_sost_ultima %in% c("enpreada doméstica", "empleada doméstica",
                             "nana", "asesora zel hogar", "aseo en casas")      ~ "9111",
    texto_sost_ultima %in% c("aseo en la municipalidad", "auxiliar")            ~ "9112",
    texto_sost_ultima %in% c("Obrero", "operario", "Opersrio")                  ~ "9329",
    texto_sost_ultima == "supervisor empresa plásticos"                         ~ "3122",
    texto_sost_ultima == "adm"                                                  ~ NA_character_,
    texto_sost_ultima == "chofer Transantiago"                                  ~ "8331",
    texto_sost_ultima %in% c("chofer en empresa de yerno", "conductor uber")    ~ "8322",
    texto_sost_ultima == "trabajo en mi taller de mecánico"                     ~ "7231",
    texto_sost_ultima %in% c("vendedor", "Ventas")                              ~ "5223",
    texto_sost_ultima == "trabajo en un banco"                                  ~ NA_character_,
    texto_sost_ultima %in% c("funciinario fuerzas armadas", "FFAA")             ~ "0310",
    texto_sost_ultima == "enfierrador"                                          ~ "7214",
    texto_sost_ultima == "construcción"                                         ~ "9313",
    texto_sost_ultima == "maestro albañil"                                      ~ "7112",
    texto_sost_ultima == "Funcionario público"                                  ~ NA_character_,
    texto_sost_ultima == "dueña de casa"                                        ~ NA_character_,
    texto_sost_ultima == "en una panaderia"                                     ~ "7512",
    texto_sost_ultima == "eléctrico"                                            ~ "7411",
    texto_sost_ultima == "Jardín"                                               ~ NA_character_,
    texto_sost_ultima == "farmacia"                                             ~ "3213",
    texto_sost_ultima == "colera de la feria"                                   ~ "9520",
    texto_sost_ultima == "carabinero"                                           ~ "5412",
    texto_sost_ultima == "camaras de refrigeración, independiente"              ~ "7127",
    texto_sost_ultima == "aux en internado"                                     ~ "5312",
    texto_sost_ultima == "enfermera"                                            ~ "3221",
    texto_sost_ultima == "publicista"                                           ~ "2431",
    texto_sost_ultima == "asesora"                                              ~ NA_character_,
    texto_sost_ultima == "peofesor.basico"                                      ~ "2341",
    texto_sost_ultima == "Independiente, estacionamiento"                       ~ "9629",
    texto_sost_ultima == "abogado"                                              ~ "2611",
    texto_sost_ultima == "ingeniero en computación"                             ~ "2512",
    texto_sost_ultima == "Operador empresa metalúrgica"                         ~ "8121",
    texto_sost_ultima == "Independiente, comerciante"                           ~ "5221",
    texto_sost_ultima == "caja"                                                 ~ "5230",
    TRUE ~ NA_character_
  ))

# Conversión a ISEI-08.
posicion <- posicion %>%
  mutate(isei_ego          = as.numeric(isco08_to_isei(isco_ego, to_factor = FALSE)),
         isei_ego_ultima   = as.numeric(isco08_to_isei(isco_ego_ultima, to_factor = FALSE)),
         isei_sost         = as.numeric(isco08_to_isei(isco_sost, to_factor = FALSE)),
         isei_sost_ultima  = as.numeric(isco08_to_isei(isco_sost_ultima, to_factor = FALSE)),
         ISEI_sos_15       = as.numeric(isco08_to_isei(isco_sost_15, to_factor = FALSE)))

# ISEI de destino: ocupación del ego; si no tiene, su última ocupación; si no
# tiene ninguna, la ocupación (o la última ocupación) del sostenedor del hogar.
# Se registra de cuál de las cuatro fuentes proviene (se usa en la sensibilidad
# que excluye a los egos con destino asignado desde el sostenedor).
posicion <- posicion %>%
  mutate(ISEI = coalesce(isei_ego, isei_ego_ultima, isei_sost, isei_sost_ultima),
         fuente_destino = case_when(
           !is.na(isei_ego)         ~ "ego_ocupado",
           !is.na(isei_ego_ultima)  ~ "ego_ultima_ocupacion",
           !is.na(isei_sost)        ~ "sostenedor_ocupado",
           !is.na(isei_sost_ultima) ~ "sostenedor_desocupado",
           TRUE ~ NA_character_),
         imputado = as.numeric(fuente_destino %in% c("sostenedor_ocupado", "sostenedor_desocupado"))) %>%
  select(ID, ISEI, ISEI_sos_15, fuente_destino, imputado)


# 4. COVARIABLES DEL EGO --------------------------------------------------------------

# 4.1 Población censada de cada comuna de la Región Metropolitana (Censo 2024, INE).
pob_comuna <- tribble(
  ~comuna, ~poblacion,
  "Puente Alto", 568086,      "Maipú", 503635,           "Santiago", 438856,
  "La Florida", 374836,       "San Bernardo", 306371,    "Las Condes", 296134,
  "Ñuñoa", 241467,            "Peñalolén", 236478,       "Pudahuel", 227820,
  "Quilicura", 205624,        "Estación Central", 181049, "La Pintana", 175421,
  "Colina", 173293,           "El Bosque", 155257,       "Recoleta", 154615,
  "San Miguel", 150829,       "Lampa", 145160,           "Providencia", 143974,
  "Renca", 143622,            "Melipilla", 136325,       "Quinta Normal", 129351,
  "Cerro Navia", 127250,      "Macul", 123800,           "Conchalí", 121587,
  "Buin", 116969,             "Independencia", 116943,   "Lo Barnechea", 112620,
  "La Granja", 112022,        "La Cisterna", 103157,     "Huechuraba", 101808,
  "Pedro Aguirre Cerda", 96062, "San Joaquín", 95602,    "Peñaflor", 94402,
  "Lo Prado", 91290,          "La Reina", 89870,         "Lo Espejo", 87295,
  "Vitacura", 86420,          "Cerrillos", 85041,        "Padre Hurtado", 81243,
  "Paine", 78828,             "Talagante", 76429,        "San Ramón", 76002,
  "Isla de Maipo", 39274,     "El Monte", 37497,         "Curacaví", 35165,
  "Pirque", 29060,            "Calera de Tango", 25491,  "Tiltil", 19742,
  "San José de Maipo", 17441, "María Pinto", 15352,      "San Pedro", 11108,
  "Alhué", 7768
)
# Las comunas se cruzan por nombre, en mayúsculas y sin tildes.
pob_comuna$comuna_cruce <- toupper(stringi::stri_trans_general(pob_comuna$comuna, "Latin-ASCII"))

# 4.2 Variables del ego.
#   Q40 nivel educacional -> años de escolaridad
#   Q68 sexo (1 hombre, 2 mujer); Q70 edad
#   Q71 estado civil -> pareja = 1 si casado o conviviente (1-3), 0 si soltero,
#       viudo, anulado, divorciado o separado (4-8); "otro" (9) queda perdido
#   Q72 número de hijos -> tiene_hijos = 1 si tiene al menos uno
covariables <- datos %>%
  transmute(ID,
            nivel_edu = as.numeric(Q40),
            sexo = as.numeric(Q68),
            edad = as.numeric(Q70),
            estado_civil = as.numeric(Q71),
            n_hijos = as.numeric(Q72),
            comuna = as.character(as_factor(Comuna))) %>%
  mutate(esc_enc = case_when(nivel_edu == 1 ~ 0,  nivel_edu == 2 ~ 4,
                             nivel_edu == 3 ~ 8,  nivel_edu == 4 ~ 10,
                             nivel_edu == 5 ~ 12, nivel_edu == 6 ~ 13,
                             nivel_edu == 7 ~ 14, nivel_edu == 8 ~ 14,
                             nivel_edu == 9 ~ 17, nivel_edu == 10 ~ 19,
                             TRUE ~ NA_real_),
         mujer = case_when(sexo == 2 ~ 1, sexo == 1 ~ 0, TRUE ~ NA_real_),
         pareja = case_when(estado_civil %in% 1:3 ~ 1, estado_civil %in% 4:8 ~ 0, TRUE ~ NA_real_),
         tiene_hijos = ifelse(is.na(n_hijos), NA, as.numeric(n_hijos >= 1)),
         comuna_cruce = toupper(stringi::stri_trans_general(trimws(comuna), "Latin-ASCII"))) %>%
  left_join(pob_comuna %>% select(comuna_cruce, poblacion), by = "comuna_cruce") %>%
  mutate(tamano_comuna = case_when(poblacion > 200000 ~ "grande",
                                   poblacion >= 100000 ~ "mediana",
                                   !is.na(poblacion) ~ "pequena"),
         tamano_comuna = factor(tamano_comuna, levels = c("grande", "mediana", "pequena")))

# Todas las comunas de la base deben tener población asignada.
stopifnot(all(!is.na(covariables$poblacion)))


# 5. MUESTRA ANALÍTICA ----------------------------------------------------------------

# 5.1 Egos con ISEI de destino y de origen, escolaridad, sexo y edad.
base_0 <- posicion %>%
  left_join(covariables %>% select(ID, esc_enc, mujer, edad), by = "ID") %>%
  drop_na(ISEI, ISEI_sos_15, esc_enc, mujer, edad) %>%
  inner_join(conteos, by = "ID")

# 5.2 Además, con pareja, hijos y comuna.
base_modelo <- base_0 %>%
  left_join(covariables %>% select(ID, pareja, tiene_hijos, tamano_comuna), by = "ID") %>%
  filter(!is.na(pareja), !is.na(tiene_hijos), !is.na(tamano_comuna))

flujo_muestral <- tibble(
  paso = c("Encuestados en la base",
           "Con ISEI de destino y de origen, escolaridad, sexo, edad y conteos",
           "Con pareja, hijos y comuna (muestra analítica)"),
  n = c(nrow(datos), nrow(base_0), nrow(base_modelo)))
write_csv(flujo_muestral, "03_outputs/datos/flujo_muestral.csv")
print(flujo_muestral)

fuente_destino <- base_modelo %>% count(fuente_destino) %>% mutate(pct = 100 * n / sum(n))
write_csv(fuente_destino, "03_outputs/datos/fuente_destino.csv")

N <- nrow(base_modelo)    # 1.121 egos
K <- 27


# 6. MATRICES PARA LOS MODELOS ------------------------------------------------------------

# 6.1 Conteos: matrices N x K de lazos cercanos (f) y conocidos (w).
Y_f <- as.matrix(base_modelo[, nombres_f]); storage.mode(Y_f) <- "integer"
Y_w <- as.matrix(base_modelo[, nombres_w]); storage.mode(Y_w) <- "integer"
stopifnot(!anyNA(Y_f), !anyNA(Y_w))

# 6.2 Características del ego. Las continuas se estandarizan (media 0, DE 1); las
# binarias se centran en su media, de modo que su coeficiente sigue siendo el
# logaritmo de la razón de tasas de pasar de 0 a 1.

X_soc <- cbind(
  Escolaridad = as.numeric(scale(base_modelo$esc_enc)),
  Mujer       = base_modelo$mujer - mean(base_modelo$mujer),
  Edad        = as.numeric(scale(base_modelo$edad)),
  Tiene_hijos = base_modelo$tiene_hijos - mean(base_modelo$tiene_hijos),
  Pareja      = base_modelo$pareja - mean(base_modelo$pareja)
)

# 6.3 Tamaño de la comuna: indicadores de comuna mediana y pequeña (referencia:
# comuna grande, más de 200.000 habitantes), centrados en su media.
X_zona <- cbind(Mediana = as.numeric(base_modelo$tamano_comuna == "mediana"),
                Pequena = as.numeric(base_modelo$tamano_comuna == "pequena"))
X_zona <- sweep(X_zona, 2, colMeans(X_zona))

cor_covariables <- cor(cbind(X_soc, X_zona))
write_csv(as_tibble(cor_covariables, rownames = "variable"), "03_outputs/datos/cor_covariables.csv")

# 6.4 Distancias de estatus en puntos ISEI (matrices N x K):
#   Dabs_dest[i, k] = |ISEI de la ocupación k - ISEI de destino del ego i|
#   Dabs_orig[i, k] = |ISEI de la ocupación k - ISEI de origen del ego i|
# En los modelos se dividen por 10, de modo que beta es el cambio en la log-tasa
# de contacto por cada 10 puntos ISEI de distancia.
Dabs_dest <- abs(outer(base_modelo$ISEI, ocupaciones$ISEI_j, "-"))
Dabs_orig <- abs(outer(base_modelo$ISEI_sos_15, ocupaciones$ISEI_j, "-"))

# 6.5 Estratos de estatus de las ocupaciones (se usan en tablas y sensibilidad):
#   estrato  : corte del texto principal, alto (ISEI >= 66, 7 ocupaciones),
#              medio (41-65, 9) y bajo (<= 40, 11)
#   tercil   : terciles por rango de ISEI (9 / 9 / 9)
tabla_mk <- tabla_mk %>%
  mutate(estrato = case_when(ISEI_j >= 66 ~ "Alto", ISEI_j >= 41 ~ "Medio", TRUE ~ "Bajo"),
         estrato = factor(estrato, levels = c("Alto", "Medio", "Bajo")),
         tercil = c("Alto", "Medio", "Bajo")[ceiling(rank(-ISEI_j, ties.method = "first") / 9)],
         tercil = factor(tercil, levels = c("Alto", "Medio", "Bajo")))

# 6.6 Archivo final.
datos_modelo <- list(
  base_modelo = base_modelo,     # una fila por ego: posición, covariables y conteos
  ocupaciones = tabla_mk,        # una fila por ocupación: ISEI, N_k, m_k, log_mk, estratos
  T_total = T_total,
  N = N, K = K,
  Y_f = Y_f, Y_w = Y_w,
  X_soc = X_soc, X_zona = X_zona,
  Dabs_dest = Dabs_dest, Dabs_orig = Dabs_orig
)
saveRDS(datos_modelo, "03_outputs/datos/datos_modelo.rds")
