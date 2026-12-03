// =============================================================================
// modelo_ard.stan
//
// Modelo de covariables para datos de relaciones agregadas (ARD), en la versión
// de Baum (2025), con la especificación de la tesis (material suplementario,
// secciones S2.1 a S2.3). Es el modelo que se usa en los modelos principales
// (02_estimacion_modelos.R) y en la sensibilidad sin egos imputados.
//
// Para cada ego i (N egos) y cada ocupación k (K = 27) se observa
// y_ik, el número de personas que el ego conoce en la ocupación k (lazos
// cercanos o conocidos, en ajustes separados). Se supone:
//
//   y_ik ~ BinomialNegativa(media mu_ik, varianza omega_k * mu_ik)
//   log mu_ik = alpha_i + log m_k + pi_k
//               + sum_l delta_lk * X_li          (características del ego)
//               + sum_z delta_zk * Z_zi          (tamaño de la comuna)
//               + beta_dest * D_dest_ik + beta_orig * D_orig_ik
//
//   alpha_i : sociabilidad del ego (tamaño de su red, en log).
//   log m_k : tamaño relativo de la ocupación en la población (CASEN 2024); es
//             un dato (offset), no un parámetro.
//   pi_k    : desviación de la ocupación respecto de la mezcla proporcional.
//   delta   : efecto de cada característica del ego, propio de cada ocupación.
//   D_dest  : |ISEI_k - ISEI del ego| / 10 (distancia al destino).
//   D_orig  : |ISEI_k - ISEI del sostenedor a los 15 años| / 10 (distancia al origen).
//   beta    : cambio en la log-tasa de contacto por cada 10 puntos ISEI de distancia.
//   omega_k : sobredispersión de la ocupación (omega = 1: mezcla aleatoria).
//
// Priors (Tabla S2.1 del material suplementario):
//   alpha_i ~ N(mu_alpha, sigma_alpha), mu_alpha ~ N(0, 5), sigma_alpha ~ N+(0, 2)
//   pi_k ~ N(0, 2); delta_lk ~ N(0, tau_l), tau_l ~ N+(0, 1)
//   beta_dest, beta_orig ~ N(0, 1); omega_k - 1 ~ Gamma(2; 0,5)
//
// Forma de muestreo (sección S2.3). El modelo se escribe con una
// reparametrización que tiene exactamente la misma posterior, pero que el
// algoritmo recorre más rápido:
//   (1) alpha_i = A + e_i (las e_i suman cero) y pi_k = 2 (pbar + p_k) (las p_k
//       suman cero). La verosimilitud depende solo de gamma = A + 2 pbar, de e y
//       de p; así se elimina la dirección plana entre mu_alpha y los pi_k.
//   (2) La verosimilitud binomial negativa se escribe de forma compacta: las
//       funciones lgamma solo se evalúan en las celdas con conteo mayor que cero.
// Se requiere CmdStan 2.36 o posterior (por el tipo sum_to_zero_vector) y se
// compila con la opción stanc --O1.
//
// Los coeficientes beta_dest y beta_orig existen siempre. Cuando un modelo no
// incluye una de las distancias (incluir_dest = 0 o incluir_orig = 0), ese
// coeficiente no entra en la verosimilitud y se muestrea desde su prior.
// =============================================================================

data {
  // Dimensiones
  int<lower=1> N;                      // número de egos
  int<lower=1> K;                      // número de ocupaciones (27)
  int<lower=0> L_soc;                  // número de características del ego
  int<lower=0> L_zona;                 // número de variables de tamaño de comuna

  // Conteos: Y[k, i] = personas que el ego i conoce en la ocupación k
  array[K, N] int<lower=0> Y;

  // Covariables del ego (ya centradas o estandarizadas en R)
  matrix[N, L_soc]  X_soc;
  matrix[N, L_zona] X_zona;

  // Distancias de estatus, divididas por 10 en R
  matrix[N, K] Dabs_dest;              // |ISEI_k - ISEI de destino del ego| / 10
  matrix[N, K] Dabs_orig;              // |ISEI_k - ISEI de origen del ego|  / 10

  // Offset: logaritmo del tamaño relativo de cada ocupación (CASEN 2024)
  vector[K] log_mk;

  // Qué distancias entran en el modelo (1 = entra, 0 = no entra)
  int<lower=0, upper=1> incluir_dest;
  int<lower=0, upper=1> incluir_orig;

  // Desviaciones estándar de dos priors (en los modelos principales, 2 y 2)
  real<lower=0> sd_pi;
  real<lower=0> sd_sigma_alpha;
}

transformed data {
  // Se ubican las celdas ego-ocupación con conteo mayor que cero. Solo en ellas
  // se evalúan las funciones lgamma de la verosimilitud (paso 2 de arriba).
  int NZ = 0;                          // número de celdas con conteo > 0
  for (k in 1:K) for (i in 1:N) NZ += (Y[k, i] > 0);

  array[NZ] int nz_lin;                // posición de la celda en la matriz N x K
  array[NZ] int nz_i;                  // ego de la celda
  array[NZ] int nz_k;                  // ocupación de la celda
  vector[NZ] nz_y;                     // conteo de la celda
  vector[K] S_k = rep_vector(0, K);    // suma de los conteos de cada ocupación
  {
    int pos = 1;
    for (k in 1:K) {
      for (i in 1:N) {
        S_k[k] += Y[k, i];
        if (Y[k, i] > 0) {
          nz_lin[pos] = (k - 1) * N + i;
          nz_i[pos] = i;
          nz_k[pos] = k;
          nz_y[pos] = Y[k, i];
          pos += 1;
        }
      }
    }
  }

  // Desviaciones estándar de los promedios de alpha y de pi (paso 1 de arriba)
  real sd_abar = inv_sqrt(N);          // sd de [media(alpha) - mu_alpha], en unidades de sigma_alpha
  real sd_pbar = inv_sqrt(K);          // sd del promedio de los pi_k / sd_pi
}

parameters {
  real gamma;                          // intercepto común: media(alpha) + sd_pi * pbar
  real<lower=0> sigma_alpha;           // dispersión de la sociabilidad entre egos
  real m_off;                          // mu_alpha - media(alpha)
  sum_to_zero_vector[N] e_dev;         // alpha_i - media(alpha)
  real pbar;                           // promedio de pi_k / sd_pi
  sum_to_zero_vector[K] p_dev;         // pi_k / sd_pi - pbar
  vector<lower=0>[L_soc] tau_soc;      // dispersión de los efectos de cada característica
  matrix[L_soc, K] delta_soc_raw;      // efectos estandarizados (parametrización no centrada)
  real<lower=0> tau_zona;              // dispersión de los efectos del tamaño de comuna
  matrix[L_zona, K] delta_zona_raw;    // efectos estandarizados del tamaño de comuna
  real beta_dest;                      // gradiente de distancia al destino
  real beta_orig;                      // gradiente de distancia al origen
  vector<lower=0>[K] omega_m1;         // omega_k - 1
}

transformed parameters {
  real A = gamma - sd_pi * pbar;       // media de los alpha_i
  real mu_alpha = A + m_off;           // media poblacional de la sociabilidad
  vector[K] pi_k = sd_pi * (pbar + p_dev);
}

model {
  // ---------------------------------------------------------------------------
  // Priors. Cada línea con "~" agrega un término a la densidad posterior.
  // ---------------------------------------------------------------------------
  mu_alpha    ~ normal(0, 5);                       // tamaño medio de la red (log)
  sigma_alpha ~ normal(0, sd_sigma_alpha);          // sigma_alpha > 0 (media normal)
  m_off       ~ normal(0, sigma_alpha * sd_abar);   // estas tres líneas equivalen a
  e_dev       ~ normal(0, sigma_alpha);             // alpha_i ~ normal(mu_alpha, sigma_alpha);
  target += log(sigma_alpha);                       // e_dev tiene N - 1 grados de libertad
  pbar        ~ normal(0, sd_pbar);                 // estas dos líneas equivalen a
  p_dev       ~ normal(0, 1);                       // pi_k ~ normal(0, sd_pi)
  tau_soc     ~ normal(0, 1);                       // dispersión de los efectos del ego
  to_vector(delta_soc_raw) ~ std_normal();          // delta_lk = tau_l * delta_raw_lk
  tau_zona    ~ normal(0, 1);
  to_vector(delta_zona_raw) ~ std_normal();
  beta_dest   ~ normal(0, 1);                       // gradiente de distancia al destino
  beta_orig   ~ normal(0, 1);                       // gradiente de distancia al origen
  omega_m1    ~ gamma(2, 0.5);                      // omega_k - 1

  // ---------------------------------------------------------------------------
  // Verosimilitud binomial negativa con varianza omega_k * mu_ik.
  // Con theta_k = omega_k - 1 y phi_ik = mu_ik / theta_k, el logaritmo de la
  // probabilidad de cada celda es
  //   lgamma(y + phi) - lgamma(phi) - phi log(1 + theta) + y log(theta / (1 + theta))
  // (más una constante). Si y = 0, los dos lgamma se cancelan.
  // ---------------------------------------------------------------------------
  {
    // Efectos de las covariables del ego: delta = tau * delta_raw
    matrix[L_soc, K]  delta_soc  = diag_pre_multiply(tau_soc, delta_soc_raw);
    matrix[L_zona, K] delta_zona = tau_zona * delta_zona_raw;

    // lam_ik: parte del predictor lineal que depende del ego y de la ocupación
    matrix[N, K] lam = rep_matrix(0, N, K);
    if (L_soc > 0)  lam += X_soc * delta_soc;
    if (L_zona > 0) lam += X_zona * delta_zona;
    if (incluir_dest == 1) lam += beta_dest * Dabs_dest;
    if (incluir_orig == 1) lam += beta_orig * Dabs_orig;

    // log mu_ik = a_i + c_k + lam_ik
    vector[N] a = gamma + e_dev;                    // parte del ego
    vector[K] c = log_mk + sd_pi * p_dev;           // parte de la ocupación
    vector[K] log1p_th = log1p(omega_m1);           // log(1 + theta_k)

    // Suma de mu_ik sobre los egos, para cada ocupación
    row_vector[K] sum_mu = (exp(a)' * exp(lam)) .* exp(c)';

    // phi_ik en las celdas con conteo mayor que cero
    vector[NZ] phi_nz = exp(to_vector(lam)[nz_lin] + a[nz_i] + c[nz_k]) ./ omega_m1[nz_k];

    target += sum(lgamma(nz_y + phi_nz) - lgamma(phi_nz))
              - dot_product(sum_mu', log1p_th ./ omega_m1)
              + dot_product(S_k, log(omega_m1) - log1p_th);
  }
}

generated quantities {
  // Sobredispersión y efectos en su escala original
  vector[K] omega = 1 + omega_m1;
  matrix[L_soc, K]  delta_soc  = diag_pre_multiply(tau_soc, delta_soc_raw);
  matrix[L_zona, K] delta_zona = tau_zona * delta_zona_raw;
  vector[N] alpha = A + e_dev;

  // Renormalización de Baum (2025), en cada draw. Sumar una constante a todos
  // los alpha_i y restarla a todos los pi_k no cambia la verosimilitud; la
  // constante C_norm fija la escala de modo que sum_k m_k exp(pi_k_norm) = sum_k m_k.
  real C_norm = log(sum(exp(log_mk + pi_k)) / sum(exp(log_mk)));
  real mu_alpha_norm = mu_alpha + C_norm;
  vector[K] pi_k_norm = pi_k - C_norm;

  // Prevalencia marginal de cada ocupación en los lazos (Baum 2025, sección 5.4):
  // promedio, ponderado por el tamaño de la red de cada ego, de m_k exp(pi_k_norm + lam_ik).
  vector[K] b_marg;
  {
    matrix[N, K] lam = rep_matrix(0, N, K);
    if (L_soc > 0)  lam += X_soc * delta_soc;
    if (L_zona > 0) lam += X_zona * delta_zona;
    if (incluir_dest == 1) lam += beta_dest * Dabs_dest;
    if (incluir_orig == 1) lam += beta_orig * Dabs_orig;
    vector[N] d = exp(alpha);
    for (k in 1:K) {
      b_marg[k] = exp(log_mk[k] + pi_k_norm[k]) * dot_product(d, exp(col(lam, k))) / sum(d);
    }
  }
}
