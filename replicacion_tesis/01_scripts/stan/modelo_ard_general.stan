// =============================================================================
// modelo_ard_general.stan
//
// Versión general del modelo de covariables para ARD que se usa en los análisis
// de sensibilidad (carpeta 01_scripts/sensibilidad). Con nb = 1, una omega por
// ocupación, prior_omega = 1 y dos distancias (destino y origen) es el mismo
// modelo de modelo_ard.stan: misma verosimilitud, mismos priors y misma
// reparametrización. Lo único que agrega son cuatro opciones que se fijan desde R:
//
//   nb          : 1 = binomial negativa (modelo de barrera y modelo de covariables);
//                 0 = Poisson (modelo de prevalencia de grupo de Baum 2025, que
//                 corresponde al "Null Model" de Zheng et al. 2006).
//   D[J]        : J matrices N x K de distancias, cada una con su propio beta.
//                 J = 2: distancia al destino y al origen (modelo oficial).
//                 J = 6: distancias separadas por estrato de estatus (de la
//                 ocupación o del origen del ego). J = 0: sin distancias.
//   grupo_om    : a qué grupo de sobredispersión pertenece cada ocupación.
//                 G_om = K: una omega por ocupación (oficial);
//                 G_om = 3: una omega por estrato de estatus ("omega agrupada").
//   prior_omega : 1 = omega - 1 ~ Gamma(2; 0,5) (oficial);
//                 2 = 1/omega ~ Uniforme(0, 1) (Zheng et al. 2006; DiPrete et al. 2011).
//   sd_pi, sd_sigma_alpha, sd_beta: desviaciones estándar de los priors de pi_k,
//                 sigma_alpha y beta (oficiales: 2, 2 y 1).
//
// La reparametrización es la de modelo_ard.stan (material suplementario, S2.3):
//   alpha_i = A + e_i, con las e_i que suman cero;
//   pi_k    = sd_pi * (pbar + p_k), con las p_k que suman cero;
//   gamma   = A + sd_pi * pbar (el intercepto común que identifican los datos).
// Se requiere CmdStan 2.36 o posterior y se compila con stanc --O1.
// =============================================================================

data {
  // Dimensiones
  int<lower=1> N;                      // número de egos
  int<lower=1> K;                      // número de ocupaciones
  int<lower=0> L_soc;                  // número de características del ego
  int<lower=0> L_zona;                 // número de variables de tamaño de comuna

  // Conteos: Y[k, i] = personas que el ego i conoce en la ocupación k
  array[K, N] int<lower=0> Y;

  // Covariables del ego (ya centradas o estandarizadas en R)
  matrix[N, L_soc]  X_soc;
  matrix[N, L_zona] X_zona;

  // Distancias (cada una dividida por 10 en R), una beta por matriz
  int<lower=0> J;
  array[J] matrix[N, K] D;

  // Offset: logaritmo del tamaño relativo de cada ocupación (CASEN 2024)
  vector[K] log_mk;

  // Opciones del modelo
  int<lower=0, upper=1> nb;                     // 1 binomial negativa, 0 Poisson
  int<lower=1> G_om;                            // número de grupos de sobredispersión
  array[K] int<lower=1, upper=G_om> grupo_om;   // grupo de cada ocupación
  int<lower=1, upper=2> prior_omega;            // 1 Gamma(2; 0,5); 2 Uniforme en 1/omega

  // Desviaciones estándar de los priors
  real<lower=0> sd_pi;
  real<lower=0> sd_sigma_alpha;
  real<lower=0> sd_beta;
}

transformed data {
  // Celdas ego-ocupación con conteo mayor que cero (como en modelo_ard.stan)
  int NZ = 0;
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
  real sd_abar = inv_sqrt(N);
  real sd_pbar = inv_sqrt(K);

  // Cuántos parámetros de sobredispersión hay según la opción elegida
  int n_om1 = (nb == 1 && prior_omega == 1) ? G_om : 0;   // se estiman como omega - 1
  int n_om2 = (nb == 1 && prior_omega == 2) ? G_om : 0;   // se estiman como 1 / omega
  int n_om  = (nb == 1) ? G_om : 0;
}

parameters {
  // Mismo orden que modelo_ard.stan en la parte común
  real gamma;                          // intercepto común
  real<lower=0> sigma_alpha;           // dispersión de la sociabilidad entre egos
  real m_off;                          // mu_alpha - media(alpha)
  sum_to_zero_vector[N] e_dev;         // alpha_i - media(alpha)
  real pbar;                           // promedio de pi_k / sd_pi
  sum_to_zero_vector[K] p_dev;         // pi_k / sd_pi - pbar
  vector<lower=0>[L_soc] tau_soc;
  matrix[L_soc, K] delta_soc_raw;
  real<lower=0> tau_zona;
  matrix[L_zona, K] delta_zona_raw;
  vector[J] beta;                      // un gradiente por matriz de distancia
  vector<lower=0>[n_om1] omega_m1_g;              // omega - 1 por grupo (prior_omega = 1)
  vector<lower=0, upper=1>[n_om2] inv_omega_g;    // 1 / omega por grupo (prior_omega = 2)
}

transformed parameters {
  real A = gamma - sd_pi * pbar;       // media de los alpha_i
  real mu_alpha = A + m_off;
  vector[K] pi_k = sd_pi * (pbar + p_dev);

  // omega - 1 de cada grupo, cualquiera sea la escala en que se estimó
  vector[n_om] om_grp;
  if (n_om > 0) {
    if (prior_omega == 1) om_grp = omega_m1_g;
    else om_grp = inv(inv_omega_g) - 1;
  }
}

model {
  // ---------------------------------------------------------------------------
  // Priors
  // ---------------------------------------------------------------------------
  mu_alpha    ~ normal(0, 5);
  sigma_alpha ~ normal(0, sd_sigma_alpha);
  m_off       ~ normal(0, sigma_alpha * sd_abar);   // estas tres líneas equivalen a
  e_dev       ~ normal(0, sigma_alpha);             // alpha_i ~ normal(mu_alpha, sigma_alpha)
  target += log(sigma_alpha);
  pbar        ~ normal(0, sd_pbar);                 // estas dos líneas equivalen a
  p_dev       ~ normal(0, 1);                       // pi_k ~ normal(0, sd_pi)
  tau_soc     ~ normal(0, 1);
  to_vector(delta_soc_raw) ~ std_normal();
  tau_zona    ~ normal(0, 1);
  to_vector(delta_zona_raw) ~ std_normal();
  beta        ~ normal(0, sd_beta);
  omega_m1_g  ~ gamma(2, 0.5);                      // solo existe si prior_omega = 1
  // inv_omega_g: uniforme entre 0 y 1 por sus límites (prior_omega = 2)

  // ---------------------------------------------------------------------------
  // Verosimilitud
  // ---------------------------------------------------------------------------
  {
    matrix[L_soc, K]  delta_soc  = diag_pre_multiply(tau_soc, delta_soc_raw);
    matrix[L_zona, K] delta_zona = tau_zona * delta_zona_raw;

    // lam_ik: covariables del ego y distancias
    matrix[N, K] lam = rep_matrix(0, N, K);
    if (L_soc > 0)  lam += X_soc * delta_soc;
    if (L_zona > 0) lam += X_zona * delta_zona;
    for (j in 1:J) lam += beta[j] * D[j];

    vector[N] a = gamma + e_dev;                    // parte del ego
    vector[K] c = log_mk + sd_pi * p_dev;           // parte de la ocupación
    row_vector[K] sum_mu = (exp(a)' * exp(lam)) .* exp(c)';   // suma de mu_ik sobre egos
    vector[NZ] eta_nz = to_vector(lam)[nz_lin] + a[nz_i] + c[nz_k];

    if (nb == 1) {
      // Binomial negativa (misma forma compacta que modelo_ard.stan)
      vector[K] th;
      for (k in 1:K) th[k] = om_grp[grupo_om[k]];
      vector[K] log1p_th = log1p(th);
      vector[NZ] phi_nz = exp(eta_nz) ./ th[nz_k];
      target += sum(lgamma(nz_y + phi_nz) - lgamma(phi_nz))
                - dot_product(sum_mu', log1p_th ./ th)
                + dot_product(S_k, log(th) - log1p_th);
    } else {
      // Poisson: suma de y * log(mu) menos suma de mu (sin la constante lgamma(y + 1))
      target += dot_product(nz_y, eta_nz) - sum(sum_mu);
    }
  }
}

generated quantities {
  vector[K] omega = rep_vector(1, K);
  if (n_om > 0) for (k in 1:K) omega[k] = 1 + om_grp[grupo_om[k]];
  matrix[L_soc, K]  delta_soc  = diag_pre_multiply(tau_soc, delta_soc_raw);
  matrix[L_zona, K] delta_zona = tau_zona * delta_zona_raw;
  vector[N] alpha = A + e_dev;

  // Renormalización de Baum (2025), en cada draw
  real C_norm = log(sum(exp(log_mk + pi_k)) / sum(exp(log_mk)));
  real mu_alpha_norm = mu_alpha + C_norm;
  vector[K] pi_k_norm = pi_k - C_norm;

  // Prevalencia marginal de cada ocupación en los lazos (Baum 2025, sección 5.4)
  vector[K] b_marg;
  {
    matrix[N, K] lam = rep_matrix(0, N, K);
    if (L_soc > 0)  lam += X_soc * delta_soc;
    if (L_zona > 0) lam += X_zona * delta_zona;
    for (j in 1:J) lam += beta[j] * D[j];
    vector[N] d = exp(alpha);
    for (k in 1:K) {
      b_marg[k] = exp(log_mk[k] + pi_k_norm[k]) * dot_product(d, exp(col(lam, k))) / sum(d);
    }
  }
}
