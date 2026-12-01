// Experimental B scalar mixed-measure proof model, not a production fit.
// CP burst-arrival frequency is law-specific; it is NOT native NB kappa.
// Groups are independent model blocks. Adjacent observations within one
// group share on/off and log pace. There is deliberately no multiblock
// convolution until allocation convergence/mass safety is established.
functions {
  real cp_log_add(real a, real b) {
    if (a == negative_infinity()) return b;
    if (b == negative_infinity()) return a;
    return log_sum_exp(a, b);
  }

  real cp_log_series(real log_z) {
    real z = exp(log_z);
    if (log_z <= log(64.0)) {
      real term = 1;
      real total = 1;
      for (m in 0:1000) {
        real ratio = z / ((m + 1.0) * (m + 2.0));
        real next_term = term * ratio;
        if (ratio < 1 && next_term / (1 - ratio) < 1e-13 * total)
          return log(total);
        term = next_term;
        total += term;
      }
      reject("CP small-z series did not converge");
    } else {
      // Sum z^n/(n! (n-1)!) around its mode, then subtract log z.
      int mode = 1;
      int upper_mode = 100001;
      real center;
      real term = 1;
      real total = 1;
      if (z > 1e10) reject("CP density reference budget exceeded");
      while (upper_mode - mode > 1) {
        int mid = (mode + upper_mode) %/% 2;
        if (mid * (mid - 1.0) <= z) mode = mid;
        else upper_mode = mid;
      }
      center = mode * log_z - lgamma(mode + 1.0) - lgamma(mode * 1.0);
      if (mode > 1) {
        for (backstep in 0:(mode - 2)) {
          int n = mode - backstep;
          real ratio = n * (n - 1.0) / z;
          real next_term = term * ratio;
          if (ratio < 1 && next_term / (1 - ratio) < 1e-13 * total) break;
          term = next_term;
          total += term;
        }
      }
      term = 1;
      for (step in 0:100000) {
        real n = mode + step;
        real ratio = z / ((n + 1) * n);
        real next_term = term * ratio;
        if (ratio < 1 && next_term / (1 - ratio) < 1e-13 * total)
          return center + log(total) - log_z;
        term = next_term;
        total += term;
      }
      reject("CP mode-centered series did not converge");
    }
    return negative_infinity();
  }

  real cp_positive_log_density(real log_lambda, real log_beta, real y) {
    real lambda = exp(log_lambda);
    if (y == 0) return log_lambda + log_beta - lambda; // right density limit only
    return -lambda - exp(log_beta + log(y)) + log_lambda + log_beta
        + cp_log_series(log_lambda + log_beta + log(y));
  }

  real cp_strict_log_tail(real log_lambda, real log_beta, real y) {
    real lambda = exp(log_lambda);
    real x = y == 0 ? 0 : exp(log_beta + log(y));
    if (x == 0) return lambda == 0 ? log_lambda : log1m_exp(-lambda);
    {
      real log_poisson = -lambda + log_lambda;
      real log_m = -x;
      real log_q = -x;
      real previous = negative_infinity();
      real total = negative_infinity();
      for (n in 1:100000) {
        real term = log_poisson + log_q;
        real log_ratio = term - previous;
        total = cp_log_add(total, term);
        if (log_ratio < 0 && term + log_ratio - log1m_exp(log_ratio) - total < log(1e-13))
          return total;
        log_m += log(x) - log(n * 1.0);
        log_q = cp_log_add(log_q, log_m);
        log_poisson += log_lambda - log(n + 1.0);
        previous = term;
      }
    }
    reject("CP survival reference budget exceeded");
    return negative_infinity();
  }

  real cp_on_log_emission(real log_lambda, real log_beta, real amount, int censored) {
    if (censored) return amount == 0 ? 0 : cp_strict_log_tail(log_lambda, log_beta, amount);
    if (amount == 0) return -exp(log_lambda);
    return cp_positive_log_density(log_lambda, log_beta, amount);
  }
}
data {
  int<lower=1> G;
  int<lower=1> N;
  array[G] int<lower=1, upper=N> group_start;
  array[G] int<lower=1> group_len;
  vector<lower=0>[N] mass;
  vector<lower=0>[N] amount;
  array[N] int<lower=0, upper=1> censored;
  // Explicit CP-only centers/scales. No NB prior/hierarchy is imported.
  vector[3] cp_prior_center; // log mean-rate, log burst frequency, logit on
  vector<lower=0>[3] cp_prior_scale;
  real<lower=0> cp_pace_sd;
  int<lower=0, upper=1> likelihood_enabled;
}
transformed data {
  for (i in 1:N) if (mass[i] <= 0) reject("Scalar CP observations need positive exposure");
  if (cp_pace_sd <= 0 || min(cp_prior_scale) <= 0) reject("CP priors need positive scales");
}
parameters {
  real cp_log_mean_rate;
  real cp_log_burst_frequency;
  real cp_logit_on;
  vector[G] cp_log_pace;
}
transformed parameters {
  vector[G] cp_group_log_lik;
  for (g in 1:G) {
    real on_lp = 0;
    real off_lp = 0;
    real log_beta = cp_log_burst_frequency + log_inv_logit(cp_logit_on)
        - cp_log_mean_rate - cp_log_pace[g];
    for (i in group_start[g]:(group_start[g] + group_len[g] - 1)) {
      on_lp += cp_on_log_emission(cp_log_burst_frequency + log(mass[i]),
                                  log_beta, amount[i], censored[i]);
      if (amount[i] > 0) off_lp = negative_infinity();
    }
    cp_group_log_lik[g] = cp_log_add(log1m_inv_logit(cp_logit_on) + off_lp,
                                    log_inv_logit(cp_logit_on) + on_lp);
  }
}
model {
  cp_log_mean_rate ~ normal(cp_prior_center[1], cp_prior_scale[1]);
  cp_log_burst_frequency ~ normal(cp_prior_center[2], cp_prior_scale[2]);
  cp_logit_on ~ normal(cp_prior_center[3], cp_prior_scale[3]);
  cp_log_pace ~ normal(0, cp_pace_sd);
  if (likelihood_enabled) target += sum(cp_group_log_lik);
}
