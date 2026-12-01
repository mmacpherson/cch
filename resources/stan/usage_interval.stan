// Experimental R8 interval-count model; never used by the legacy weekly job.
// Conditional on continuous AR(1) log pace, exactly marginalize block on/off
// states and count allocations across observed intervals. A count >=K uses
// a survival/absorbing category, not the probability of count exactly K.
// The production ML implementation uses a finite pace grid; this continuous
// latent-state posterior does not claim identical marginal likelihoods.
functions {
  real log_add(real a, real b) {
    if (a == negative_infinity()) return b;
    if (b == negative_infinity()) return a;
    return log_sum_exp(a, b);
  }

  real nb_log_tail(int threshold, real log_mean, real shape) {
    real log_odds = log_mean - log(shape);
    if (threshold == 0) return 0;
    if (log_mean < -20 && log_odds < -20) {
      // Direct I_p(threshold, shape) series in log p remains finite even
      // when p itself underflows. Both p and the mean are tiny here, so
      // the series ratio is small; no parameter clamping is involved.
      real p = inv_logit(log_odds);
      real term = 1;
      real total = 1;
      for (n in 0:100) {
        term *= (threshold + shape + n) / (threshold + 1.0 + n) * p;
        total += term;
        if (term < 1e-14 * total) break;
      }
      return threshold * log_inv_logit(log_odds)
          + shape * log1m_inv_logit(log_odds)
          - log(threshold) - lbeta(threshold, shape) + log(total);
    }
    return beta_lcdf(inv_logit(log_odds) | threshold, shape);
  }

  // One quadrature branch, including the same-block on/off state carried
  // from earlier observations. Return unnormalized endpoint off/on weights.
  vector branch_filter(vector prior, int previous_block, int first_piece,
                       int last_piece, int count, int censored,
                       array[] int piece_block, array[] int hour_ptr,
                       array[] int hbin, vector live, vector prof,
                       vector log_pace, real log_c, real kappa, real pi_on) {
    matrix[2, count + 1] state = rep_matrix(negative_infinity(), 2, count + 1);
    int last_block = previous_block;
    state[, 1] = prior;
    for (p in first_piece:last_piece) {
      int b = piece_block[p];
      real mass = 0;
      matrix[2, count + 1] next = rep_matrix(negative_infinity(), 2, count + 1);
      if (b != last_block) {
        for (y in 1:(count + 1)) {
          real total = log_add(state[1, y], state[2, y]);
          state[1, y] = total + log1m(pi_on);
          state[2, y] = total + log(pi_on);
        }
      }
      for (h in hour_ptr[p]:(hour_ptr[p + 1] - 1))
        mass += live[h] * prof[hbin[h]];
      if (mass > 0) {
        real shape = kappa * mass;
        real log_mean_count = log_c - log(pi_on) + log_pace[b] + log(mass);
        vector[count + 1] log_pmf;
        vector[count + 1] log_tail;
        for (k in 0:count)
          log_pmf[k + 1] = neg_binomial_2_log_lpmf(k | log_mean_count, shape);
        log_tail = rep_vector(0, count + 1);
        if (censored && count > 0) {
          // P(Y >= K) = I_p(K, shape). Direct lower beta tail avoids
          // log(1-CDF) cancellation for rare cap events (including K=100).
          log_tail[count + 1] = nb_log_tail(count, log_mean_count, shape);
          if (count > 1) {
            for (backstep in 1:(count - 1)) {
              int k = count - backstep;
              log_tail[k + 1] = log_add(log_tail[k + 2], log_pmf[k + 1]);
            }
          }
        }
        next[1, ] = state[1, ];
        for (y in 0:count) {
          if (censored && y == count) {
            next[2, y + 1] = state[2, count + 1]; // already absorbed
            if (count > 0) {
              for (k in 0:(count - 1))
                next[2, y + 1] = log_add(next[2, y + 1],
                    state[2, k + 1] + log_tail[count - k + 1]);
            }
          } else {
            for (k in 0:y)
              next[2, y + 1] = log_add(next[2, y + 1],
                  state[2, k + 1] + log_pmf[y - k + 1]);
          }
        }
        state = next;
      }
      last_block = b;
    }
    return state[, count + 1];
  }

  vector cell_filter(int first_observation, int n_observations,
                   array[] int observed_count, array[] int censored,
                   array[] int end_block, array[] int branch_ptr,
                   vector branch_weight, array[] int piece_ptr,
                   array[] int piece_block, array[] int hour_ptr,
                   array[] int hbin, vector live, vector prof,
                   vector log_pace, real log_c, real kappa, real pi_on) {
    vector[2] posterior = [log1m(pi_on), log(pi_on)]';
    int last_block = 0;
    real total_lp = 0;
    if (n_observations > 0) {
      for (i in first_observation:(first_observation + n_observations - 1)) {
        vector[2] mixture = rep_vector(negative_infinity(), 2);
        for (q in branch_ptr[i]:(branch_ptr[i + 1] - 1)) {
          vector[2] endpoint = branch_filter(posterior, last_block,
              piece_ptr[q], piece_ptr[q + 1] - 1, observed_count[i], censored[i],
              piece_block, hour_ptr, hbin, live, prof, log_pace, log_c, kappa, pi_on);
          for (z in 1:2)
            mixture[z] = log_add(mixture[z], log(branch_weight[q]) + endpoint[z]);
        }
        {
          real lp = log_add(mixture[1], mixture[2]);
          total_lp += lp;
          posterior = mixture - lp;
        }
        last_block = end_block[i];
      }
    }
    return [total_lp, posterior[1], posterior[2]]';
  }

  real cell_loglik(int first_observation, int n_observations,
                   array[] int observed_count, array[] int censored,
                   array[] int end_block, array[] int branch_ptr,
                   vector branch_weight, array[] int piece_ptr,
                   array[] int piece_block, array[] int hour_ptr,
                   array[] int hbin, vector live, vector prof,
                   vector log_pace, real log_c, real kappa, real pi_on) {
    vector[3] result = cell_filter(first_observation, n_observations,
        observed_count, censored, end_block, branch_ptr, branch_weight,
        piece_ptr, piece_block, hour_ptr, hbin, live, prof, log_pace,
        log_c, kappa, pi_on);
    return result[1];
  }
}
data {
  int<lower=1> C;
  int<lower=1> T;
  array[C] int<lower=1, upper=T> ctype;
  array[T] vector[5] x0; // log c, log kappa, logit pi, log s, log half-life
  int<lower=1> B;
  array[C] int<lower=1, upper=B> cell_block_start;
  array[C] int<lower=1> cell_block_len;
  array[B] int<lower=1> block_gap;
  int<lower=0> N;
  array[C] int<lower=1, upper=N + 1> cell_obs_start;
  array[C] int<lower=0> cell_obs_len;
  array[N] int<lower=0, upper=100> observed_count;
  array[N] int<lower=0, upper=1> censored;
  array[N] int<lower=1, upper=B> end_block;
  int<lower=0> Q;
  array[N + 1] int<lower=1, upper=Q + 1> branch_ptr;
  vector<lower=0>[Q] branch_weight;
  int<lower=0> P;
  array[Q + 1] int<lower=1, upper=P + 1> piece_ptr;
  array[P] int<lower=1, upper=B> piece_block;
  int<lower=0> H;
  array[P + 1] int<lower=1, upper=H + 1> hour_ptr;
  array[H] int<lower=1, upper=168> hbin;
  vector<lower=0>[H] live;
  int<lower=1> n_daily;
  vector[168] g_init;
  int<lower=0, upper=1> likelihood_enabled; // 0 only for tiny log_prob subtraction checks
}
transformed data {
  int K = 2 * n_daily;
  matrix[168, K] design;
  vector[K] beta_init;
  for (h in 1:168) {
    for (m in 1:n_daily) {
      design[h, 2 * m - 1] = cos(2 * pi() * m * (h - 1) / 24);
      design[h, 2 * m] = sin(2 * pi() * m * (h - 1) / 24);
    }
  }
  beta_init = mdivide_left_spd(crossprod(design), design' * (g_init - mean(g_init)));
}
parameters {
  vector[K] z_profile;
  array[T] vector[5] mu;
  array[T] vector<lower=0>[5] tau;
  array[C] vector[5] z_cell;
  vector[B] z_pace;
}
transformed parameters {
  vector[168] prof = 168 * softmax(design * (beta_init + 0.5 * z_profile));
  array[C] vector[5] theta;
  vector[B] log_pace;
  vector[C] interval_log_lik;
  for (c in 1:C) {
    int start = cell_block_start[c];
    int len = cell_block_len[c];
    theta[c] = x0[ctype[c]] + mu[ctype[c]] + tau[ctype[c]] .* z_cell[c];
    log_pace[start] = exp(theta[c][4]) * z_pace[start];
    if (len > 1) {
      for (b in (start + 1):(start + len - 1)) {
        real phi_gap = pow(0.5, block_gap[b] / exp(theta[c][5]));
        log_pace[b] = phi_gap * log_pace[b - 1]
            + exp(theta[c][4]) * sqrt(1 - square(phi_gap)) * z_pace[b];
      }
    }
    interval_log_lik[c] = cell_loglik(cell_obs_start[c], cell_obs_len[c],
        observed_count, censored, end_block, branch_ptr, branch_weight,
        piece_ptr, piece_block, hour_ptr, hbin, live, prof, log_pace,
        theta[c][1], exp(theta[c][2]), inv_logit(theta[c][3]));
  }
}
model {
  z_profile ~ std_normal();
  z_pace ~ std_normal();
  for (t in 1:T) {
    mu[t] ~ std_normal();
    tau[t] ~ lognormal(log(0.5), 0.5);
  }
  for (c in 1:C) z_cell[c] ~ std_normal();
  if (likelihood_enabled) target += sum(interval_log_lik);
}

generated quantities {
  // Conditional on this sampled continuous pace path. These are the
  // last EMITTED block's states: a reading at a block boundary still
  // needs exactly one AR1/on transition before future exposure.
  vector[C] last_log_pace;
  vector<lower=0, upper=1>[C] last_on_probability;
  array[C] int last_observed_block;
  for (c in 1:C) {
    vector[3] result = cell_filter(cell_obs_start[c], cell_obs_len[c],
        observed_count, censored, end_block, branch_ptr, branch_weight,
        piece_ptr, piece_block, hour_ptr, hbin, live, prof, log_pace,
        theta[c][1], exp(theta[c][2]), inv_logit(theta[c][3]));
    int last_observation = cell_obs_start[c] + cell_obs_len[c] - 1;
    last_observed_block[c] = end_block[last_observation];
    last_log_pace[c] = log_pace[last_observed_block[c]];
    last_on_probability[c] = exp(result[3]);
  }
}
