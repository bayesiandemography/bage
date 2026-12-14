// Model in dev/hyper-grid/check-forecast-rw2.R, written independently
// of bage, with a non-centred second-order random walk:
//   tau ~ half-normal(0, s);
//   effect[1] ~ N(0, sd_init);  effect[2] ~ N(effect[1], sd_slope);
//   effect[t] ~ N(2 effect[t-1] - effect[t-2], tau), t >= 3;
//   intercept ~ N(0, sd_intercept);  disp ~ exponential(1 / mean_disp);
//   deaths[t] ~ NB(mean = popn[t] * exp(intercept + effect[t]), size = 1 / disp).
// Generated quantities: log expected rates for n_forecast further periods.
data {
  int<lower=3> n;
  int<lower=1> n_forecast;
  array[n] int<lower=0> deaths;
  vector<lower=0>[n] popn;
  real<lower=0> s;
  real<lower=0> sd_init;
  real<lower=0> sd_slope;
  real<lower=0> sd_intercept;
  real<lower=0> mean_disp;
}
parameters {
  real<lower=0> tau;
  vector[n] z;
  real intercept;
  real<lower=0> disp;
}
transformed parameters {
  vector[n] effect;
  effect[1] = sd_init * z[1];
  effect[2] = effect[1] + sd_slope * z[2];
  for (t in 3:n)
    effect[t] = 2 * effect[t - 1] - effect[t - 2] + tau * z[t];
}
model {
  tau ~ normal(0, s);
  z ~ std_normal();
  intercept ~ normal(0, sd_intercept);
  disp ~ exponential(1 / mean_disp);
  deaths ~ neg_binomial_2(popn .* exp(intercept + effect), 1 / disp);
}
generated quantities {
  vector[n_forecast] linpred_forecast;
  {
    real e_prev2 = effect[n - 1];
    real e_prev1 = effect[n];
    for (h in 1:n_forecast) {
      real e = normal_rng(2 * e_prev1 - e_prev2, tau);
      linpred_forecast[h] = intercept + e;
      e_prev2 = e_prev1;
      e_prev1 = e;
    }
  }
}
