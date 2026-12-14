// Model in dev/coverage/check-tmbstan-ar1.R, written independently of
// bage, with a non-centred parameterisation of a stationary AR1:
//   tau ~ half-normal(0, s);  phi = min + (max - min) * phi_raw;
//   phi_raw ~ beta(shape1, shape2);
//   effect[1] ~ N(0, tau);
//   effect[t] = phi * effect[t-1] + sqrt(1 - phi^2) * tau * z[t];
//   intercept ~ N(0, sd_intercept);  disp ~ exponential(1 / mean_disp);
//   deaths[t] ~ NB(mean = popn[t] * exp(intercept + effect[t]), size = 1 / disp).
data {
  int<lower=2> n;
  array[n] int<lower=0> deaths;
  vector<lower=0>[n] popn;
  real<lower=0> s;
  real<lower=0> shape1;
  real<lower=0> shape2;
  real phi_min;
  real phi_max;
  real<lower=0> sd_intercept;
  real<lower=0> mean_disp;
}
parameters {
  real<lower=0> tau;
  real<lower=0, upper=1> phi_raw;
  vector[n] z;
  real intercept;
  real<lower=0> disp;
}
transformed parameters {
  real phi = phi_min + (phi_max - phi_min) * phi_raw;
  vector[n] effect;
  effect[1] = tau * z[1];
  for (t in 2:n)
    effect[t] = phi * effect[t - 1] + sqrt(1 - square(phi)) * tau * z[t];
}
model {
  tau ~ normal(0, s);
  phi_raw ~ beta(shape1, shape2);
  z ~ std_normal();
  intercept ~ normal(0, sd_intercept);
  disp ~ exponential(1 / mean_disp);
  deaths ~ neg_binomial_2(popn .* exp(intercept + effect), 1 / disp);
}
