// Model in dev/coverage/check-tmbstan.R, written independently of
// bage, with a non-centred parameterisation of the random walk:
//   sd ~ half-normal(0, s);  effect[1] ~ N(0, sd_init);
//   effect[t] - effect[t-1] ~ N(0, sd);  disp ~ exponential(1 / mean_disp);
//   deaths[t] ~ NB(mean = popn[t] * exp(effect[t]), size = 1 / disp).
data {
  int<lower=2> n;
  array[n] int<lower=0> deaths;
  vector<lower=0>[n] popn;
  real<lower=0> s;
  real<lower=0> sd_init;
  real<lower=0> mean_disp;
}
parameters {
  real<lower=0> sd_innov;
  vector[n] z;
  real<lower=0> disp;
}
transformed parameters {
  vector[n] effect;
  effect[1] = sd_init * z[1];
  for (t in 2:n)
    effect[t] = effect[t - 1] + sd_innov * z[t];
}
model {
  sd_innov ~ normal(0, s);
  z ~ std_normal();
  disp ~ exponential(1 / mean_disp);
  deaths ~ neg_binomial_2(popn .* exp(effect), 1 / disp);
}
