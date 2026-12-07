// Small logistic regression for dev/scenarios/engine_scenario.R
data {
  int<lower=0> N;
  vector[N] x;
  array[N] int<lower=0, upper=1> y;
}
parameters {
  real a;
  real b;
}
model {
  a ~ normal(0, 10);
  b ~ normal(0, 10);
  y ~ bernoulli_logit(a + b * x);
}
