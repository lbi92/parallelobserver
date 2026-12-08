// ============================================================================
// logistic.stan - small logistic regression for dev/scenarios/engine_scenario.R
// ============================================================================
// Created: 2026-12-07
// Author:  Lukas Bierhoff
//
// y[i] is 0 or 1, with P(y[i] = 1) = inverse logit(a + b * x[i]).
// N: number of data points; x: the predictor; a, b: intercept and slope.
// rstan compiles it once and keeps logistic.rds next to it (auto_write).
// ============================================================================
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
