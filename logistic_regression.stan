data {
  int<lower = 1> n;
  int<lower = 1> p;
  int Y[n];                              // Y is now type int
  matrix[n, p] X;
}
transformed data {
  matrix[n, p] X_centered;               // We are only centering X!
  row_vector[p] X_bar;
  for (i in 1:p) {
    X_bar[i] = mean(X[, i]);
    X_centered[, i] = X[, i] - X_bar[i];
  }
}
parameters {
  real alpha;
  vector[p] beta;
}
model {
  target += bernoulli_logit_lpmf(Y | alpha + X_centered * beta); // bernoulli likelihood parameterized in logits
  target += normal_lpdf(alpha | 0, 10);
  target += normal_lpdf(beta | 0, 10);
}
generated quantities {
  vector[p] ors = exp(beta);
  real alpha_star = alpha - X_bar * beta;
  real pi_white = exp(alpha_star) / (1 + exp(alpha_star));
  real pi_black = exp(alpha_star + beta[1]) / (1 + exp(alpha_star + beta[1]));
  real pi_other = exp(alpha_star + beta[2]) / (1 + exp(alpha_star + beta[2]));
  vector[n] Y_pred;
  vector[n] log_lik;
  for (i in 1:n) {
    Y_pred[i] = bernoulli_logit_rng(alpha_star + X[i, ] * beta);
    log_lik[i] = bernoulli_logit_lpmf(Y[i] | alpha + X_centered[i, ] * beta);
  }
}
