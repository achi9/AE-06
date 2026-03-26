data {
  int<lower = 1> n;
  int<lower = 1> p;
  int Y[n];
  matrix[n, p] X;
}
transformed data {
  matrix[n, p] X_centered;
  row_vector[p] X_bar;
  for (i in 1:p) {
    X_bar[i] = mean(X[, i]);
    X_centered[, i] = X[, i] - X_bar[i];
  }
}
parameters {
  real alpha_star;
  vector[p] beta;
}
model {
  target += bernoulli_logit_glm_lpmf(Y | X_centered, alpha_star, beta);
  target += student_t_lpdf(alpha_star | 7, 0, 1.5);
  target += normal_lpdf(beta | 0, 5);
}
generated quantities {
  real alpha;
  alpha = alpha_star - X_bar * beta;
}
