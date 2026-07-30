rstan_options(disable_march_warning = TRUE)
library(rstan)



####### EXEMPLO MODELO EXP(THETA1THETA2)
# Definindo os parâmetros verdadeiros
theta_1_true <- 2
theta_2_true <- 3
N <- 100  # Número de observações

# Gerando os dados simulados a partir da distribuição exponencial
y <- rexp(N, rate = theta_1_true * theta_2_true)

# Definindo os parâmetros das priors
a1 <- 2
b1 <- 1
a2 <- 3
b2 <- 1

# Organizando os dados para o Stan
stan_data <- list(
  N = N,
  y = y,
  a1 = a1,
  b1 = b1,
  a2 = a2,
  b2 = b2
)

fit <- stan(
  model_code = "
    data {
      int<lower=0> N;
      real y[N];
      real<lower=0> a1;
      real<lower=0> b1;
      real<lower=0> a2;
      real<lower=0> b2;
    }

    parameters {
      real<lower=0> theta_1;
      real<lower=0> theta_2;
    }

    model {
      theta_1 ~ gamma(a1, b1);
      theta_2 ~ gamma(a2, b2);

      for (i in 1:N) {
        y[i] ~ exponential(theta_1 * theta_2);
      }
    }
  ",
  data = stan_data,
  iter = 2000,  # Número de iterações
  chains = 4    # Número de cadeias
)
print(fit)  # Exibe um resumo das estimativas
traceplot(fit)  # Exibe os traceplots para verificar a convergência


#### EXEMPLO NORMAL ####


N <- 100  # Número de observações
mu_true <- 5
sigma_true <- 2

# Gerando dados simulados
y <- rnorm(N, mean = mu_true, sd = sigma_true)

stan_data <- list(
  N = N,
  y = y
)
fit <- stan(
  model_code = "
    data {
      int<lower=0> N;
      real y[N];
    }

    parameters {
      real mu;
      real<lower=0> sigma;
    }

    model {
      mu ~ normal(0, 10);
      sigma ~ gamma(2, 2);
      y ~ normal(mu, sigma);
    }
  ",
  data = stan_data,
  iter = 2000,   # Número de iterações
  chains = 4     # Número de cadeias
)
# Exibindo as estimativas dos parâmetros
print(fit)

# Verificando a convergência com os traceplots
traceplot(fit)

# Extraindo as amostras
samples <- extract(fit)

# Visualizando as amostras de mu e sigma
hist(samples$mu, main = "Posterior de mu", xlab = "mu", col = "lightblue")
hist(samples$sigma, main = "Posterior de sigma", xlab = "sigma", col = "lightgreen")

