############# EXEMPLO 1 ##################

gibbs_sampler <- function(n_iter, y, a1, b1, a2, b2, theta1_init, theta2_init) {
  # Número de observações
  n <- length(y)
  S <- sum(y)
  
  # Vetores para armazenar as amostras
  theta1_samples <- numeric(n_iter)
  theta2_samples <- numeric(n_iter)
  
  # Valores iniciais
  theta1_samples[1] <- theta1_init
  theta2_samples[1] <- theta2_init
  
  for (t in 2:n_iter) {
    # Atualizar theta1 condicional a theta2
    theta1_samples[t] <- rgamma(1, shape = a1 + n, rate = b1 + theta2_samples[t-1] * S)
    
    # Atualizar theta2 condicional a theta1
    theta2_samples[t] <- rgamma(1, shape = a2 + n, rate = b2 + theta1_samples[t] * S)
  }
  
  return(list(theta1 = theta1_samples, theta2 = theta2_samples))
}

# Exemplo de uso
y <- rexp(100, rate = 1) # Gerar dados de exemplo
result <- gibbs_sampler(n_iter = 10000, y = y, a1 = 2, b1 = 2, a2 = 2, b2 = 2, theta1_init = 1, theta2_init = 1)

# Plotando as amostras
ts.plot(result$theta1, main = expression(paste("Amostras de " , theta[1])), col = "blue")
ts.plot(result$theta2, main = expression(paste("Amostras de " , theta[2])), col = "red")


# Plotar histograma das amostras
hist(result$theta1, breaks = 50, probability = TRUE)
hist(result$theta2, breaks = 50, probability = TRUE)


# Calcular intervalo HPD
hpd_interval_1 <- HPDinterval(as.mcmc(result$theta1), prob = 0.95)
print(hpd_interval_1)
hpd_interval_2 <- HPDinterval(as.mcmc(result$theta2), prob = 0.95)
print(hpd_interval_2)



########################## EXEMPLO 2 ####################################
gibbs_sampler <- function(y, iter = 10000) {
  n <- length(y)
  y_bar <- mean(y)  # Média amostral
  
  # Inicialização das cadeias
  mu <- y_bar
  sigma2 <- var(y)  
  
  # Armazenamento das amostras
  mu_samples <- numeric(iter)
  sigma2_samples <- numeric(iter)
  
  # Gibbs Sampling
  for (t in 1:iter) {
    # Amostrar mu dado sigma2
    mu <- rnorm(1, mean = y_bar, sd = sqrt(sigma2 / n))
    
    # Calcular S_mu^2
    S_mu2 <- sum((y - mu)^2)
    
    # Amostrar sigma^2 dado mu
    sigma2 <- 1 / rgamma(1, shape = n / 2,rate = S_mu2 / 2)
    
    # Armazenar as amostras
    mu_samples[t] <- mu
    sigma2_samples[t] <- sigma2
  }
  
  return(list(mu = mu_samples, sigma2 = sigma2_samples))
}

# Simulação de Dados
set.seed(123)
y <- rnorm(20, mean = 5, sd = 2)

# Exemplo de uso
result <- gibbs_sampler(y, 10000)

# Plotando as amostras
ts.plot(result$mu, main = expression(paste("Amostras de " , mu)), col = "blue")
ts.plot(result$sigma2, main = expression(paste("Amostras de " , sigma^2)), col = "red")


#################### EXEMPLO 3 ###########################

gibbs_sampler <- function(n_iter, y, a, b, v2) {
  # Número de observações
  n <- length(y)
  y_bar <- mean(y)
  
  # Vetores para armazenar as amostras
  mu_samples <- numeric(n_iter)
  phi_samples <- numeric(n_iter)
  
  # Valores iniciais
  phi_samples[1] <- 1
  mu_samples[1] <- 0
  
  for (t in 2:n_iter) {
    # Atualizar mu condicional a phi e y
    var_mu <- 1 / (phi_samples[t-1] * (n + 1/v2))
    mean_mu <- (n * y_bar) / (n + 1/v2)
    mu_samples[t] <- rnorm(1, mean = mean_mu, sd = sqrt(var_mu))
    
    # Atualizar phi condicional a mu e y
    shape_phi <- a + n / 2
    rate_phi <- b + 0.5 * sum((y - mu_samples[t])^2)
    phi_samples[t] <- rgamma(1, shape = shape_phi, rate = rate_phi)
  }
  
  return(list(mu = mu_samples, phi = phi_samples))
}

# Gerar dados
set.seed(42)
y <- rnorm(50, mean = 0, sd = 1)

# Executar o amostrador de Gibbs
result <- gibbs_sampler(n_iter = 10000, y = y, a = 1, b = 1, v2 = 1)

# Plotando as amostras
ts.plot(result$mu, main = expression(paste("Amostras de " , mu)), col = "blue")
ts.plot(result$phi, main = expression(paste("Amostras de " , phi)), col = "red")

