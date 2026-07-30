######## EXEMPLO 1 ##########


metropolis_gamma <- function(n_iter = 100000, a = 2, b = 1, prop_sd = 1) {
  # Vetor para armazenar amostras
  samples <- numeric(n_iter)
  
  # Inicialização
  x <- rgamma(1, shape = a, rate = b)
  #outra opção 
  #x <-5

  for (i in 1:n_iter) {
    # Proposta: normal centrada em x atual
    x_prop <- x + rnorm(1, mean = 0, sd = prop_sd)
    
    # Garantir que a proposta seja positiva (suporte da gama)
    if (x_prop > 0) {
      # Densidade alvo (distribuição gama)
      atual <- dgamma(x, shape = a, rate = b)
      prop <- dgamma(x_prop, shape = a, rate = b)
      
      # Razão de aceitação
      alpha <- min(1, prop / atual)
      
      # Aceitar ou rejeitar
      if (runif(1) < alpha) {
        x <- x_prop
      }
    }
    
    # Armazena amostra
    samples[i] <- x
  }
  
  return(samples)
}

# Executar o algoritmo
set.seed(42)
samples <- metropolis_gamma()

#Visualização da Cadeia (Trace Plot) 
ts.plot(samples, type = "l", main = "Trace Plot", xlab = "Iteração", ylab = "Valor da Cadeia")


# Plotar histograma das amostras
hist(samples, breaks = 50, probability = TRUE, main = "Amostras via MCMC Metropolis",
     xlab = "x", col = "lightblue")

# Sobrepor densidade teórica
curve(dgamma(x, shape = 2, rate = 1), add = TRUE, col = "red", lwd = 2)


#Autocorrelação
#Se os valores amostrados forem altamente correlacionados, pode indicar um problema de convergência ou mistura ruim.
acf(samples, main = "Autocorrelação das Amostras")

#Diagnóstico de Gelman-Rubin -  Calcular R-hat
library(coda)  
set.seed(42)
samples1 <- metropolis_gamma()
samples2 <- metropolis_gamma()
samples3 <- metropolis_gamma()
mcmc_chains <- mcmc.list(mcmc(samples1), mcmc(samples2), mcmc(samples3))
gelman.diag(mcmc_chains)

# Calcular intervalo HPD
hpd_interval <- HPDinterval(as.mcmc(samples), prob = 0.95)
print(hpd_interval)







############### EXEMPLO 2 ##########
metropolis_theta <- function(n_iter = 10000, y = c(125, 18, 20, 34)) {
  # Vetor para armazenar amostras
  samples <- numeric(n_iter)
  
  # Inicialização
  theta <- runif(1)
  
  for (i in 1:n_iter) {
    # Proposta: uniforme U(0,1)
    theta_proposal <- runif(1)
    
    # Calcular razão de aceitação
    alpha <- min(1, 
                 ((2 + theta_proposal) / (2 + theta))^y[1] *
                   ((1 - theta_proposal) / (1 - theta))^(y[2] + y[3]) *
                   (theta_proposal / theta)^y[4])
    
    # Aceitar ou rejeitar
    if (runif(1) < alpha) {
      theta <- theta_proposal
    }
    
    # Armazena amostra
    samples[i] <- theta
  }
  
  return(samples)
}

# Executar o algoritmo
set.seed(42)
samples <- metropolis_theta()

# Plotar histograma das amostras
hist(samples, breaks = 50, probability = TRUE, main = "Amostras via MCMC Metropolis",
     xlab = "theta", col = "lightblue")

#Visualização da Cadeia (Trace Plot) 
ts.plot(samples, type = "l", main = "Trace Plot", xlab = "Iteração", ylab = "Valor da Cadeia")


#Autocorrelação
#Se os valores amostrados forem altamente correlacionados, pode indicar um problema de convergência ou mistura ruim.
acf(samples, main = "Autocorrelação das Amostras")

#Diagnóstico de Gelman-Rubin -  Calcular R-hat
set.seed(43)
samples1 <- metropolis_theta()
samples2 <- metropolis_theta()
samples3 <- metropolis_theta()
mcmc_chains <- mcmc.list(mcmc(samples1), mcmc(samples2), mcmc(samples3))
gelman.diag(mcmc_chains)

# Calcular intervalo HPD
hpd_interval <- HPDinterval(as.mcmc(samples), prob = 0.95)
print(hpd_interval)

