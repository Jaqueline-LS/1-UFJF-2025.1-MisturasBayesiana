############## EXEMPLO 1 #######################

rejection_sampling_normal <- function(n_samples = 10000, K = 1.5) {
  samples <- numeric(n_samples)
  count <- 0
  
  while (count < n_samples) {
    # Amostra da distribuição t-Student com 2 graus de liberdade
    proposal <- rt(1, df = 2)
    
    # Calcula densidades
    density <- dnorm(proposal)
    proposal_density <- dt(proposal, df = 2)
    
    # Critério de aceitação
    if (runif(1) < (density / (K * proposal_density))) {
      count <- count + 1
      samples[count] <- proposal
    }
  }
  
  return(samples)
}

# Executar o algoritmo
set.seed(42)
samples <- rejection_sampling_normal()

# Plotar histograma das amostras
hist(samples, breaks = 50, probability = TRUE, main = "Amostras via Rejection Sampling",
     xlab = "x", col = "lightblue")

# Sobrepor densidade teórica
curve(dnorm(x), add = TRUE, col = "red", lwd = 2)



################# EXEMPLO 2 ############################


rejection_sampling_posterior <- function(n_samples = 1000, n = 10, y = 5) {
  samples <- numeric(n_samples)
  count <- 0
  
  # Função da densidade a priori truncada em [0,1]
  prior_density <- function(theta) {
    if (theta < 0 || theta > 1) return(0)
    dnorm(theta, mean = 0.4, sd = 0.15) / (pnorm(1, mean = 0.4, sd = 0.15) - pnorm(0, mean = 0.4, sd = 0.15))
  } # Como a normal original não é naturalmente limitada entre (0,1), é necessário dividir pela 
  #probabilidade cumulativa no intervalo (0,1) para garantir que a densidade seja válida
  
  # Função da densidade da verossimilhança
  likelihood <- function(theta) {
    dbinom(y, size = n, prob = theta)
  }
  
  # Função da densidade da posteriori (proporcional a prior * verossimilhança)
  posterior_density <- function(theta) {
    likelihood(theta) * prior_density(theta)
  }
  
  # Constante K
  #escolhemos K como o máx da densidade da posteriori sobre o intervalo 0-1, pois isso garante que nenhuma amostra 
  #proposta tenha uma densidade maior do que Kg
  #seq(0, 1, length.out = 1000) gera 1000 valores uniformemente espaçados no intervalo;
  #sapply(..., posterior_density) calcula os valores da densidade da posteriori nesses pontos;
  #max(...) pega o maior valor encontrado, garantindo que K seja suficientemente grande.
  
  K <- max(sapply(seq(0, 1, length.out = 1000), posterior_density))
  
  while (count < n_samples) {
    # Amostra da proposta uniforme U(0,1)
    proposal <- runif(1)
    
    # Calcular densidade alvo e proposta
   density <- posterior_density(proposal)
    proposal_density <- 1  # U(0,1) tem densidade constante 1
    
    # Critério de aceitação
    if (runif(1) < (density / (K * proposal_density))) {
      count <- count + 1
      samples[count] <- proposal
    }
  }
  
  return(samples)
}

# Executar o algoritmo
set.seed(42)
samples <- rejection_sampling_posterior()

# Plotar histograma das amostras
hist(samples, breaks = 50, probability = TRUE, main = "Amostras via Rejection Sampling",
     xlab = "theta", col = "lightblue")



################################ EXEMPLO 3 ########################################
# Função para a densidade da Beta(2,2)
pi_theta <- function(theta) {
  return(6 * theta * (1 - theta))
}

k <- max(sapply(seq(0, 1, length.out = 1000), pi_theta))

# Função para o método de rejeição
rejeicao <- function(n,k) {
  amostras <- numeric(n)  # Vetor para armazenar as amostras
  i <- 1  # Contador para as amostras aceitas
  
  while(i <= n) {
    # Passo 1: Amostra de g(theta) = Uniform(0, 1)
    theta_star <- runif(1)
    
    # Passo 2: Amostra de U2 ~ Uniform(0, 1)
    U2 <- runif(1)
    
    # Passo 3: Condição de aceitação
    if (U2 <= pi_theta(theta_star) / k) {
      amostras[i] <- theta_star
      i <- i + 1
    }
  }
  
  return(amostras)
}

# Gerar 1000 amostras da distribuição Beta(2,2)
amostras <- rejeicao(1000)

# Exibir os primeiros valores das amostras
head(amostras)

# Plotando o histograma das amostras
hist(amostras, probability = TRUE, col = "lightblue", border = "black", main = "Histograma das Amostras", xlab = "Theta", breaks = 30)

# Adicionar a curva da densidade Beta(2, 2) ao histograma
curve(dbeta(x, 2, 2), col = "red", lwd = 2, add = TRUE)



