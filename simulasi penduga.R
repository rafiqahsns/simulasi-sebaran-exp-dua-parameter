library(ggplot2)

#### BAGIAN I ###################################################################

# Fungsi random exp dua parameter
r_exp <- function(n,mu,beta) { 
  u <- runif(n)
  y <- mu - beta*log(1-u)
  return(y)
  }

# Fungsi penduga momen
penduga_momen <- function(ulangan, n, mu, beta, outlier=F) {
  mu_duga <- numeric()
  
  for (i in 1:ulangan){
    y <- r_exp(n,mu,beta)
    if(outlier & n >= 10){
      y[1:2*abs(n/10)] = y[1:2*abs(n/10)] + runif(2,20,50)
    }
    mu_duga[i] <- mean(y) - beta 
  }
  
  return(list(mean=mean(mu_duga), var=var(mu_duga)))
}

# Fungsi penduga kemungkinan maksimum
penduga_mle <- function(ulangan, n, mu, beta, outlier=F) {
  mu_duga <- numeric()
  
  for (i in 1:ulangan){
    y <- r_exp(n,mu,beta)
    if(outlier & n >= 10){
      y[1:2*abs(n/10)] = y[1:2*abs(n/10)] + runif(2,20,50)
    }
    mu_duga[i] <- min(y)
  }
  
  return(list(mean=mean(mu_duga), var=var(mu_duga)))
}

# NOMOR 1 dan 2 ----------------------------------------------------------------------

# Misalnya mu = 6 beta = 2
mu = 6
beta = 2

set.seed(219)
pm <- penduga_momen(10000,10,mu,beta)
set.seed(219)
pl <- penduga_mle(10000,10,mu,beta)

cat("Mean penduga momen: ", as.character(pm$mean), "\n",
    "Mean penduga kemungkinan maks: ", as.character(pl$mean), "\n",
    "Ragam penduga momen: ", as.character(pm$var), "\n",
    "Ragam penduga kemungkinan maks: ", as.character(pl$var), sep="")

# NOMOR 3 ----------------------------------------------------------------------------

perbandingan_n <- data.frame()

for (k in c(1,5,10,20,50,100)){
  pm = penduga_momen(10000,k,6,2)
  pl = penduga_mle(10000,k,6,2)
  perbandingan_n <- rbind(perbandingan_n, data.frame(
    n = k,
    type = "Momen",
    mean = pm$mean,
    var = pm$var
  ))
  
  perbandingan_n <- rbind(perbandingan_n, data.frame(
    n = k,
    type = "MLE",
    mean = pl$mean,
    var = pl$var
  ))
}


ggplot(data=perbandingan_n, aes(x=n, y=mean, group=type, color=type)) +
  geom_line(size=1.9) +
  labs(x = "Ukuran contoh", y = "Mean", color="Penduga") +
  scale_color_manual(values=c("#263C92", "#C7A909")) +
  theme_minimal() + 
  theme(axis.title = element_text(size = 18),
        axis.text = element_text(size = 18),
        legend.title = element_text(size = 18),
        legend.text = element_text(size = 18)
  ) 
ggplot(data=perbandingan_n, aes(x=n, y=var, group=type, color=type)) +
  geom_line(size=1.9) +
  labs(x = "Ukuran contoh", y = "Ragam", color="Penduga") +
  scale_color_manual(values=c("#263C92", "#C7A909")) +
  theme_minimal() + 
  theme(axis.title = element_text(size = 18),
        axis.text = element_text(size = 18),
        legend.title = element_text(size = 18),
        legend.text = element_text(size = 18)
        ) 

# NOMOR 4 ----------------------------------------------------------------------------

perbandingan_n_out <- data.frame()

for (k in c(10,20,50,100)){
  pm = penduga_momen(10000,k,6,2, outlier = T)
  pl = penduga_mle(10000,k,6,2, outlier = T)
  perbandingan_n_out <- rbind(perbandingan_n_out, data.frame(
    n = k,
    type = "Momen",
    mean = pm$mean,
    var = pm$var
  ))
  
  perbandingan_n_out <- rbind(perbandingan_n_out, data.frame(
    n = k,
    type = "MLE",
    mean = pl$mean,
    var = pl$var
  ))
}

ggplot(data=perbandingan_n_out, aes(x=n, y=mean, group=type, color=type)) +
  geom_line(size=1.9) +
  labs(x = "Ukuran contoh", y = "Mean", color="Penduga") +
  scale_color_manual(values=c("#263C92", "#C7A909")) +
  theme_minimal() + 
  theme(axis.title = element_text(size = 18),
        axis.text = element_text(size = 18),
        legend.title = element_text(size = 18),
        legend.text = element_text(size = 18)
  ) 
ggplot(data=perbandingan_n_out, aes(x=n, y=var, group=type, color=type)) +
  geom_line(size=1.9) +
  labs(x = "Ukuran contoh", y = "Ragam", color="Penduga") +
  scale_color_manual(values=c("#263C92", "#C7A909")) +
  theme_minimal() + 
  theme(axis.title = element_text(size = 18),
        axis.text = element_text(size = 18),
        legend.title = element_text(size = 18),
        legend.text = element_text(size = 18)
  ) 

#### BAGIAN II ###################################################################

# Fungsi Penduga Momen 2 Parameter
penduga_momen_2 <- function(ulangan, n, mu, beta) {
  mu_duga <- numeric()
  beta_duga <- numeric()
  
  for (i in 1:ulangan){
    y <- r_exp(n,mu,beta)
    
    beta_duga[i] <- sqrt(sum(y**2)/n - mean(y)**2)
    mu_duga[i] <- mean(y) - beta_duga[i]
    
  }
  
  return(list(mean_mu=mean(mu_duga), 
              var_mu=var(mu_duga),
              mean_beta=mean(beta_duga),
              var_beta=var(beta_duga)
  ))
}

# Fungsi Penduga MLE 2 Parameter
penduga_mle_2 <- function(ulangan, n, mu, beta) {
  mu_duga <- numeric()
  beta_duga <- numeric()
  
  for (i in 1:ulangan){
    y <- r_exp(n,mu,beta)

    mu_duga[i] <- min(y)
    beta_duga[i] <- mean(y) - min(y)
  }
  
  return(list(mean_mu=mean(mu_duga), 
              var_mu=var(mu_duga),
              mean_beta=mean(beta_duga),
              var_beta=var(beta_duga)
              ))
}
set.seed(999)
pl_2 = penduga_mle_2(10000,10,6,2)
set.seed(999)
pm_2 = penduga_momen_2(10000,10,6,2)

cat("Mean penduga mu kemungkinan maksimum: ", as.character(pl_2$mean_mu), "\n",
    "Ragam penduga mu kemungkinan maksimum: ", as.character(pl_2$var_mu), "\n",
    "Mean penduga beta kemungkinan maksimum: ", as.character(pl_2$mean_beta), "\n",
    "Ragam penduga beta kemungkinan maksimum: ", as.character(pl_2$var_beta), sep="")

cat("Mean penduga mu momen: ", as.character(pm_2$mean_mu), "\n",
    "Ragam penduga mu momen: ", as.character(pm_2$var_mu), "\n",
    "Mean penduga beta momen: ", as.character(pm_2$mean_beta), "\n",
    "Ragam penduga beta momen: ", as.character(pm_2$var_beta), sep="")
