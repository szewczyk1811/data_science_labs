#Zad 4
library(dplyr)
gener_expp <- function(n, alfa, lambda) {
  u <- runif(n)
  x <- (1/lambda) * (log(1 - log(1 - u)))^(1/alfa)
  return(x)
}

gener_t_2 <- function(n,alfa,lambda,m){
  if(m>n) stop("m nie moze byc wiekszy od n")
  t_n <- gener_expp(n, alfa, lambda)
  
  t_sorted <- sort(t_n)
  t_m <- t_sorted[m]
  
  t_obs <- pmin(t_n, t_m)
  delta  <- as.integer(t_n <= t_m)
  
  return(data.frame(czas_obs = t_obs, 
                    delta  = delta ))
}

est_MK <- function(dane, p1, p2) {
  #bierzemy tylko faktyczne awarie do szukania kwantyli
  awarie <- sort(dane$czas_obs[dane$delta == 1])
  n <- nrow(dane)
  k1 <- ceiling(n*p1)
  k2 <- ceiling(n*p2)
  q1 <- awarie[k1]
  q2 <- awarie[k2]
  #podstawiamy do wzorów z tego F(qp)=p
  A1 <- log(1-log(1-p1))
  A2 <- log(1-log(1-p2))
  alfa_hat <- (log(A2)-log(A1))/(log(q2)-log(q1))
  lambda_hat <- (A1^(1/alfa_hat))/q1
  return(c(alfa = alfa_hat, lambda = lambda_hat))
}

log_wiarogodnosc <- function(par, dane) {
  alfa <- exp(par[1])
  lambda <- exp(par[2])
  if(alfa <= 0 || lambda <= 0) return(NA) 
  awarie <- dane$czas_obs[dane$delta == 1]
  x_m <- max(awarie)
  m <- length(awarie)
  n <- nrow(dane)
  
  czlon1 <- m*log(alfa) + m*alfa*log(lambda) + (alfa-1)*sum(log(awarie))
  czlon2 <- sum((lambda*awarie)^alfa)
  czlon3 <- sum(exp((lambda*awarie)^alfa))
  czlon4 <- (n-m)*exp((lambda*x_m)^alfa)
  
  l <- czlon1 + czlon2 - czlon3 - czlon4
  
  #zwracam minus bo funkcja optim domyślnie szuka minimum
  return(-l) 
}
#alfa i lambda to estymatory z metody kwantyli
est_MNW <- function(dane, start_alfa, start_lambda) {
  #zabezpieczenie tryCatch
  wynik <- tryCatch({optim(par = c(log(start_alfa), log(start_lambda)), 
          fn =function(par) log_wiarogodnosc(par,dane), method = "BFGS", 
          control = list(maxit = 1000, reltol = 1e-10))
  }, error = function(e) NULL)
  
  if(is.null(wynik)) {
    return(c(alfa = NA_real_, lambda = NA_real_))
  }
  
  return(c(alfa = exp(wynik$par[1]), lambda = exp(wynik$par[2])))
}

B <- 500
n_v <- c(50, 100, 200)
cenzury <- c(1/2, 1/3)
parametry <- data.frame(alfa = c(0.8, 1.5, 2.5), lambda = c(0.5, 1, 2))
pary_kwantyli <- list(Para1 = c(0.10, 0.20), Para2 = c(0.15, 0.25), Para3 = c(0.10, 0.30))
wyniki_lista <- list()
indeks <- 1

for (n in n_v) {
  for (c in cenzury) {
    m <- floor(n * c)
    
    for (j in 1:nrow(parametry)) {
      prawdziwa_alfa <- parametry$alfa[j]
      prawdziwa_lambda <- parametry$lambda[j]
      scenariusz_nazwa <- paste0("a=", prawdziwa_alfa, ", l=", prawdziwa_lambda)
      
      for (b in 1:B) {
        #generowanie próby
        dane <- gener_t_2(n, prawdziwa_alfa, prawdziwa_lambda, m)
        #obliczenia MNW
        #najpierw liczymy metodę kwantyli i podajemy jako start
        start_mk <- est_MK(dane, pary_kwantyli$Para1[1], pary_kwantyli$Para1[2])
        mnw <- est_MNW(dane, start_mk[["alfa"]], start_mk[["lambda"]])
        
        #zapis MNW do listy
        wyniki_lista[[indeks]] <- data.frame(
          Scenariusz = scenariusz_nazwa, n = n, m = m, 
          Prawdziwa_Alfa = prawdziwa_alfa, Prawdziwa_Lambda = prawdziwa_lambda,
          Metoda = "MNW", Para_Kwantyli = "-", 
          Estymator_Alfa = mnw[["alfa"]], Estymator_Lambda = mnw[["lambda"]])
        indeks <- indeks + 1
        
        #obliczenia dla każdej pary metoda MK
        for (nazwa_pary in names(pary_kwantyli)) {
          p1 <- pary_kwantyli[[nazwa_pary]][1]
          p2 <- pary_kwantyli[[nazwa_pary]][2]
          
          #zabezpieczenie ze p2 nie przekroczy cenzurowania
          if (ceiling(n*p2) <= m) {
            mk <- est_MK(dane, p1, p2)
            wyniki_lista[[indeks]] <- data.frame(
              Scenariusz = scenariusz_nazwa, n = n, m = m, 
              Prawdziwa_Alfa = prawdziwa_alfa, Prawdziwa_Lambda = prawdziwa_lambda,
              Metoda = "MK", Para_Kwantyli = nazwa_pary, 
              Estymator_Alfa = mk[["alfa"]], Estymator_Lambda = mk[["lambda"]])
            indeks <- indeks + 1
          }
        }
      }
    }
  }
}
wszystkie_wyniki <- bind_rows(wyniki_lista)
wyniki_dlugie <- bind_rows(
  wszystkie_wyniki%>% 
    transmute(Scenariusz, n, m, Metoda, Para_Kwantyli, 
              Parametr = "Alfa", Prawdziwa = Prawdziwa_Alfa, Estymator = Estymator_Alfa),
  wszystkie_wyniki %>%
    transmute(Scenariusz, n, m, Metoda, Para_Kwantyli, 
              Parametr = "Lambda", Prawdziwa = Prawdziwa_Lambda, Estymator = Estymator_Lambda)
)

tabela <- wyniki_dlugie %>%
  filter(is.finite(Estymator))%>% #odrzucamy bledy
  group_by(Scenariusz, n, m, Metoda, Para_Kwantyli, Parametr)%>%
  summarise(
    Bias = mean(Estymator - Prawdziwa),
    MSE = mean((Estymator - Prawdziwa)^2),
    .groups = "drop"
  )%>%
  mutate(Bias = round(Bias, 4), MSE = round(MSE, 4))%>%
  arrange(Scenariusz, Parametr, n, Metoda, Para_Kwantyli)

print(tabela, n = 30)

library(ggplot2)
dane_wykres3 <- tabela %>% 
  filter(Scenariusz == "a=1.5, l=1", m == floor(n * 0.5)) %>%
  mutate(Wariant = ifelse(Metoda == "MNW", "MNW", paste0("MK (", Para_Kwantyli, ")")))
wykres_mse <- ggplot(dane_wykres3, aes(x = factor(n), y = MSE, fill = Wariant)) +
  geom_bar(stat = "identity", position = "dodge") +
  facet_wrap(~ Parametr, scales = "free_y") +
  labs(title = "bład średniokwadratowy (MSE) estymatorów",
       subtitle = "porównanie MK i MNW",
       x = "wielkość próby (n)",
       y = "wartość MSE",
       fill = "Metoda / Para") +
  theme_minimal()

print(wykres_mse)