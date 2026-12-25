#Zad 2
gener_expp <- function(n, alfa, lambda){
  U <- runif(n)
  x_expp <- (1/lambda)*((log(1-log(1-U))))^(1/alfa)
  x_expp
}
#cenzurowanie I typu: stały, z góry ustalony czas obserwacji t0
gener_t_1 <- function(n, alfa, lambda, t0){
  t_n <- gener_expp(n, alfa, lambda)
  t_obs <- pmin(t_n, t0)
  delta <- as.integer(t_n <= t0)
  return(data.frame(czas_obs=t_obs, delta =delta ))
}
gener_t_1(10, 1.5, 0.5, 1.8)

#cenzurowanie II typu: badanie trwa do momentu wystąpienia mtego zdarzenia
gener_t_2 <- function(n,alfa,lambda,m){
  if(m>n) stop("m nie moze byc wiekszy od n")
  t_n <- gener_expp(n, alfa, lambda)
  
  t_sorted <- sort(t_n)
  t_m <- t_sorted[m]
  
  t_obs <- pmin(t_n, t_m)
  delta  <- as.integer(t_n <= t_m) #gwarantuje m jedynek i n-m zer
  
  return(data.frame(czas_obs = t_obs, 
                    delta  = delta ))
}
gener_t_2(10, 1.5, 0.5, 7)

#cenzurowanie losowe: każdy obiekt ma niezależny czas cenzurowania z rozkładu E(theta).
gener_t_random <- function(n, alfa, lambda, theta){
  t_n <- gener_expp(n, alfa, lambda)
  #theta to wartość oczekiwana więc rate = 1/theta
  c_n <- rexp(n, rate= 1/theta)
  t_obs <- pmin(t_n,c_n)
  delta  <- as.integer(t_n <= c_n)
  return(data.frame(czas_obs = t_obs, 
                    delta  = delta ))
}
gener_t_random(10, 1.5, 0.5, 1.8)

#Zad 3
n<-50
alfa<-1.5
lambda<-0.5
dane1<-gener_t_1(n, alfa, lambda, 1.8)
dane2<-gener_t_2(n, alfa, lambda, 35)
dane3<-gener_t_random(n, alfa, lambda, 1.8)

stat_opis <- function(dane){
  komplet<-sum(dane$delta==1)
  uciete<-sum(dane$delta==0)
  srednia <- mean(dane$czas_obs) #4
  mediana<-median(dane$czas_obs) #3
  odchylenie<-sd(dane$czas_obs)
  min_cz<-min(dane$czas_obs)
  max_cz<-max(dane$czas_obs)
  kwantyl_dolny<-quantile(dane$czas_obs, 0.25, names = FALSE) #2
  kwantyl_gorny<-summary(dane$czas_obs)[[5]]
  data.frame(dane_kompletne=komplet,
             dane_uciete=uciete,
             srednia=srednia,
             kwantyl_dolny=kwantyl_dolny,
             mediana=mediana,
             kwantyl_gorny=kwantyl_gorny,
             odchylenie_standardowe=odchylenie,
             minimum=min_cz,
             maximum=max_cz)
}
stat_opis(dane1)
stat_opis(dane2)
stat_opis(dane3)
