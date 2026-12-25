#Zadanie 1

library(survival)
library(ggplot2)

dane <- veteran
dane$status <- 1 * (dane$status == 1)
dane$status[which.max(dane$time)] <- 0 
dane$leczenie <- factor(dane$trt, levels = c(1, 2), labels = c("Standardowe", "Testowe"))

#czas-zaobserwowane czasy
#status-indykatory cenzurowania (1 = zdarzenie, 0 = cenzurowanie)
estymator_z_ogonem_bhk <- function(czas, status, typ = "km", max_czas = 1500, krok = 1) {
  if (typ == "km") {
    model <- survfit(Surv(czas, status) ~ 1)
  } else if (typ == "fh") {
    model <- survfit(Surv(czas, status) ~ 1, type = 'fleming-harrington')
  } else {
    stop("Nieznany typ estymatora.") #zabezpieczenie
  }
  
  czas_max <- max(model$time)
  surv_koniec <- model$surv[length(model$surv)]
  ostatnia_cenz <- tail(model$n.censor, 1)
  
  wyniki <- data.frame(
    time = c(0, model$time), 
    surv = c(1, model$surv), 
    zrodlo = "Estymator"
  )
  
  #Zabezpieczenie przed brakiem ogona
  if (ostatnia_cenz > 0 && surv_koniec > 0 && surv_koniec < 1 && max_czas > czas_max) {
    theta <- -log(surv_koniec) / czas_max
    nowe_czasy <- seq(czas_max, max_czas, by = krok)
    nowe_surv <- exp(-theta * nowe_czasy)
    
    ogon <- data.frame(
      time = nowe_czasy, 
      surv = nowe_surv, 
      zrodlo = "Ogon BHK"
    )
    
    wyniki <- rbind(wyniki, ogon)
  }
  return(wyniki)
}


wyniki_km <- estymator_z_ogonem_bhk(dane$time, dane$status, typ = "km", max_czas = 1500)
wyniki_fh <- estymator_z_ogonem_bhk(dane$time, dane$status, typ = "fh", max_czas = 1500)

ggplot() +
  geom_step(data = subset(wyniki_km, zrodlo == "Estymator"), aes(x = time, y = surv), color = "blue", linewidth = 1) +
  geom_line(data = subset(wyniki_km, zrodlo == "Ogon BHK"), aes(x = time, y = surv), color = "blue", linewidth = 1, linetype = "dashed")+
  geom_vline(xintercept=max(subset(wyniki_km, zrodlo == "Estymator")$time),linetype="dotted",color="gray")+
  theme_minimal() +
  labs(title = "Estymator KM z Ogonem BHK (Nowa funkcja)", x = "Czas [dni]", y = "Prawdopodobieństwo przeżycia S(t)") +
  coord_cartesian(xlim = c(0, 1500), ylim = c(0, 1))


#Zadanie 2
#Funkcja obliczająca średni czas przeżycia (pole pod wykresem estymatora)
dane.A <- subset(dane, trt == 1)
dane.B <- subset(dane, trt == 2)
srednia_przezycia <- function(czas, status, z_ogonem = FALSE, typ = "km") {
  if (typ == "km") {
    model <- survfit(Surv(czas, status) ~ 1)
  } else if (typ == "fh") {
    model <- survfit(Surv(czas, status) ~ 1, type = 'fleming-harrington')
  } else {
    stop("Nieznany typ estymatora.")
  }
  
  t <- model$time
  S <- model$surv
  n <- length(t)
  
  #Liczenie pola pod schodkami
  #Pierwszy prostokąt jest od czasu 0 do pierwszego zgonu t[1].
  #Prawdopodobieństwo przeżycia na tym odcinku wynosi 1, więc pole to po prostu 1 * t[1].
  calka <- 1 * t[1]
  
  #Pętla przechodzi przez kolejne schodki i dodaje pole każdego prostokąta: 
  #wysokość S[i] pomnożona przez szerokość (t[i+1] - t[i])
  for (i in 1:(n - 1)) {
    calka <- calka + S[i] * (t[i + 1] - t[i])
  }
  
  #Liczenie pola pod ogonem
  if (z_ogonem) {
    surv_koniec <- S[n]
    czas_max <- t[n]
    ostatnia_cenz <- tail(model$n.censor, 1)
    
    #Ogon liczy sie tylko wtedy, gdy wykres zawisł nad zerem
    if (ostatnia_cenz > 0 && surv_koniec > 0 && surv_koniec < 1) {
      theta <- -log(surv_koniec) / czas_max
      
      #pole pod ogonem rozkładu wykładniczego od t_max do nieskończoności.
      #wynik to S(t_max) podzielone przez theta.
      pole_ogona <- surv_koniec / theta
      
      calka <- calka + pole_ogona
    }
  }
  
  return(calka)
}

cat("Cała grupa (bez ogona): ", srednia_przezycia(dane$time, dane$status), "\n")
cat("Cała grupa (z ogonem BHK):", srednia_przezycia(dane$time, dane$status, z_ogonem = TRUE), "\n\n")

cat("Grupa Standardowe (bez ogona): ", srednia_przezycia(dane.A$time, dane.A$status), "\n")
cat("Grupa Standardowe (z ogonem BHK):", srednia_przezycia(dane.A$time, dane.A$status, z_ogonem = TRUE), "\n\n")

cat("Grupa Testowe (bez ogona): ", srednia_przezycia(dane.B$time, dane.B$status), "\n")
cat("Grupa Testowe (z ogonem BHK):", srednia_przezycia(dane.B$time, dane.B$status, z_ogonem = TRUE), "\n")


#Zadanie 3
przedzial_ufnosci_mediana <- function(czas, status, alpha = 0.05) {
  model <- survfit(Surv(czas, status) ~ 1)
  
  t <- model$time
  S <- model$surv
  d <- model$n.event #liczba zgonów w danym momencie
  r <- model$n.risk  #liczba pacjentów pod obserwacją
  
  #Kwantyl rozkładu normalnego
  z <- qnorm(1 - alpha / 2) 
  
  #Wzór Greenwooda 
  #Liczymy odchylenie standardowe. Matematycznie to iloczyn S(t) 
  #oraz pierwiastka ze skumulowanej sumy d / (r * (r - d)).
  sigma <- S * sqrt(cumsum(d / (r * (r - d))))
  
  #Transformacja logarytmiczna g(u) = ln(u) z wykorzystaniem metody delta
  #Chroni to przed wyjściem przedziałów ufności na minusy albo powyżej jedynki.
  #przedzialy normalnie to S +- kwantyl razy sigma, ale z metody delta dla g(u)=ln(u)
  #pierwiastek z var zmienia sie na sigma przez S wiec jest inny wzor i jeszcze
  #exp zeby ln zlikwidowac
  #gdyby byla funkcja g(u) = u^3
  #to pochodna g'(u) = 3u^2. Wtedy mnożymy wariancję przez (3 * S^2)^2, czyli przez 9 * S^4.
  L <- S * exp(-z * sigma / S) #lower i upper
  U <- pmin(1, S * exp(z * sigma / S)) #Funkcja pmin ucina wszystko co wyskoczy powyżej 1
  
  #Zabezpieczenie przed dzieleniem przez zero w miejscach, gdzie S(t) spadło już do podłogi
  L[S == 0] <- 0
  U[S == 0] <- 0
  
  #Przejście z przedziału Prawdopodobieństwa na przedział Czasu
  #mediana to moment w którym S(t) = 0.5. Żeby znaleźć dla niej przedział ufności,
  #szukamy pierwszych momentów, w których krzywe L i U przecinają poziom 0.5 w dół
  
  indeks_L <- which(L <= 0.5)[1] #dolna granica dla czasu
  indeks_U <- which(U <= 0.5)[1] #górna granica dla czasu
  
  # Przypisanie konkretnych dni z osi czasu (zabezpieczenie NA, gdyby krzywa nie spadła do 0.5)
  czas_dolny <- if(is.na(indeks_L)) NA_real_ else t[indeks_L]
  czas_gorny <- if(is.na(indeks_U)) NA_real_ else t[indeks_U]
  
  return(c(Dolna_Granica_Czasu = czas_dolny, Gorna_Granica_Czasu = czas_gorny))
}

cat("Cała grupa: \n")
print(przedzial_ufnosci_mediana(dane$time, dane$status))

cat("\nGrupa Standardowe (A): \n")
print(przedzial_ufnosci_mediana(dane.A$time, dane.A$status))

cat("\nGrupa Testowe (B): \n")
print(przedzial_ufnosci_mediana(dane.B$time, dane.B$status))

cat("\nWbudowana funkcja survfit\n")
# Opcja conf.type = "log" karze funkcji z pakietu survival użyc tej samej transformacnji
print(survfit(Surv(time, status) ~ 1, data = dane, conf.type = "log"))