#Zadanie 1
library(survival)
library(ggplot2)
library(dplyr)

dane <- veteran

#Opis zmiennych w zbiorze veteran:
#time - czas przeżycia pacjenta podany w dniach (główna zmienna czasowa)
#status - indykator wystąpienia zdarzenia: 1 oznacza zgon pacjenta, a 0 obserwację cenzurowaną prawostronnie
#trt - rodzaj przypisanego leczenia: 1 to leczenie standardowe, 2 to leczenie testowe (nasza zmienna dyskretna)
#karno - wskaźnik sprawności Karnofsky'ego (0-100); 100 to pełna sprawność (nasza zmienna ciągła)
#celltype - typ komórek nowotworu (4 kategorie: płaskonabłonkowy, drobnokomórkowy, gruczolakorak, wielkokomórkowy)
#diagtime - czas w miesiącach od diagnozy do rozpoczęcia badania
#age - wiek pacjenta w latach
#prior - informacja o wcześniejszym leczeniu (0 = brak wcześniejszej terapii, 10 = pacjent był wcześniej leczony)

dane$status <- 1 * (dane$status == 1) # 1 oznacza zgon, 0 cenzurowanie
dane$leczenie <- factor(dane$trt, levels = c(1, 2), labels = c("Standardowe", "Testowe"))

dane$status[which.max(dane$time)] <- 0 #sztucznie ostatni pacjent przeżył do zadanie 3 i 4

#Podstawowe statystyki
statystyki <- dane %>%
  group_by(leczenie) %>%
  summarise(
    liczba_pacjentow = n(),
    sredni_czas = mean(time),
    odchylenie_czas = sd(time),
    srednie_karno = mean(karno),
    mediana_karno = median(karno)
  )
print(statystyki)

#Rozkład wskaźnika Karnofskego
ggplot(dane, aes(x = karno, fill = leczenie)) +
  geom_histogram(binwidth = 10, color = "white") +
  theme_minimal() +
  scale_fill_manual(values = c("green", "red")) +
  labs(title = "Rozkład wskaźnika Karnofsky'ego", x = "Karnofsky Score", y = "Liczebność")

# Rozkład czasu przeżycia
ggplot(dane, aes(x = leczenie, y = time, fill = leczenie)) +
  geom_boxplot() +
  theme_minimal() +
  scale_fill_manual(values = c("green", "red")) +
  labs(title = "Czas przeżycia w zależności od leczenia", x = "Rodzaj leczenia", y = "Czas [dni]") +
  theme(legend.position = "none")

#Zadanie 2

#Podział na dwie podgrupy (A - leczenie standardowe, B - leczenie testowe)
dane.A <- subset(dane, trt == 1)
dane.B <- subset(dane, trt == 2)

#Kaplan-Meier
#KM to estymator iloczynowy (mnoży prawdopodobieństwa przeżycia w momentach zgonu).
km.fit <- survfit(Surv(time, status) ~ 1, data = dane)

#Fleming-Harrington
#FH bazuje na hazardzie Nelsona-Aalena. Przez to że używa funkcji wykładniczej exp(-Lambda),
#matematycznie nigdy nie schodzi do zera
fh.fit <- survfit(Surv(time, status) ~ 1, data = dane, type = 'fleming-harrington')

#Kaplan-Meier - podgrupy
km.fit.A <- survfit(Surv(time, status) ~ 1, data = dane.A)
km.fit.B <- survfit(Surv(time, status) ~ 1, data = dane.B)

#Fleming-Harrington - podgrupy
fh.fit.A <- survfit(Surv(time, status) ~ 1, data = dane.A, type = 'fleming-harrington')
fh.fit.B <- survfit(Surv(time, status) ~ 1, data = dane.B, type = 'fleming-harrington')

#Przygotowanie danych do wykresu
km.res <- data.frame(
  time = c(0, km.fit$time),
  surv = c(1, km.fit$surv))

fh.res <- data.frame(
  time = c(0, fh.fit$time),
  surv = c(1, fh.fit$surv))

km.res.A <- data.frame(
  time = c(0, km.fit.A$time),
  surv = c(1, km.fit.A$surv))

km.res.B <- data.frame(
  time = c(0, km.fit.B$time),
  surv = c(1, km.fit.B$surv))

fh.res.A <- data.frame(
  time = c(0, fh.fit.A$time),
  surv = c(1, fh.fit.A$surv))

fh.res.B <- data.frame(
  time = c(0, fh.fit.B$time),
  surv = c(1, fh.fit.B$surv))

#Obs cenz
#Kaplan-Meier
s <- summary(km.fit, censored = TRUE)
cens <- data.frame(
  time = s$time[s$n.censor > 0],
  surv = s$surv[s$n.censor > 0],
  liczba = s$n.censor[s$n.censor > 0])

#Kaplan-Meier - leczenie standardowe (A)
sA <- summary(km.fit.A, censored = TRUE)
cens.A <- data.frame(
  time = sA$time[sA$n.censor > 0],
  surv = sA$surv[sA$n.censor > 0],
  liczba = sA$n.censor[sA$n.censor > 0])

#Kaplan-Meier - leczenie testowe (B)
sB <- summary(km.fit.B, censored = TRUE)
cens.B <- data.frame(
  time = sB$time[sB$n.censor > 0],
  surv = sB$surv[sB$n.censor > 0],
  liczba = sB$n.censor[sB$n.censor > 0])

#Fleming-Harrington
sf <- summary(fh.fit, censored = TRUE)
censFH <- data.frame(
  time = sf$time[sf$n.censor > 0],
  surv = sf$surv[sf$n.censor > 0],
  liczba = sf$n.censor[sf$n.censor > 0])

#Fleming-Harrington - leczenie standardowe (A)
sfA <- summary(fh.fit.A, censored = TRUE)
censFH.A <- data.frame(
  time = sfA$time[sfA$n.censor > 0],
  surv = sfA$surv[sfA$n.censor > 0],
  liczba = sfA$n.censor[sfA$n.censor > 0])

#Fleming-Harrington - leczenie testowe (B)
sfB <- summary(fh.fit.B, censored = TRUE)
censFH.B <- data.frame(
  time = sfB$time[sfB$n.censor > 0],
  surv = sfB$surv[sfB$n.censor > 0],
  liczba = sfB$n.censor[sfB$n.censor > 0])

#1.Porównanie estymatorów dla całej próby
ggplot() +
  geom_step(data = km.res, aes(time, surv, color = "Kaplan-Meier"), linewidth = 1) +
  geom_step(data = fh.res, aes(time, surv, color = "Fleming-Harrington"), linewidth = 1) +
  geom_point(data = cens, aes(time, surv, color = "Kaplan-Meier"), shape = 3, size = 2) +
  geom_point(data = censFH, aes(time, surv, color = "Fleming-Harrington"), shape = 3, size = 2) +
  scale_color_manual(values = c("Kaplan-Meier" = "blue", "Fleming-Harrington" = "red")) +
  theme_minimal() +
  labs(title = "Porównanie KM i FH", subtitle = "Cała próba", 
       x = "Czas przeżycia [dni]", y = "Prawdopodobieństwo przeżycia", color = "Estymator") +
  coord_cartesian(ylim = c(0, 1))

#2.Kaplan-Meier w podgrupach
ggplot() +
  geom_step(data = km.res.A, aes(time, surv, color = "Standardowe (A)"), linewidth = 1) +
  geom_step(data = km.res.B, aes(time, surv, color = "Testowe (B)"), linewidth = 1) +
  geom_point(data = cens.A, aes(time, surv, color = "Standardowe (A)"), shape = 3, size = 2, stroke = 1) +
  geom_point(data = cens.B, aes(time, surv, color = "Testowe (B)"), shape = 3, size = 2, stroke = 1) +
  scale_color_manual(values = c("Standardowe (A)" = "green", "Testowe (B)" = "red")) +
  theme_minimal() +
  labs(title = "Estymator Kaplana-Meiera", subtitle = "Podział według leczenia (+ to cenzurowanie)", 
       x = "Czas przeżycia [dni]", y = "Prawdopodobieństwo przeżycia", color = "Leczenie") +
  coord_cartesian(ylim = c(0, 1))


#Zadanie 3

#model- obiekt survfit
#max_czas- do jakiego czasu rysujemy ogon
ogon_bhk <- function(model, max_czas, krok = 1) {
  czas_max <- max(model$time)
  surv_koniec <- model$surv[length(model$surv)]
  ostatnia_cenz <- tail(model$n.censor, 1)
  
  #Zabezpieczenie, budujemy ogon tylko gdy S(t) nie zeszło do 0 ani 1 i ostatnia to cenzurowanie
  if (ostatnia_cenz == 0 || surv_koniec <= 0 || surv_koniec >= 1 || max_czas <= czas_max) {
    return(data.frame(time = numeric(0), surv = numeric(0)))
  }
  
  theta <- -log(surv_koniec) / czas_max
  nowe_czasy <- seq(czas_max, max_czas, by = krok)
  
  #Obliczanie S(t) dla rozkladu wykladniczego
  nowe_surv <- exp(-theta * nowe_czasy)
  
  return(data.frame(time = nowe_czasy, surv = nowe_surv))
}

limit_czasu <- 1500
ogon_km <- ogon_bhk(km.fit, max_czas = limit_czasu)

ggplot() +
  geom_step(data = km.res, aes(x = time, y = surv), color = "lightblue", linewidth = 1) +
  geom_line(data = ogon_km, aes(x = time, y = surv), color = "lightblue", linewidth = 1, linetype = "dashed") +
  geom_point(data = cens, aes(x = time, y = surv), color = "blue", shape = 3, size = 2) +
  geom_vline(xintercept = max(km.res$time), linetype = "dotted", color = "gray") +
  theme_minimal() +
  labs(title = "Estymator KM z ogonem wykładniczym (BHK)", x = "Czas [dni]", y = "Przeżycie S(t)") +
  coord_cartesian(xlim = c(0, limit_czasu), ylim = c(0, 1))

#Zadanie 4

#alpha < 1: ryzyko zgonu (hazard) maleje z upływem czasu, ogon opada wolno
#alpha = 1: ryzyko jest stałe (matematycznie daje to dokładnie ten sam ogon co wykładniczy BHK)
#alpha > 1: ryzyko zgonu z czasem rośnie, przez co ogon gwałtownie załamuje się do zera

#Procedura
#Bierzemy teoretyczny wzór na funkcję przeżycia S(x) nowego rozkładu
#Przyrównujemy go do wartości naszego estymatora w ostatnim punkcie: S_nowe(t_max) = surv_koniec
#Z tego równania wyliczamy brakujący parametr
ogon_weibull <- function(model, max_czas, alpha, krok = 1) {
  czas_max <- max(model$time)
  surv_koniec <- model$surv[length(model$surv)]
  ostatnia_cenz <- tail(model$n.censor, 1)
  
  if (ostatnia_cenz == 0 || surv_koniec <= 0 || surv_koniec >= 1 || max_czas <= czas_max) {
    return(data.frame(time = numeric(0), surv = numeric(0),alpha = factor()))
  }
  
  beta <- czas_max / ((-log(surv_koniec))^(1/alpha))
  nowe_czasy <- seq(czas_max, max_czas, by = krok)
  nowe_surv <- exp(-(nowe_czasy / beta)^alpha)
  
  return(data.frame(time = nowe_czasy, surv = nowe_surv,alpha = factor(alpha)))
}

wartosci_alpha <- c(0.5, 1, 1.5, 2)
ogony_df <- data.frame()
#Generowanie ogonów dla różnych parametrów alpha
for (a in wartosci_alpha) {
  tymczasowy_ogon <- ogon_weibull(km.fit, limit_czasu, alpha = a)
  ogony_df <- rbind(ogony_df, tymczasowy_ogon)
}

ggplot() +
  geom_step(data = km.res, aes(x = time, y = surv), color = "red", linewidth = 1) +
  geom_point(data = cens, aes(x = time, y = surv), color = "red", shape = 3, size = 2) +
  geom_line(data = ogony_df, aes(x = time, y = surv, color = alpha), linewidth = 1) +
  scale_color_viridis_d() + 
  theme_minimal() +
  labs(title = "Przedłużenie estymatora KM rozkładem Weibulla", 
       x = "Czas [dni]", y = "Przeżycie S(t)", color = "Kształt (alpha)") +
  coord_cartesian(xlim = c(0, limit_czasu), ylim = c(0, 0.2))