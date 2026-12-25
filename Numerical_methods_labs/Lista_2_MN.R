#Zad 1

options(digits = 16)
granica_gorna <- 10^6

#Metoda 1
wektor_indeksow <- 1:granica_gorna
wynik_wbudowana <- sum(1 / (wektor_indeksow^2))
wynik_wbudowana

#Metoda 2
wynik_malejaco <- 0
for (i in seq_len(granica_gorna)) {
  wynik_malejaco <- wynik_malejaco + (1 / i^2)
}
wynik_malejaco

#Metoda 3
wynik_rosnaco <- 0
ciag_odwrocony <- seq(from = granica_gorna, to = 1, by = -1)
for (i in ciag_odwrocony) {
  wynik_rosnaco <- wynik_rosnaco + (1 / i^2)
}
wynik_rosnaco

#Metoda 4

library(collections)
elementy_zbioru <- 1 / (wektor_indeksow^2)
kopiec <- priority_queue(elementy_zbioru, priorities = -elementy_zbioru)

while (kopiec$size() > 1) {
  wartosc_a <- kopiec$pop()
  wartosc_b <- kopiec$pop()

  krok_sumy <- wartosc_a + wartosc_b
  kopiec$push(krok_sumy, priority = -krok_sumy)
}

wynik_kopiec <- kopiec$pop()
wynik_kopiec

#Zad 2
N_max <- 10^5
indeksy <- 1:N_max

#Metoda 1
wynik_wektorowy <- sum(1 / (5^indeksy))
wynik_wektorowy
#Metoda 2
suma_w_dol <- 0
for (k in seq_len(N_max)) {
  suma_w_dol <- suma_w_dol + (1 / 5^k)
}
suma_w_dol

#Metoda 3
suma_w_gore <- 0
for (k in seq(from = N_max, to = 1, by = -1)) {
  suma_w_gore <- suma_w_gore + (1 / 5^k)
}
suma_w_gore

#Metoda 4
library(collections)
skladniki_szeregu <- 1 / (5^indeksy)
kopiec <- priority_queue(skladniki_szeregu, priorities = -skladniki_szeregu)
while (kopiec$size() > 1) {
  a <- kopiec$pop()
  b <- kopiec$pop()
  suma_tymczasowa <- a + b
  kopiec$push(suma_tymczasowa, priority = -suma_tymczasowa)
}

wynik_z_kopca <- kopiec$pop()
wynik_z_kopca

#Zad 3

library(pracma)
funkcja_modul <- function(x) abs(x)

oX <- seq(-1, 1, length.out = 1000)
oY <- funkcja_modul(oX)
par(mfrow = c(4, 5), mar = c(2, 2, 3, 1))

for (stopien in 1:20) {
  wezly_x <- seq(-1, 1, length.out = stopien + 1)
  wezly_y <- funkcja_modul(wezly_x)
  wspolczynniki <- polyfit(wezly_x, wezly_y, stopien)
  oY_wielomian <- polyval(wspolczynniki, oX)
  plot(oX, oY, type = "l", lty = 2, col = "blue", lwd = 2,
       ylim = c(-0.5, 1.5), 
       main = paste("Stopień n =", stopien))

  lines(oX, oY_wielomian, col = "green", lwd = 2)
  points(wezly_x, wezly_y, col = "red", pch = 16, cex = 1.2)
}

#Zad 4
funkcja <- function(x) {
  1 / (1 + 25 * x^2)
}

oX <-seq(-1, 1, length.out = 1000)
oY <- funkcja(oX)

for (stopien in 1:20) {
  wezly_x <- seq(-1, 1, length.out = stopien + 1)
  wezly_y <- funkcja(wezly_x)
  wspolczynniki <- polyfit(wezly_x, wezly_y, stopien)
  oY_wielomian <- polyval(wspolczynniki, oX)
  plot(oX, oY, type = "l", lty = 2, col = "blue", lwd = 2,
       ylim = c(-1.5, 2.5), 
       main = paste("Stopień n =", stopien))
  lines(oX, oY_wielomian, col = "red", lwd = 2)
  points(wezly_x, wezly_y, col = "green", pch = 16, cex = 1.2)
}



