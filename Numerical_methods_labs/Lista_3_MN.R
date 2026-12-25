#Zad 1
library(pracma)
funkcja_modul <- function(x) abs(x)

oX <- seq(-1, 1, length.out = 1000)
oY <- funkcja_modul(oX)
x_dane <- seq(-1, 1, length.out = 200)
y_dane <- funkcja_modul(x_dane)
par(mfrow = c(4, 5), mar = c(2, 2, 3, 1))

for (stopien in 1:20) {
  wspolczynniki <- polyfit(x_dane, y_dane, stopien)
  oY_apro <- polyval(wspolczynniki, oX)

  plot(oX, oY, type = "l", lty = 1, col = "blue", lwd = 3,
       ylim = c(-0.2, 1.2), 
       main = paste("Stopień n =", stopien))
  lines(oX, oY_apro, col = "red", lwd = 2, lty = 2)
}

#Zad 2

library(pracma)
funkcja <- function(x) {
  1 / (1 + 25 * x^2)
}
oX <- seq(-1, 1, length.out = 1000)
oY <- funkcja(oX)

x_dane <- seq(-1, 1, length.out = 200)
y_dane <- funkcja(x_dane)

for (stopien in 1:20) {
  wspolczynniki <- polyfit(x_dane, y_dane, stopien)
  oY_apro <- polyval(wspolczynniki, oX)
  
  plot(oX, oY, type = "l", lty = 1, col = "blue", lwd = 3,
       ylim = c(-0.2, 1.2), 
       main = paste("Stopień n =", stopien))

  lines(oX, oY_apro, col = "red", lwd = 2, lty = 2)
}

#Zad 3

funkcja_modul <- function(x) abs(x)

oX <- seq(-1, 1, length.out = 1000)
oY <- funkcja_modul(oX)

for (liczba_wezlow in 3:20) {

  wezly_x <- seq(-1, 1, length.out = liczba_wezlow)
  wezly_y <- funkcja_modul(wezly_x)
  oY_splajn <- cubicspline(wezly_x, wezly_y, xi = oX)

  plot(oX, oY, type = "l", lty = 1, col = "blue", lwd = 3,
       ylim = c(-0.2, 1.2), 
       main = paste("Węzły:", liczba_wezlow))
  lines(oX, oY_splajn, col = "red", lwd = 2, lty = 2)
  points(wezly_x, wezly_y, col = "green", pch = 16, cex = 1.2)
}

#Zad 4
funkcja4 <- function(x) {
  1 / (1 + 25 * x^2)
}

oX <- seq(-1, 1, length.out = 1000)
oY <- funkcja4(oX)

for (liczba_wezlow in 3:20) {
  wezly_x <- seq(-1, 1, length.out = liczba_wezlow)
  wezly_y <- funkcja4(wezly_x)
  oY_splajn <- cubicspline(wezly_x, wezly_y, xi = oX)
  plot(oX, oY, type = "l", lty = 1, col = "blue", lwd = 3,
       ylim = c(-0.2, 1.2), 
       main = paste("Węzły:", liczba_wezlow))
  lines(oX, oY_splajn, col = "red", lwd = 2, lty = 2)
  points(wezly_x, wezly_y, col = "green", pch = 16, cex = 1.2)
}

#Zad 5
par(mfrow = c(1, 2))
funkcja_w <- function(x) {
  40 + 10*x + 5*x^2 + 3*x^3 + 2*x^4 + x^5 + x^6
}

punkty_x <- 1:7
punkty_y <- funkcja_w(punkty_x)
oX <- seq(1, 7, length.out = 1000)
oY <- funkcja_w(oX)
wspolczynniki <- polyfit(punkty_x, punkty_y, 6)
oY_wyliczone <- polyval(wspolczynniki, oX)
plot(oX, oY, type = "l", col = "blue", lwd = 6, 
     xlab = "Oś X", ylab = "Oś Y", main = "Aproksymacja dla 7 punktow")

lines(oX, oY_wyliczone, col = "green", lwd = 3, lty = 2)

points(punkty_x, punkty_y, col = "red", pch = 16, cex = 1.5)


punkty_x_20 <- seq(1, 7, length.out = 20)
punkty_y_20 <- funkcja_w(punkty_x_20)

wspolczynniki_20 <- polyfit(punkty_x_20, punkty_y_20, 6)
oY_wyliczone_20 <- polyval(wspolczynniki_20, oX)

plot(oX, oY, type = "l", col = "blue", lwd = 6, 
     xlab = "Oś X", ylab = "Oś Y", main = "Aproksymacja dla 20 punktów")
lines(oX, oY_wyliczone_20, col = "green", lwd = 3, lty = 2)
points(punkty_x_20, punkty_y_20, col = "red", pch = 16, cex = 1)

# ODP.:
# Nie, zwiększenie liczby pnuktów kratowych na tym przedziale nie poprawi wyniku. 
# Oryginalna funkcja jest wielomianem 6. stopnia. Do idealnego odtworzenia takiego 
# wielomianu wystarczy dokladnie 7 punktów (n+1). Skoro podalismy algorytmowi te 7 punktów, 
# znalazł on rozwiązanie bezbłędne (bład wynosi zero). 


