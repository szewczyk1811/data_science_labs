#Zad 1

#Metoda Eulera
metoda_eulera <- function(f, x0, y0, xn, h) {
  x <- seq(x0, xn, by = h)
  N <- length(x)
  y <- numeric(N)
  y[1] <- y0
  for (i in 1:(N - 1)) {
    y[i+1] <- y[i] + h * f(x[i], y[i])
  }
  return(data.frame(x = x, y = y))
}

#Metoda Heuna
metoda_heuna <- function(f, x0, y0, xn, h) {
  x <- seq(x0, xn, by = h)
  N <- length(x)
  y <- numeric(N)
  y[1] <- y0
  for (i in 1:(N - 1)) {
    x_polowa <- x[i] + h/2
    y_polowa <- y[i] + (h/2) * f(x[i], y[i])
    
    y[i+1] <- y[i] + h * f(x_polowa, y_polowa)
  }
  
  return(data.frame(x = x, y = y))
}

#Metoda Rungego-Kutty
metoda_rk <- function(f, x0, y0, xn, h) {
  x <- seq(x0, xn, by = h)
  N <- length(x)
  y <- numeric(N)
  y[1] <- y0
  
  for (i in 1:(N - 1)) {
    k1 <- h * f(x[i], y[i])
    k2 <- h * f(x[i] + h/2, y[i] + 1/2 * k1)
    k3 <- h * f(x[i] + h/2, y[i] + 1/2 * k2)
    k4 <- h * f(x[i] + h, y[i] + k3)
    y[i+1] <- y[i] + (1/6) * (k1 + 2*k2 + 2*k3 + k4)
  }
  
  return(data.frame(x = x, y = y))
}

f_st1 <- function(x, y) 1 
f_st2 <- function(x, y) 2*x
f_st3 <- function(x, y) 3*x^2
f_st4 <- function(x, y) 4*x^3
f_st5 <- function(x, y) 5*x^4

x0 <- 0
y0 <- 0
xn <- 1
h <- 0.5

blad_euler_1 <- abs(tail(metoda_eulera(f_st1, x0, y0, xn, h)$y, 1) - 1^1)
blad_euler_2 <- abs(tail(metoda_eulera(f_st2, x0, y0, xn, h)$y, 1) - 1^2)

blad_heun_2  <- abs(tail(metoda_heuna(f_st2, x0, y0, xn, h)$y, 1) - 1^2)
blad_heun_3  <- abs(tail(metoda_heuna(f_st3, x0, y0, xn, h)$y, 1) - 1^3)

blad_rk_4   <- abs(tail(metoda_rk(f_st4, x0, y0, xn, h)$y, 1) - 1^4)
blad_rk_5   <- abs(tail(metoda_rk(f_st5, x0, y0, xn, h)$y, 1) - 1^5)

tabela_bledow <- data.frame(
  Metoda = c("Euler", "Euler", "Heun", "Heun", "Runge-Kutta", "Runge-Kutta"),
  Stopien_Wielomianu = c(1, 2, 2, 3, 4, 5),
  Blad_Bezwzgledny = c(blad_euler_1, blad_euler_2, 
                       blad_heun_2, blad_heun_3, 
                       blad_rk_4, blad_rk_5)
)
tabela_bledow

#Zad 2
ekstrapolacja_richardsona <- function(y1, y2, p) {
  y_R <- (2^p * y2 - y1) / (2^p - 1)
  return(y_R)
}

h_pol <- h / 2


#Test metody Eulera
y_euler_1 <- metoda_eulera(f_st2, x0, y0, xn, h)$y
y_euler_pelny <- metoda_eulera(f_st2, x0, y0, xn, h_pol)$y

y_euler_2 <- y_euler_pelny[seq(1, length(y_euler_pelny), by = 2)]
y_euler_R <- ekstrapolacja_richardsona(y_euler_1, y_euler_2, p = 1)


#Test metody Heuna
y_heun_1 <- metoda_heuna(f_st3, x0, y0, xn, h)$y
y_heun_pelny <- metoda_heuna(f_st3, x0, y0, xn, h_pol)$y
y_heun_2 <- y_heun_pelny[seq(1, length(y_heun_pelny), by = 2)]
y_heun_R <- ekstrapolacja_richardsona(y_heun_1, y_heun_2, p = 2)


#Test metody RK
y_rk_1 <- metoda_rk(f_st5, x0, y0, xn, h)$y
y_rk_pelny <- metoda_rk(f_st5, x0, y0, xn, h_pol)$y

y_rk_2 <- y_rk_pelny[seq(1, length(y_rk_pelny), by = 2)]
y_rk_R <- ekstrapolacja_richardsona(y_rk_1, y_rk_2, p = 4)


tabela_richardson <- data.frame(
  Metoda = c("Euler (p=1 do p=2)", "Heun (p=2 do p=3)", "RK4 (p=4 do p=5)"),
  Testowy_Wielomian = c("x^2", "x^3", "x^5"),
  Blad_Przed_Ekstrapolacja = c(
    abs(tail(y_euler_1, 1) - 1^2),
    abs(tail(y_heun_1, 1) - 1^3),
    abs(tail(y_rk_1, 1) - 1^5)
  ),
  Blad_Po_Ekstrapolacji = c(
    abs(tail(y_euler_R, 1) - 1^2),
    abs(tail(y_heun_R, 1) - 1^3),
    abs(tail(y_rk_R, 1) - 1^5)
  )
)
tabela_richardson

#Zad 3
f_test <- function(x, y) y
dokladne_rozwiazanie <- exp(1)
x0 <- 0
y0 <- 1
xn <- 1
h <- 0.1
h_pol <- h / 2

#Metoda Eulera
y_euler_1 <- metoda_eulera(f_test, x0, y0, xn, h)$y
y_euler_pelny <- metoda_eulera(f_test, x0, y0, xn, h_pol)$y
y_euler_2 <- y_euler_pelny[seq(1, length(y_euler_pelny), by = 2)]

oszacowany_blad_euler <- abs(y_euler_2 - y_euler_1) / (2^1 - 1)
prawdziwy_blad_euler <- abs(dokladne_rozwiazanie - tail(y_euler_2, 1))


#Metoda Heuna
y_heun_1 <- metoda_heuna(f_test, x0, y0, xn, h)$y
y_heun_pelny <- metoda_heuna(f_test, x0, y0, xn, h_pol)$y
y_heun_2 <- y_heun_pelny[seq(1, length(y_heun_pelny), by = 2)]

oszacowany_blad_heun <- abs(y_heun_2 - y_heun_1) / (2^2 - 1)
prawdziwy_blad_heun <- abs(dokladne_rozwiazanie - tail(y_heun_2, 1))


#Metoda RK
y_rk_1 <- metoda_rk(f_test, x0, y0, xn, h)$y
y_rk_pelny <- metoda_rk(f_test, x0, y0, xn, h_pol)$y
y_rk_2 <- y_rk_pelny[seq(1, length(y_rk_pelny), by = 2)]

oszacowany_blad_rk <- abs(y_rk_2 - y_rk_1) / (2^4 - 1)
prawdziwy_blad_rk <- abs(dokladne_rozwiazanie - tail(y_rk_2, 1))


tabela_zad3 <- data.frame(
  Metoda = c("Euler (p=1)", "Heun (p=2)", "RK4 (p=4)"),
  Oszacowany_Blad = c(
    tail(oszacowany_blad_euler, 1), 
    tail(oszacowany_blad_heun, 1), 
    tail(oszacowany_blad_rk, 1)
  ),
  Prawdziwy_Blad = c(
    prawdziwy_blad_euler, 
    prawdziwy_blad_heun, 
    prawdziwy_blad_rk
  )
)
tabela_zad3$Roznica_Bledow <- abs(tabela_zad3$Oszacowany_Blad - tabela_zad3$Prawdziwy_Blad)

tabela_zad3

#Zad 4

metoda_rk_uklad <- function(f, t0, stan_poczatkowy, tn, h) {
  t <- seq(t0, tn, by = h)
  N <- length(t)
  stany <- matrix(0, nrow = N, ncol = length(stan_poczatkowy))
  stany[1, ] <- stan_poczatkowy
  
  for (i in 1:(N - 1)) {
    obecny_stan <- stany[i, ]
    k1 <- h * f(t[i], obecny_stan)
    k2 <- h * f(t[i] + h/2, obecny_stan + 1/2 * k1)
    k3 <- h * f(t[i] + h/2, obecny_stan + 1/2 * k2)
    k4 <- h * f(t[i] + h, obecny_stan + k3)
    stany[i+1, ] <- obecny_stan + (1/6) * (k1 + 2*k2 + 2*k3 + k4)
  }
  return(data.frame(Czas = t, X = stany[,1], Y = stany[,2], Z = stany[,3]))
}

uklad_lorenza <- function(t, stan) {
  x <- stan[1]
  y <- stan[2]
  z <- stan[3]
  
  sigma <- 10
  r <- 28
  b <- 2

  dx <- sigma * (y - x)
  dy <- -x * z + r * x - y
  dz <- x * y - b * z
  
  return(c(dx, dy, dz))
}

t0 <- 0
tn <- 50 
h <- 0.01
stan_poczatkowy <- c(1, 1, 1)

wyniki_lorenz <- metoda_rk_uklad(uklad_lorenza, t0, stan_poczatkowy, tn, h)

head(wyniki_lorenz)

par(mfrow = c(1, 2))

plot(wyniki_lorenz$X, wyniki_lorenz$Z, type = "l", col = "blue", 
      xlab = "x", ylab = "z")

plot(wyniki_lorenz$X, wyniki_lorenz$Y, type = "l", col = "red", 
     xlab = "x", ylab = "y")


