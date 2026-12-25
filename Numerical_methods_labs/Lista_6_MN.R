#Zad 1
calka_trapezy <- function(f, a, b, n) {
  h <- (b - a) / n
  x <- seq(a, b, by = h)
  y <- f(x)
  wynik <- (h / 2) * (y[1] + 2 * sum(y[2:n]) + y[n+1])
  return(wynik)
}

wielomian_st1 <- function(x) x
wielomian_st2 <- function(x) x^2

wynik_st1 <- calka_trapezy(wielomian_st1, 0, 1, 3)
wynik_st2 <- calka_trapezy(wielomian_st2, 0, 1, 3)

blad_st1 <- abs(wynik_st1 - 0.5)
blad_st2 <- abs(wynik_st2 - (1/3))
blad_st1
blad_st2

#Zad 2
calka_parabole <- function(f, a, b, n) {
  if (n %% 2 != 0) {
    stop("Liczba podprzedziałów w metodzie parabol musi być parzysta.")
  }
  
  h <- (b - a) / n
  x <- seq(a, b, by = h)
  y <- f(x)
  
  suma <- sum(y[seq(2, n, by = 2)])
  
  suma_2 <- 0
  if (n > 2) {
    suma_2 <- sum(y[seq(3, n - 1, by = 2)])
  }
  
  wynik <- (h / 3) * (y[1] + 4 * suma + 2 * suma_2 + y[n+1])
  return(wynik)
}

wielomian_st1 <- function(x) x
wielomian_st2 <- function(x) x^2 
wielomian_st3 <- function(x) x^3
wielomian_st4 <- function(x) x^4

n_test <- 2

blad_st21 <- abs(calka_parabole(wielomian_st1, 0, 1, n_test) - (1/2))
blad_st22 <- abs(calka_parabole(wielomian_st2, 0, 1, n_test) - (1/3))
blad_st23 <- abs(calka_parabole(wielomian_st3, 0, 1, n_test) - (1/4))
blad_st24 <- abs(calka_parabole(wielomian_st4, 0, 1, n_test) - (1/5))
blad_st21
blad_st22
blad_st23
blad_st24

#Zad 3
calka_romberg <- function(f, a, b, k) {
  R <- matrix(0, nrow = k, ncol = k)

  for (i in 1:k) {
    n <- 2^(i - 1)
    h <- (b - a) / n
    x <- seq(a, b, by = h)
    y <- f(x)
    
    if (n == 1) {
      R[i, 1] <- (h / 2) * (y[1] + y[2])
    } else {
      R[i, 1] <- (h / 2) * (y[1] + 2 * sum(y[2:n]) + y[n+1])
    }
  }
  
  if (k > 1) {
    for (m in 2:k) {
      for (i in m:k) {
        R[i, m] <- R[i, m-1] + (R[i, m-1] - R[i-1, m-1]) / (4^(m-1) - 1)
      }
    }
  }
  return(R[k, k])
}

wielomian_st1 <- function(x) x
wielomian_st2 <- function(x) x^2 
wielomian_st3 <- function(x) x^3
wielomian_st4 <- function(x) x^4
wielomian_st5 <- function(x) x^5
wielomian_st6 <- function(x) x^6

k_test <- 3

blad_st31 <- abs(calka_romberg(wielomian_st1, 0, 1, k_test) - (1/2))
blad_st32 <- abs(calka_romberg(wielomian_st2, 0, 1, k_test) - (1/3))
blad_st33 <- abs(calka_romberg(wielomian_st3, 0, 1, k_test) - (1/4))
blad_st34 <- abs(calka_romberg(wielomian_st4, 0, 1, k_test) - (1/5))
blad_st35 <- abs(calka_romberg(wielomian_st5, 0, 1, k_test) - (1/6))
blad_st36 <- abs(calka_romberg(wielomian_st6, 0, 1, k_test) - (1/7))

blad_st31
blad_st32
blad_st33
blad_st34
blad_st35
blad_st36

#Zad 4

f_test <- function(x) exp(x)

calka_dokladna <- exp(1) - 1  

a <- 0
b <- 1
k <- 3 
R <- matrix(0, nrow = k, ncol = k)

for (i in 1:k) {
  n <- 2^(i - 1)
  h <- (b - a) / n
  x <- seq(a, b, by = h)
  y <- f_test(x)
  
  if (n == 1) {
    R[i, 1] <- (h / 2) * (y[1] + y[2])
  } else {
    R[i, 1] <- (h / 2) * (y[1] + 2 * sum(y[2:n]) + y[n+1])
  }
}

for (m in 2:k) {
  for (i in m:k) {
    lepszy_wynik <- R[i, m-1]
    gorszy_wynik <- R[i-1, m-1]
    oszacowany_blad <- (lepszy_wynik - gorszy_wynik) / (4^(m-1) - 1)
    R[i, m] <- lepszy_wynik + oszacowany_blad
    blad <- calka_dokladna - lepszy_wynik
    print(paste("Kolumna:", m, "Wiersz:", i))
    print(paste("prawdziwy błąd:", blad))
    print(paste("oszcowany błąd:", oszacowany_blad))
    print(paste("różnica:", abs(blad - oszacowany_blad)))
  }
}

#Zad 5
calka_romberg2 <- function(f, a, b, tol = 1e-6, max_iter = 20) {
  R <- matrix(0, nrow = max_iter, ncol = max_iter)
  for (i in 1:max_iter) {
    n <- 2^(i - 1)
    h <- (b - a) / n
    x <- seq(a, b, by = h)
    y <- f(x)
    
    if (n == 1) {
      R[i, 1] <- (h / 2) * (y[1] + y[2])
    } else {
      R[i, 1] <- (h / 2) * (y[1] + 2 * sum(y[2:n]) + y[n+1])
    }

    if (i > 1) {
      for (m in 2:i) {
        R[i, m] <- R[i, m-1] + (R[i, m-1] - R[i-1, m-1]) / (4^(m-1) - 1)
      }
      blad_wzgledny <- abs(R[i, i] - R[i-1, i-1])
      
      if (blad_wzgledny < tol) {
        print(paste("Metoda Romberga osiągnęła zadaną dokładność po ", i," iteracjach"))
        return(R[i, i])
      }
    }
  }
  warning("Nie osiągnięto zadanej dokładności w podanym limicie iteracji.")
  return(R[max_iter, max_iter])
}

funkcja_testowa <- function(x) sin(x)

wynik_wlasny <- calka_romberg2(funkcja_testowa, 0, pi, tol = 1e-8)
wynik_wbudowany <- integrate(funkcja_testowa, lower = 0, upper = pi)$value

print("Dokładny wynik: 2")
print(paste("Wynik metody Romberga:", wynik_wlasny))
print(paste("Wynik wbudowanej funkcji:", wynik_wbudowany))
blad_wlasny <- abs(2 - wynik_wlasny)
blad_wbudowany <- abs(2 - wynik_wbudowany)
blad_wlasny
blad_wbudowany
