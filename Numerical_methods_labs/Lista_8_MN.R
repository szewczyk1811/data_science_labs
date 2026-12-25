#Zad 1
#METODY BEZGRADIENTOWE
#Metoda Hooke'a-Jeevesa
metoda_hooke_jeeves <- function(f, x0, delta = 0.5, epsilon = 1e-5) {
  x <- x0
  n <- length(x)
  b <- diag(n)
  
  while (delta >= epsilon) {
    x_nowe <- x
    poprawa <- FALSE
    
    for (i in 1:n) {
      if (f(x_nowe + delta * b[, i]) < f(x_nowe)) {
        x_nowe <- x_nowe + delta * b[, i]
        poprawa <- TRUE
      } else if (f(x_nowe - delta * b[, i]) < f(x_nowe)) {
        x_nowe <- x_nowe - delta * b[, i]
        poprawa <- TRUE
      }
    }
    
    if (poprawa && f(x_nowe) < f(x)) {
      x <- x_nowe 
    } else {
      delta <- delta / 2 
    }
  }
  return(x)
}

#Metoda sympleksu Neldera-Meada
metoda_nelder_mead <- function(f, x0, a = 0.5, epsilon = 1e-5) {
  n <- length(x0)
  sympleks <- matrix(0, nrow = n + 1, ncol = n)
  sympleks[1, ] <- x0
  for (i in 1:n) {
    wierzcholek <- x0
    wierzcholek[i] <- wierzcholek[i] + a
    sympleks[i + 1, ] <- wierzcholek
  }
  
  for (i in 1:1000) {
    wartosci <- apply(sympleks, 1, f)
    kolejnosc <- order(wartosci)
    sympleks <- sympleks[kolejnosc, ]
    wartosci <- wartosci[kolejnosc]
    odleglosci <- sqrt(rowSums(sweep(sympleks, 2, sympleks[1, ])^2))
    if (max(odleglosci) < epsilon) break
    c <- colMeans(sympleks[1:n, , drop = FALSE])
    x_najgorszy <- sympleks[n + 1, ]
    x_r <- c + (c - x_najgorszy)
    f_r <- f(x_r)
    
    if (f_r < wartosci[1]) {
      x_s <- c + 2 * (c - x_najgorszy)
      if (f(x_s) < f_r) {
        sympleks[n + 1, ] <- x_s
      } else {
        sympleks[n + 1, ] <- x_r
      }
    } else if (wartosci[1] <= f_r && f_r < wartosci[n]) {
      sympleks[n + 1, ] <- x_r
    } else if (wartosci[n] <= f_r && f_r < wartosci[n + 1]) {
      x_z <- c + 0.5 * (c - x_najgorszy)
      if (f(x_z) < f_r) {
        sympleks[n + 1, ] <- x_z
        next
      }
      for (j in 2:(n + 1)) sympleks[j, ] <- sympleks[1, ] + 0.5 * (sympleks[j, ] - sympleks[1, ])
    } else {
      x_w <- c - 0.5 * (c - x_najgorszy)
      if (f(x_w) < wartosci[n + 1]) {
        sympleks[n + 1, ] <- x_w
        next
      }
      for (i in 2:(n + 1)) sympleks[i, ] <- sympleks[1, ] + 0.5 * (sympleks[i, ] - sympleks[1, ])
    }
  }
  return(sympleks[1, ])
}

# 2. METODY GRADIENTOWE
#Metoda najszybszego spadku
metoda_najszybszego_spadku <- function(f, grad_f, x0, epsilon = 1e-5) {
  x <- x0
  for (i in 1:1000) {
    g <- grad_f(x)
    if (sqrt(sum(g^2)) < epsilon) break 
    
    d <- -g 
    
    cel <- function(t) f(x + t * d)
    opt <- optimize(cel, interval = c(0, 10))
    x <- x + opt$minimum * d
  }
  return(x)
}

#Metoda zmiennej metryki
metoda_bfgs <- function(f, grad_f, x0, epsilon = 1e-5) {
  x <- x0
  n <- length(x)
  V <- diag(n) 
  
  for (i in 1:1000) {
    g <- grad_f(x)
    if (sqrt(sum(g^2)) < epsilon) break
    
    d <- as.numeric(-V %*% g)
    
    cel <- function(t) f(x + t * d)
    opt <- optimize(cel, interval = c(0, 10))
    t_opt <- opt$minimum
    
    x_nowe <- x + t_opt * d
    g_nowe <- grad_f(x_nowe)
    
    r <- x_nowe - x
    s <- g_nowe - g
    rs <- as.numeric(t(s) %*% r)
    
    if (rs > 1e-10) { 
      czesc1 <- (1 + as.numeric(t(s) %*% V %*% s) / rs) * (r %*% t(r)) / rs
      czesc2 <- (V %*% s %*% t(r) + r %*% t(s) %*% V) / rs
      V <- V + czesc1 - czesc2
    }
    x <- x_nowe
  }
  return(x)
}

f_a <- function(x) sin(x[1]) + cos(x[2])
grad_a <- function(x) c(cos(x[1]), -sin(x[2]))

f_b <- function(x) (x[1] - 1)^2 + (x[2] + 2)^2 + 3
grad_b <- function(x) c(2 * (x[1] - 1), 2 * (x[2] + 2))

f_c <- function(x) 2 * x[1]^2 - 1.05 * x[1]^4 + (x[1]^6)/6 + x[1]*x[2] + x[2]^2
grad_c <- function(x) c(4 * x[1] - 4.2 * x[1]^3 + x[1]^5 + x[2], x[1] + 2 * x[2])

f_d <- function(x) exp(x[1]) - x[1] + exp(x[2]) - x[2]
grad_d <- function(x) c(exp(x[1]) - 1, exp(x[2]) - 1)

x_start <- c(0.5, 0.5)

cat("Funkcja (a): sin(x) + cos(y)\n")
cat("Hooke-Jeeves:  ", metoda_hooke_jeeves(f_a, x_start), "\n")
cat("Nelder-Mead:   ", metoda_nelder_mead(f_a, x_start), "\n")
cat("Najsz. spadek: ", metoda_najszybszego_spadku(f_a, grad_a, x_start), "\n")
cat("BFGS:          ", metoda_bfgs(f_a, grad_a, x_start), "\n\n")

cat("Funkcja (b): (x-1)^2 + (y+2)^2 + 3\n")
cat("Hooke-Jeeves:  ", metoda_hooke_jeeves(f_b, x_start), "\n")
cat("Nelder-Mead:   ", metoda_nelder_mead(f_b, x_start), "\n")
cat("Najsz. spadek: ", metoda_najszybszego_spadku(f_b, grad_b, x_start), "\n")
cat("BFGS:          ", metoda_bfgs(f_b, grad_b, x_start), "\n\n")

cat("Funkcja (c): 2x^2 - 1.05x^4 + x^6/6 + xy + y^2\n")
cat("Hooke-Jeeves:  ", metoda_hooke_jeeves(f_c, x_start), "\n")
cat("Nelder-Mead:   ", metoda_nelder_mead(f_c, x_start), "\n")
cat("Najsz. spadek: ", metoda_najszybszego_spadku(f_c, grad_c, x_start), "\n")
cat("BFGS:          ", metoda_bfgs(f_c, grad_c, x_start), "\n\n")

cat("Funkcja (d): e^x - x + e^y - y\n")
cat("Hooke-Jeeves:  ", metoda_hooke_jeeves(f_d, x_start), "\n")
cat("Nelder-Mead:   ", metoda_nelder_mead(f_d, x_start), "\n")
cat("Najsz. spadek: ", metoda_najszybszego_spadku(f_d, grad_d, x_start), "\n")
cat("BFGS:          ", metoda_bfgs(f_d, grad_d, x_start), "\n")

#Zad 2
#Wybieram funkcje b
g_ograniczenie <- function(x) x[1]^2 + x[2]^2 - 1
x_zew <- c(2, 2) 
rho_zew <- 1 
for (i in 1:10) {
  f_kara_zew <- function(x) {
    kara <- rho_zew * (max(0, g_ograniczenie(x)))^2
    return(f_b(x) + kara)
  }
  x_zew <- metoda_nelder_mead(f_kara_zew, x_zew)
  rho_zew <- rho_zew * 10
}

cat("Znalezione minimum:", x_zew, "\n")
cat("Odległość punktu od środka układu (promień):", sqrt(x_zew[1]^2 + x_zew[2]^2), "\n")