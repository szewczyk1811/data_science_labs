#Zad 1
gauss <- function(A, b) {
  n <- nrow(A)

  if (ncol(A) != n || length(b) != n) {
    stop("Błąd: Macierz A musi być kwadratowa, a wektor b musi odpowiadać jej wymiarom.")
  }
  
  for (k in 1:(n - 1)) {
    if (A[k, k] == 0) {
      stop(paste("Błąd obliczeń: Wykryto zero na głównej przekątnej w wierszu", k, "- skrypt nie potrafi zamieniać równań miejscami."))
    }
    
    for (i in (k + 1):n) {
      mnoznik <- A[i, k] / A[k, k]
      A[i, k:n] <- A[i, k:n] - mnoznik * A[k, k:n]
      b[i] <- b[i] - mnoznik * b[k]
    }
  }
  if (A[n, n] == 0) {
    stop("Błąd: Ostatni element na przekątnej u_nn wynosi 0. Układ osobliwy.")
  }
  x <- numeric(n)
  x[n] <- b[n] / A[n, n]
  for (i in (n - 1):1) {
    suma_podstawien <- sum(A[i, (i + 1):n] * x[(i + 1):n])
    x[i] <- (b[i] - suma_podstawien) / A[i, i]
  }
  
  return(x)
}

A_test <- matrix(c(4, 1, 
                   1, 3), 
                 nrow = 2, byrow = TRUE)
b_test <- c(5, 4)

gauss(A_test, b_test)

solve(A_test, b_test)

#Zad 2
jacobi <- function(A, b, tol = 1e-6, max_iter = 1000) {
  n <- nrow(A)

  if (ncol(A) != n || length(b) != n) {
    stop("Błąd: Niezgodne wymiary macierzy A i wektora b.")
  }
  
  if (any(diag(A) == 0)) {
    stop("Błąd: Natrafiono na 0 na głównej przekątnej. Nie można wykonać dzielenia.")
  }
  x_stare <- rep(0, n)
  x_nowe <- rep(0, n)

  for (iter in 1:max_iter) {
    for (i in 1:n) {

      suma_poza_przekatna <- sum(A[i, -i] * x_stare[-i])
      x_nowe[i] <- (b[i] - suma_poza_przekatna) / A[i, i]
    }
    if (max(abs(x_nowe - x_stare)) < tol) {
      cat(paste("Algorytm osiągnął zadaną dokładność po", iter, "iteracjach.\n"))
      return(x_nowe)
    }

    x_stare <- x_nowe
  }

  warning("Nie osiągnięto zbieżności w podanym limicie iteracji.")
  return(x_nowe)
}

A_test2 <- matrix(c(15,  3, -3, 
                    1,  4,  1, 
                    2, -2,  8), 
                  nrow = 3, byrow = TRUE)

b_test2 <- c(10, 14, 5)

jacobi(A_test2, b_test2)
solve(A_test2, b_test2)

#Zad 3

n <- 10  
C_macierz <- matrix(runif(n * n, min = -10, max = 10), nrow = n)

diag(C_macierz) <- rowSums(abs(C_macierz)) + 5 

x_dokladne <- rep(1, n)

c_wektor <- as.vector(C_macierz %*% x_dokladne)

oblicz_norme_euklidesowa <- function(x_wyliczone) {
  wektor_reszt <- (C_macierz %*% x_wyliczone) - c_wektor
  sqrt(sum(wektor_reszt^2))
}


wynik_solve <- solve(C_macierz, c_wektor)
wynik_gauss <- gauss(C_macierz, c_wektor)

iter_n <- n
iter_n2 <- n^2
iter_n3 <- n^3
wynik_jac_n  <- jacobi(C_macierz, c_wektor, tol = 0, max_iter = iter_n)
wynik_jac_n2 <- jacobi(C_macierz, c_wektor, tol = 0, max_iter = iter_n2)
wynik_jac_n3 <- jacobi(C_macierz, c_wektor, tol = 0, max_iter = iter_n3)


podsumowanie <- data.frame(
  Metoda_Obliczen = c("Funkcja wbudowana", 
                      "Funkcja Gauss", 
                      paste0("Jacobi (n = ", iter_n, " iteracji)"), 
                      paste0("Jacobi (n^2 = ", iter_n2, " iteracji)"), 
                      paste0("Jacobi (n^3 = ", iter_n3, " iteracji)")),
  Blad_Euklidesowy = c(oblicz_norme_euklidesowa(wynik_solve), 
                       oblicz_norme_euklidesowa(wynik_gauss), 
                       oblicz_norme_euklidesowa(wynik_jac_n), 
                       oblicz_norme_euklidesowa(wynik_jac_n2), 
                       oblicz_norme_euklidesowa(wynik_jac_n3))
)
podsumowanie