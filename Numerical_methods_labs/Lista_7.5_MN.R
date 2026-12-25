#Zad 1
metoda_bisekcji <- function(F_funkcja, a, b, tol = 1e-6, max_krokow = 100) {
  if (F_funkcja(a) * F_funkcja(b) >= 0) {
    stop("Funkcja musi mieć różne znaki na końcach przedziału [a, b]")
  }
  
  for (i in 1:max_krokow) {
    c <- (a + b) / 2
    if (abs(F_funkcja(c)) < tol || (b - a) / 2 < tol) {
      return(c)
    }
    if (F_funkcja(a) * F_funkcja(c) < 0) {
      b <- c
    } else {
      a <- c
    }
  }
  warning("Osiągnięto zadany limit kroków przed uzyskaniem docelowej dokładności.")
  return((a + b) / 2)
}

funkcja_test <- function(x) x^2 - 4
a_test <- 0 
b_test <- 5

wynik_bisekcji <- metoda_bisekcji(funkcja_test, a_test, b_test, tol = 1e-6)
wynik_bisekcji
abs(wynik_bisekcji - 2)

#Zad 2
metoda_newtona <- function(F_funkcja, F_pochodna, x0, tol = 1e-6, max_krokow = 100) {
  x <- x0
  for (i in 1:max_krokow) {
    if (abs(F_funkcja(x)) < tol) {
      return(x)
    }
    if (F_pochodna(x) == 0) {
      stop("Pochodna równa zero, metoda Newtona zawodzi w tym punkcie.")
    }
    x_nowe <- x - F_funkcja(x) / F_pochodna(x)
    x <- x_nowe
  }
  warning("Osiągnięto zadany limit kroków przed uzyskaniem docelowej dokładności.")
  return(x)
}

pochodna_test <- function(x) 2 * x
x0_test <- 5

wynik_newtona <- metoda_newtona(funkcja_test, pochodna_test, x0_test, tol = 1e-6)
wynik_newtona
abs(wynik_newtona - 2)

#Zad 3
funkcja_test_zad3 <- function(x) x^3 - 8
pochodna_test_zad3 <- function(x) 3 * x^2
rozwiazanie_dokladne <- 2

a_test <- 0
b_test <- 3
wynik_bisekcji <- metoda_bisekcji(funkcja_test_zad3, a_test, b_test, tol = 1e-6)

x0_test <- 3
wynik_newtona <- metoda_newtona(funkcja_test_zad3, pochodna_test_zad3, x0_test, tol = 1e-6)

tabela_zad3 <- data.frame(
  Metoda = c("Bisekcja", "Newton"),
  Wynik_Obliczony = c(wynik_bisekcji, wynik_newtona),
  Blad_Bezwzgledny = c(abs(wynik_bisekcji - rozwiazanie_dokladne),
                       abs(wynik_newtona - rozwiazanie_dokladne))
)
tabela_zad3



#Zad 4

funkcja_zad4 <- function(x) log(x) - x/6

pochodna_zad4 <- function(x) 1/x - 1/6

pierwszy_pierwiastek_bis <- metoda_bisekcji(funkcja_zad4, 1, 3, tol = 1e-6)
pierwszy_pierwiastek_newton <- metoda_newtona(funkcja_zad4, pochodna_zad4, 1, tol = 1e-6)
pierwszy_pierwiastek_bis
pierwszy_pierwiastek_newton

drugi_pierwiastek_bis <- metoda_bisekcji(funkcja_zad4, 10, 20, tol = 1e-6)
drugi_pierwiastek_newton <- metoda_newtona(funkcja_zad4, pochodna_zad4, 20, tol = 1e-6)
drugi_pierwiastek_bis
drugi_pierwiastek_newton