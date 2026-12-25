#Zad 1
library(survival)
time_low <- c(28, 89, 175, 195, 309, 377, 393, 421, 447, 462, 709, 744, 770, 1106, 1206)
#brak plusa oznacza zgon czyli status 1
status_low <- c(1, 1, 1, 1, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0)
group_low <- rep("Niski", length(time_low))

time_high <- c(34, 88, 137, 199, 280, 291, 299, 300, 309, 351, 358, 369, 369, 370, 375, 382, 392, 429, 451, 1119)
status_high <- c(1, 1, 1, 1, 1, 1, 0, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 1, 0)
group_high <- rep("Wysoki", length(time_high))

dane <- data.frame(
  time = c(time_low, time_high),
  status = c(status_low, status_high),
  grupa = factor(c(group_low, group_high), levels = c("Niski", "Wysoki"))
)

km_grupy <- survfit(Surv(time, status) ~ grupa, data = dane)
km_ogolem <- survfit(Surv(time, status) ~ 1, data = dane)

plot(km_grupy, 
     col = c("blue", "red"), 
     lwd = 2, mark.time = TRUE)
legend("topright", 
       legend = c("Niski stopień", "Wysoki stopień"), 
       col = c("blue", "red"), lwd = 2, bty = "n")

plot(km_ogolem, 
     col = "black", 
     lwd = 2, mark.time = TRUE)

#Zad 2
#survdiff-rho-testy FH
#rho=0 - test log-rank (wszystkie chwile tak samo ważne)
#rho=1 - modyfikacja Peto & Peto
#rho=2 - jeszcze mocniej wzmacnia początek
#Im większe rho tym większa waga wczesnych zdarzeń
test_rho0 <- survdiff(Surv(time, status) ~ grupa, data = dane, rho = 0)
print("Test z rho = 0:")
print(test_rho0)

test_rho1 <- survdiff(Surv(time, status) ~ grupa, data = dane, rho = 1)
print("Test z rho = 1:")
print(test_rho1)

test_rho2 <- survdiff(Surv(time, status) ~ grupa, data = dane, rho = 2)
print("Test z rho = 2:")
print(test_rho2)

#Zad 3
library(coin)

test_lr <- logrank_test(Surv(time, status) ~ grupa, data = dane, 
                        type = "logrank")

test_gb <- logrank_test(Surv(time, status) ~ grupa, data = dane, 
                        type = "Gehan-Breslow")

test_tw <- logrank_test(Surv(time, status) ~ grupa, data = dane, 
                        type = "Tarone-Ware")

test_pp <- logrank_test(Surv(time, status) ~ grupa, data = dane, 
                        type = "Peto-Peto")

test_fh11 <- logrank_test(Surv(time, status) ~ grupa, data = dane, 
                          type = "Fleming-Harrington", rho = 1, gamma = 1)
test_fh11
test_gb
test_lr
test_pp
test_tw

#Zad 4


t <- km_ogolem$time
S <- km_ogolem$surv
Y <- km_ogolem$n.risk


#dzielimy wagi przez ich wartość maksymalną
#żeby móc wrzucić je na jedną oś Y (od 0 do 1)

w_lr <- rep(1, length(t))                     # Log-rank: stała waga 1
w_gb <- Y / max(Y)                            # Gehan-Breslow: waga to liczba narażonych Y
w_tw <- sqrt(Y) / max(sqrt(Y))                # Tarone-Ware: pierwiastek z Y
w_peto <- S                                   # Peto-Peto / FH(rho=1): waga to S(t)
w_fh2 <- S^2                                  # FH(rho=2): kwadrat S(t)
w_fh11 <- (S * (1 - S)) / max(S * (1 - S))    # FH(rho=1, gamma=1): S(t) * (1-S(t))

plot(t, w_lr, type = "s", col = "black", lwd = 2, ylim = c(0, 1.1),
     main = "Kształt funkcji wagowych w czasie",
     xlab = "Czas do progresji [dni]", ylab = "Znormalizowana waga")

lines(t, w_gb, type = "s", col = "blue", lwd = 2)
lines(t, w_tw, type = "s", col = "lightblue", lwd = 2, lty = 2)
lines(t, w_peto, type = "s", col = "green", lwd = 2)
lines(t, w_fh2, type = "s", col = "darkgreen", lwd = 2)
lines(t, w_fh11, type = "s", col = "red", lwd = 2)

legend("topright", 
       legend = c("Log-rank (stała)", 
                  "Gehan-Breslow (Y)", 
                  "Tarone-Ware (sqrt(Y))", 
                  "FH rho=1 / Peto-Peto (S)", 
                  "FH rho=2 (S^2)", 
                  "FH rho=1, gamma=1 ( Środek )"), 
       col = c("black", "blue", "lightblue", "green", "darkgreen", "red"), 
       lwd = 2, lty = c(1, 1, 2, 1, 1, 1), bty = "n", cex = 0.8)

#Zad 5
#Wniosek:
#Ze względu na to, że różnice między grupami ujawniają się dopiero w środkowej
#fazie badania (po ok. 300 dniach), najodpowiedniejszym wyborem jest test
#Fleminga-Harringtona z parametrami rho = 1 i gamma = 1, który nadaje największą
#wagę właśnie zdarzeniom ze środka okresu obserwacji.
#Wyniki tych testów wskazują na odrzucenie hipotezy zerowej
#Czas do progresji choroby nie jest jednorodny – pacjentki z wysokim 
#stopniem zaawansowania nowotworu istotnie szybciej doświadczają progresji choroby

#Ważne: testu nie wybiera się "pod najmniejsze p-value", bo to sztucznie 
#pompuje błąd I rodzaju. Test dobieramy zawsze pod kształt wykresu KM 
#(patrzymy, w którym momencie krzywe się rozchodzą).

