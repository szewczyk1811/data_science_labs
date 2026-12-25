#Zad 2
#definicja funkcji hazardu z wyznaczonego wzoru
HF <- function(x,alfa,lambda) {
  alfa*(lambda^alfa)*x^(alfa-1)*exp((lambda*x)^alfa)
}
x <- seq(0.01, 4, length.out=500)

alfa_rosnace <- 1.4
alfa_wanna <- 0.5
lambda <- 1

h_ros <- HF(x, alfa_rosnace,lambda)
h_wan <- HF(x, alfa_wanna,lambda)

plot(x, h_ros, type="l", col="blue", lwd=2, xlim=c(0, 4), ylim = c(0,30))
lines(x, h_wan, type="l", col="red", lwd=2)
legend("topright", legend = c("Rosnąca", "Wannowa"),
       col=c("blue", "red"),
       lwd=2)

#Zad 3
#funkcja generująca próbę z rozkładu EP metodą odwracania dystrybuanty czyli to wyznaczenie S(t)
#za pomoca F(x) i wyliczenie t
gen <- function(n, alfa, lambda){
  x <- runif(n)
  x_exp<-(1/lambda)*(log(1-log(1-x)))^(1/alfa)
  x_exp
}

gen(10,1.5,1)

#Zad 4
alfa1=1.4
alfa2=0.5
lambda=1
n1=50
n2=100

#gestośc
f_EP <- function(x, alfa, lambda){
  alfa*lambda^alfa*x^(alfa-1)*exp((lambda*x)^alfa + 1 - exp((lambda*x)^alfa)) #h i S
}

x11<-gen(n1,alfa1,lambda)
x12<-gen(n1,alfa2,lambda)
x21<-gen(n2,alfa1,lambda)
x22<-gen(n2,alfa2,lambda)
par(mfrow=c(2,2))

hist(x11, col="red", probability = TRUE)
lines(x, f_EP(x,alfa1,lambda))
hist(x12, col="blue",probability = TRUE)
lines(x, f_EP(x,alfa2,lambda))
hist(x21, col="green",probability = TRUE)
lines(x, f_EP(x,alfa1,lambda))
hist(x22, col="yellow",probability = TRUE)
lines(x, f_EP(x,alfa2,lambda))

#Zad 5
kwantyl_teor<-function(p, alfa, lambda){
  (1/lambda)*(log(1-log(1-p)))^(1/alfa)
}
oblicz_statystyki <- function(n, alfa, lambda) {
  probka <- gen(n, alfa, lambda)
  data.frame(n = n, alfa = alfa, lambda = lambda,
    srednia = round(mean(probka), 4),
    odchylenie = round(sd(probka), 4),
    minimum = round(min(probka), 4),
    maksimum = round(max(probka), 4),
    rozstep = round(max(probka) - min(probka), 4),
    Q1_empiryczny = round(quantile(probka, 0.25, names = FALSE), 4),
    Q1_teoretyczny = round(kwantyl_teor(0.25, alfa, lambda), 4),
    Mediana_empiryczna = round(median(probka), 4),
    Mediana_teoretyczna = round(kwantyl_teor(0.5, alfa, lambda), 4),
    Q3_empiryczny = round(quantile(probka, 0.75, names = FALSE), 4),
    Q3_teoretyczny = round(kwantyl_teor(0.75, alfa, lambda), 4)
  )
}

tabela_wynikow <- rbind(
  oblicz_statystyki(n = n1, alfa = alfa1, lambda = 1),
  oblicz_statystyki(n = n2, alfa = alfa1, lambda = 1),
  oblicz_statystyki(n = n1, alfa = alfa2, lambda = 1),
  oblicz_statystyki(n = n2, alfa = alfa2, lambda = 1)
)

print(tabela_wynikow)
