library(dplyr)
#Zad 2
# Z funkcji przeżycia S(x) wyznaczamy F(x), a następnie przyrównujemy do u ~ U(0,1).
gen <- function(n, alfa, lambda){
  x <- runif(n)
  x_exp<-(1/lambda)*(log(1-log(1-x)))^(1/alfa)
  x_exp
}

#Punkt od ktorego cenzurujemy
q_EP <-function(p, alfa, lambda){
  (1/lambda)*(log(1-log(1-p)))^(1/alfa)
}

#generowanie danych z cenzurowaniem I typu.
#minimum z (rzeczywisty czas przeżycia, stały czas zakończenia badania t0).
gener_t_1 <- function(n, alfa, lambda, t0){
  t_n <- gen(n, alfa, lambda)
  t_obs <- pmin(t_n, t0)
  delta <- as.integer(t_n <= t0)
  return(data.frame(time=t_obs, delta =delta ))
}
#logarytm funkcji wiarogodności (dla cenzurowania I typu)
LogL<-function(par,dane){
#nakładać exp zeby bylo dodatnie
  alfa<-exp(par[1])
  lambda<-exp(par[2])
  #całkowita wielkość próby
  n <- nrow(dane)
  #liczba obserwacji kompletnych(delta 1)
  m <-sum(dane$delta)
  #lnL, gdzie L to mnozenie gestosci do delta i funkcji przezycia do 1-delta
  m*log(alfa)+m*alfa*log(lambda)+(alfa-1)*sum(dane$delta*log(dane$time))+
    sum(dane$delta*(lambda*dane$time)^alfa)+n-sum(exp((lambda*dane$time)^alfa))
}

test<-function(dane){
  #H0:alfa = 1,skoro alfa=exp(),to par[1] musi być 0
  #optymalizujemy tylko lambdę (jedno p) i BFGS
  L0<-tryCatch(optim(par=0,fn=function(par)-LogL(c(0,par),dane),method="BFGS"),error = function(e) NULL)
  #H1:Brak ograniczeń, szukamy obu parametrów. start od (0,0), co daje (alfa=1, lambda=1).
  L1<-tryCatch(optim(par=c(0,0),fn= function(par)-LogL(par,dane),method="BFGS"),error = function(e) NULL)
  #ochrona przed bledem
  if(is.null(L0) || is.null(L1)){
    return(list(stat=NA, p_value=NA))
  }
  #normalnie na odwrot ale mamy minusa przy optim wiec zamieniamy kolejnosc
  g2<-2*(L0$value-L1$value)
  #zabezpieczenie
  g2<-max(g2, 0)
  #rozkład graniczny statystyki g^2 to chi-kwadrat
  #stopnie swobody 1 bo nałożyliśmy dokładnie 1 ograniczenie (alfa = 1), to co bylo na zajeciach ze miedzy hipotezami jest roznica 1 szukanego
  p_value<-1-pchisq(g2,df=1)
  list(stat=g2, p_value=p_value)
}

B<-500
nv<-c(25,50,100,500)
lambda<-c(0.5,2)
p_cenz<-c(0.25,0.5)
alfav<-c(1,0.5,1.5,2,4)

wyniki<-list()
indeks<-1

for (n in nv){
  for (l in lambda){
    for (p in p_cenz){
      for (alfa in alfav){
        t0<-q_EP(p, alfa, l)
        odrzucenie <- 0
        udane <-0
        for (b in seq_len(B)){
          dane <- gener_t_1(n,alfa,l,t0)
          w<-test(dane)
          if (!is.na(w$p_value)){
            udane <- udane+1
            #kryterium odrzucenia H0 na poziomie ufności 0.05
            if (w$p_value<0.05){
              odrzucenie<-odrzucenie+1
            }
          }
        }
        #ulamek dla alfa=1 to rozmiar testu. Dla alfa nie=1 to moc testu
        wyniki[[indeks]]<-data.frame(n=n,lambda=l,alfa=alfa,
                                   cenz=p, odrzucenia=odrzucenie,
                                   udane_proby=udane, ułamek=odrzucenie/udane)
        indeks<-indeks+1
      }
      
    }
      
  }
}

wynik <- bind_rows(wyniki)
tabela<-wynik %>%
  mutate(ułamek=round(ułamek,4))%>%
  arrange(alfa,lambda,cenz,n)

print(tabela)

library(ggplot2)
dane_wykres <- tabela %>% filter(cenz == 0.5, lambda == 0.5)
wykres_mocy <- ggplot(dane_wykres, aes(x = alfa, y = ułamek, color = factor(n), group = n)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "red") +
  labs(title = "Krzywa Mocy Testu Ilorazu Wiarogodności",
       subtitle = "Czerwona przerywana linia oznacza rozmiar testu (H0: alfa=1)",
       x = "Prawdziwa wartość parametru alfa",
       y = "Ułamek odrzuceń H0 (Moc Testu / Rozmiar)",
       color = "Wielkość próby") +
  theme_minimal()

print(wykres_mocy)
# A. ZACHOWANIE POZIOMU ISTOTNOŚCI
# - dla bardzo małych prób i silnego cenzurowania wynik może odstawać od nominalnego 0.05.
# - wraz ze wzrostem wielkości próby, ułamek odrzuceń stabilizuje się
#   wokół 0.05, co potwierdza matematyczną poprawność testu.

# B. MOC TESTU
# - Wpływ wielkości próby n: Moc testu systematycznie rośnie wraz z n. Dla n=500 
#   test staje się bezbłędny
# - Wpływ odległości od H0: Im prawdziwe alfa leży dalej od 1 (alfa=4) tym test
#   szybciej i łatwiej odrzuca H0 niż dla wartości bliskich jedynce
# - Wpływ cenzurowania: Silniejsze cenzurowanie (25% vs 50% kompletnych) to większa 
#   utrata informacji. Przy 50% kompletnych moc rośnie szybciej dla małych n
# - Wpływ parametru lambda: Porównując wyniki dla lambda=0.5 i lambda=2.0 
#   (przy tych samych n, alfa i cenzurowaniu) widzimy, że jego wartość praktycznie nie zmienia mocy testu.
