
#-----------------*************** Lista 7 MRF ***************-------------------


#_______________________________________________________________________________
#
#------------------------------Zadanie 7.1--------------------------------------
#
#_______________________________________________________________________________
# Cena kontraktu futures na jedną akcję nie wypłacającą dywidend z terminem
# rozliczenia za 3 miesiące wynosi 100. Cena europejskiej opcji kupna 
# z terminem wygaśnięcia za 3 miesiące i ceną wykonania 100 wynosi 5.
# Cena europejskiej opcji sprzedaży z terminem wygaśnięcia za 3 miesiące 
# i ceną wykonania 100 wynosi 6. Wskaż możliwy arbitraż. 
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
strike <- 100
cena_futures <- 100
cena_call <- 5
cena_put <- 6
#Arbitraż w naszym przypadku przebiagałby następująco: 
#na otwarciu portfela kupujemy opcje kupna (tracimy 5)
#nastepnie wystawiamy opcje sprzedazy (dostajemy 6)
#zajmujemy krótka pozycje na kontrakcie futures

sytuacja_startowa <- -cena_call + cena_put

#przykładowe ceny na koniec (spadek/bez zmian/wzrost ceny akcji)
S_T_przyklady <- c(80, 100, 120)

#obliczenia
payoff_call   <- pmax(S_T_przyklady - strike, 0)
payoff_put    <- -pmax(strike - S_T_przyklady, 0) 
payoff_future <- cena_futures - S_T_przyklady   

#bilans koncowy
cashflow_koniec <- payoff_call + payoff_put + payoff_future

wynik <- data.frame(
  Cena_Akcji_Koncowa = S_T_przyklady,
  Wynik_Call = payoff_call,
  Wynik_Put = payoff_put,
  Wynik_Short_Future = payoff_future,
  SUMA_NA_KONIEC = cashflow_koniec,
  ZYSK_CALKOWITY = sytuacja_startowa + cashflow_koniec
)
print(wynik)
#polega na wyciągnięciu 1 jednostki pieniężnej na samym początku 
#bez ponoszenia ryzyka w przyszłości. 

#Niezależnie czy akcja spadła do 80, czy wzrosła do 120, instrumenty 
#(Opcje + Futures) idealnie się zniosły dając wynik 0

#_______________________________________________________________________________
#
#------------------------------Zadanie 7.2--------------------------------------
#
#_______________________________________________________________________________
# Cena europejskiej opcji kupna o cenie wykonania 60 wygasającej 
# za 6 miesięcy wynosi 4. Cena akcji, na którą została wystawiona opcja, to 58.
# Na akcję wypłacana będzie dywidenda w wysokości 1 za 2 miesiące i w tej samej
# wysokości za 5 miesięcy. Stopa procentowa dla wszystkich okresów to 10%
# (kapitalizacja ciągła). Ile wynosi cena europejskiej opcji sprzedaży 
# o cenie wykonania 60 wygasającej za 6 miesięcy?
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
strike <- 60
cena_kupna <- 4
cena_akcji <- 58
dywidenda <- 1
wyplata_dywidendy1 <- 2/12
wyplata_dywidendy2 <- 5/12
czas_wygasniecia <- 6/12
stopa <- 0.1

#kapitalizacja ciągła = PV = dywidenda * exp(-r * t)
#obliczamy present value dwoch wyplat dywidend
pv_dywidenda1 <- dywidenda * exp(-stopa * wyplata_dywidendy1)
pv_dywidenda2 <- dywidenda * exp(-stopa * wyplata_dywidendy2)
pv_dywidendy <- pv_dywidenda1 + pv_dywidenda2
print(pv_dywidendy)

#cena opcji sprzedazy (put) (przkesztalcony wzor z wykladu 8)
#p = c + K * exp(-r*T) - S0 + PV(Dywidend)
put_cena <- cena_kupna + strike * exp(-stopa * czas_wygasniecia) - cena_akcji + pv_dywidendy 
print(put_cena)
#_______________________________________________________________________________
#
#------------------------------Zadanie 7.3--------------------------------------
#
#_______________________________________________________________________________
# Napisz funkcję (oznaczenia jak na wykładzie)
#
# BlackScholesGreeks(S, X, time, r, sigma),
#
# która zwraca wektor 
#
# c(CE, PE, DeltaCall, DeltaPut, Gamma, Vega), 
#
# gdzie
#
# CE        = cena europejskiej opcji kupna wg wzoru Blacka-Scholesa,
# PE        = cena europejskiej opcji sprzedaży wg wzoru Blacka-Scholesa,
# DeltaCall = współczynnik grecki delta dla europejskiej opcji kupna,
# DeltaPut  = współczynnik grecki delta dla europejskiej opcji sprzedaży,
# Gamma     = współczynnik grecki delta dla opcji europejskiej,
# Vega      = współczynnik grecki vega dla opcji europejskiej.
#
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
BlackScholesGreeks <- function(S, X, time, r, sigma) {
  
  # d1 i d2 zgodnie z wykładem
  d1 <- (log(S / X) + (r + 0.5 * sigma^2) * time) / (sigma * sqrt(time))
  d2 <- d1 - sigma * sqrt(time)
  
  # C_E - europejska opcja kupna
  C_E <- S * pnorm(d1) - X * exp(-r * time) * pnorm(d2)
  
  # P_E - europejska opcja sprzedaży 
  P_E <- C_E - S + X * exp(-r * time)
  
  # Delta dla call Φ(d1) i put Φ(−d1)
  DeltaCall <- pnorm(d1)
  DeltaPut  <- pnorm(d1) - 1
  
  # Gamma - wspólna dla call i put
  Gamma <- dnorm(d1) / (S * sigma * sqrt(time))
  
  # Vega - zgodnie z wykładem
  Vega <- S * dnorm(d1) * sqrt(time)
  
  wynik <- c(
    CE = C_E,
    PE = P_E,
    DeltaCall = DeltaCall,
    DeltaPut = DeltaPut,
    Gamma = Gamma,
    Vega = Vega
  )
  
  return(wynik)
}


BlackScholesGreeks(S=80, X=100, time=2, r=0.1, sigma=0.05) 
#_______________________________________________________________________________
#
#------------------------------Zadanie 7.4--------------------------------------
#
#_______________________________________________________________________________
# Napisz kod funkcji (oznaczenia jak na wykładzie)
#
# CRRPrice(TypeFlag, S, X, u, d, r, N),
#
# obliczającej ceny opcji europejskich kupna (TypeFlag = "ce") 
# i sprzedaży (TypeFlag = "pe") wprost ze wzorów Coxa-Rossa-Rubinsteina. 
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

CRRPrice <- function(TypeFlag, S, X, u, d, r, n) {
  
  # prawdopodobieństwo wolne względem ryzyka
  p_star <- (r - d) / (u - d)
  k <- 0:n
  
  # S(n) = S(0)(1+u)^k (1+d)^(n-k) - ceny akcji 
  S_n <- S * (1 + u)^k * (1 + d)^(n - k)
  
  # funkcja wypłaty f(S)
  if (TypeFlag == "ce") {
    payoff <- pmax(0, S_n - X)      # f(S) = (S - X)+
  } else if (TypeFlag == "pe") {
    payoff <- pmax(0, X - S_n)      # f(S) = (X - S)+
  } else {
    stop("Błędny TypeFlag! Użyj 'ce' lub 'pe'.")
  }
  
  # P(n,k) = C(n,k) p*^k (1-p*)^(n-k) - prawdopodobieństwo
  P_n <- choose(n, k) * (p_star^k) * ((1 - p_star)^(n - k))
  
  # Cena opcji
  C0 <- (1 / (1 + r)^n) * sum(P_n * payoff)
  
  return(C0)
}


CRRPrice(TypeFlag = "pe", S=80, X=80, u=0.1, d=-0.05, r=0.05, n=2)

#_______________________________________________________________________________
#
#------------------------------Zadanie 7.5--------------------------------------
#
#_______________________________________________________________________________
# Napisz funkcję (oznaczenia jak na wykładzie)
#
# BinomialTreeOption(TypeFlag, S, X, d, r, u, N)
#
# implementując algorytmy wyceny 
#
# - europejskich opcji kupna (TypeFlag = "ce") i sprzedaży (TypeFlag = "pe")oraz
# - amerykańskich opcji kupna (TypeFlag = "ca") i sprzedaży (TypeFlag = "pa")
#
# na drzewie dwumianowym omawiane na wykładzie. 
# W wyniku realizacji kodu powinniśmy otrzymać macierz trójkątną górną wymiaru
# (N+1) x (N+1) oznaczoną Tree, w której kolumnach znajdą się wartości opcji
# w kolejnych chwilach.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 


BinomialTreeOption<-function(TypeFlag, S, X, d, r, u, n){
  
  
  
  
  
  
  
  
  
  
  
}



#_______________________________________________________________________________
#
#------------------------------Zadanie 7.6--------------------------------------
#
#_______________________________________________________________________________
# Napisz funkcję
#
# BinomialTreePlot(Tree)
#
# do graficznego przedstawienia drzewa Tree cen opcji otrzymanego 
# za pomocą funkcji z zadania 7.5.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

BinomialTreePlot <- function(Tree){
  
  
  
  
  
  
  
  
  
  
}







#_______________________________________________________________________________
#
#------------------------------Zadanie 7.7--------------------------------------
#
#_______________________________________________________________________________
# Broker wystawił opcje kupna na 100 akcji nie wypłacających dywidendy.
# Parametry opcji: czas do wygaśnięcia = 91 dni, cena wykonania X=42, zmienność
# implikowana akcji sigma=0.5 w skali roku, stopa wolna od ryzyka r=8% 
# w skali roku (kapitalizacja ciągła).
#
# (a) Podaj skład portfela zabezpieczającego (delta hedging) 
#     czyli portfela o wartości równej zeru, składającego się z 
#     w/w opcji (-100), akcji i gotówki (lub długu) na rachunku pieniężnym,
#     jeśli jedna akcja w momencie wystawienia opcji kosztowała 40.
#
# Uwaga: uzupełniając portfel o gotówkę na oprocentowanym rachunku pieniężnym 
#        (w taki sposób, aby wartość początkowa portfela była równa 0) 
#        uwzględniamy koszty finansowania portfela.
#
# (b) Jaka będzie wartość tego portfela po dwóch dniach jeśli cena akcji 
#     wzrosła do 42, a pozostałe parametry (poza czasem do wykupu)
#     się nie zmieniły?
#
# (c) Jaka byłaby wartość portfela niezabezpieczonego po tych dwóch dniach?
#
#     Uwaga: portfel niezabezpieczony składa się z krótkiej pozycji 
#     na opcjach kupna na 100 akcji i gotówki otrzymanej ze sprzedaży tych opcji
#     na rachunku pieniężnym (oprocentowanym wg stopy wolnej od ryzyka).
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

# podpunkt a









# podpunkt b










# podpunkt c









#_______________________________________________________________________________
#
#------------------------------Zadanie 7.8--------------------------------------
#
#_______________________________________________________________________________
# Napisz funkcję
#
# BrownianMotion(n=1, N, t, mu, sigma, S),
#
# zwracającą macierz U rozmiaru N x n, której wierszami są niezależne trajektorie
# ruchu Browna (na przedziale [0,t] i startujacego z punktu S)
# z parametrami mu oraz sigma.
#
# W szczególności, k-ta wartość dla j-tej trajektorii (tj. S_j(kt/n))
# jest generowana zgodnie z następującym schematem Eulera
#
# S_j(0)=S, S_j(k*t/n) = S_j((k-1)*t/n) + mu * t/n + sigma * \sqrt{t/n} * w_j^(k)
#
# gdzie
#
# k=1,...,n oraz j=1,...,N, natomiast [w_j^{(1)},...,w_j^{(n)}] 
# jest (dla ustalonego j) próbą rozmiaru n ze standardowego rozkładu normalnego.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 


BrownianMotion=function(N=1, n=100, t, mu, sigma, S){
  
  
  
  
  
  
  
  
  
}




#_______________________________________________________________________________
#
#------------------------------Zadanie 7.9--------------------------------------
#
#_______________________________________________________________________________
# Napisz funkcję
#
# MC.euro(TypeFlag=c("call","put"),t,r,sigma,S,X,N=500,n=100)
#
# wyznaczającą przybliżoną cenę europejskiej opcji kupna ("call") 
# lub sprzedaży("put") w chwili 0 za pomocą metody Monte Carlo.
# Odpowiednie symulacje Monte Carlo wykonywane są na podstawie N 
# (domyślnie np. N=500) trajektorii geometrycznego ruchu Browna, 
# startującego z punktu S i określonego na przedziale [0,time].
#
# Każda z N trajektorii jest wygenerowana na podstawie n (domyślnie np. n=100)
# wartości wspomnianego geometrycznego ruchu Browna.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 


MC.euro=function(TypeFlag=c("call","put"),t,r,sigma,S,X,N=500,n=100){
  
  
  
  
  
  
  
  
  
}



