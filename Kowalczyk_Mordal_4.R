
#-----------------*************** Lista 4 MRF ***************-------------------

#_______________________________________________________________________________
#
#------------------------------Zadanie 4.1--------------------------------------
#
#_______________________________________________________________________________
# Załóżmy, że funkcja stopy terminowej miała postać 
#
#         r(t) = 0,01 + 0,005t,
#
# gdy dziesięcioletnia obligacja zerokuponowa została zakupiona. 
# Pół roku później, gdy sprzedano obligację funkcja stopy terminowej 
# miała postać 
#
#         r(t) = 0,02 + 0,001t.
#
# Jaka była stopa zwrotu z tej inwestycji?
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

#koszystamy z B(t)=e^(-całka r(t)) wukład 3

# Stopy terminowe
r1 <- function(t) 0.01 + 0.005 * t      # przy zakupie
r2 <- function(t) 0.02 + 0.001 * t      # przy sprzedaży

# Obliczanie całek
calka1 <- integrate(r1, 0, 10)$value
calka2 <- integrate(r2, 0, 9.5)$value

P1 <- exp(-calka1)    # cena przy zakupie
P2 <- exp(-calka2)   # cena przy sprzedaży 


# Stopa zwrotu
r <- (P2 - P1) / P1

cat("Stopa zwrotu:", round(r*100, 2), "%\n")

#_______________________________________________________________________________
#
#------------------------------Zadanie 4.2--------------------------------------
#
#_______________________________________________________________________________
# Załączony plik TermStructureZero.csv zawiera symulowane dane 
# dotyczące 20 obligacji zerokuponowych. 
# W kolejnych polach znajdują się:
#
# Maturity  = liczba lat do wykupu,
# Quote     = kurs obligacji.   
#
# Napisz kod w R, który uzupełni plik o pola:
#
# SpotRate    = stopa spot dla n lat (zerokuponowa)
# ForwardRate = stopa terminowa dla n-tego roku.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

dane <- read.csv("C:/Users/pc adm/OneDrive/Pulpit/Lista4/TermStructureZero.csv", header = TRUE)

# (F / P)^(1 / t) - 1
dane$SpotRate <- (100 / dane$Quote)^(1 / dane$Maturity) - 1

# r_(n-1)_n = ((1 + r_n)^n / (1 + r_(n-1)^(n-1)) - 1
dane$ForwardRate <- NA
dane$ForwardRate[1] <- dane$SpotRate[1]
for (i in 2:nrow(dane)) {
  dane$ForwardRate[i] <- ((1 + dane$SpotRate[i])^dane$Maturity[i] /
                            (1 + dane$SpotRate[i-1])^dane$Maturity[i-1]) - 1
}

print(dane)

write.csv(dane, "C:/Users/pc adm/OneDrive/Pulpit/Lista4/TermStructureZero.csv", row.names = FALSE)


#_______________________________________________________________________________
#
#------------------------------Zadanie 4.3--------------------------------------
#
#_______________________________________________________________________________
# Załączony plik TermStructure.csv zawiera symulowane dane 
# dotyczące 20 obligacji o kuponach wypłacanych raz w roku 
# (pierwsza wypłata za rok). W kolejnych polach znajdują się:
#
# Maturity  = liczba lat do wykupu,
# FV        = wartość nominalna,   
# Coupon    = wartość kuponu,
# Price     = cena obligacji,
#
# Napisz kod w R, który uzupełni plik o pola:
#
# SpotRate      = stopa spot dla n lat (zerokuponowa)
# ForwardRate   = stopa terminowa dla n-tego roku.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

dane <- read.csv("C:/Users/pc adm/OneDrive/Pulpit/Lista4/TermStructure.csv", header = TRUE)

dane$SpotRate <- NA
dane$ForwardRate <- NA

for (i in 1:nrow(dane)) {
  n  <- dane$Maturity[i]
  C  <- dane$Coupon[i]
  FV <- dane$FV[i]
  P  <- dane$Price[i]
  
  if (i == 1) { # dla pierwszego roku
    dane$SpotRate[i] <- (C + FV) / P - 1
  } else {
    suma_kuponow <- 0
    for (t in 1:(n - 1)) {
      suma_kuponow <- suma_kuponow + C / (1 + dane$SpotRate[t])^t
    }
    # z P = suma_kuponow + (C + FV) / (1 + r_n)^n wyznaczamy r_n
    dane$SpotRate[i] <- ((C + FV) / (P - suma_kuponow))^(1 / n) - 1
  }
}

dane$ForwardRate[1] <- dane$SpotRate[1]
for (i in 2:nrow(dane)) {
  dane$ForwardRate[i] <- ((1 + dane$SpotRate[i])^dane$Maturity[i] /
                            (1 + dane$SpotRate[i-1])^dane$Maturity[i-1]) - 1
}

print(dane)

write.csv(dane, "C:/Users/pc adm/OneDrive/Pulpit/Lista4/TermStructure.csv", row.names = FALSE)


#_______________________________________________________________________________
#
#------------------------------Zadanie 4.4--------------------------------------
#
#_______________________________________________________________________________
# Dla notowań spółek giełdowych A,B,C z pliku NotowaniaABC.csv wyznacz
#
# a) oczekiwane zwroty i odchylenia standardowe tych zwrotów dla każdej 
#    ze spółek A,B,C;
# b) oczekiwany zwrot i odchylenie standardowe zwrotów dla portfela z wagami 
#
#       w_A=0.2,  w_B=0.3,  w_C=0.5.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

# podpunkt 4.4a
dane <- read.csv("NotowaniaABC.csv", header = TRUE, stringsAsFactors = FALSE)
ceny <- as.matrix(dane[,1:3])
#print(ceny)
# podpunkt 4.4a
#r_t = P_t/P_{t-1} - 1, gdzie 1 = P_{t-1}/P_{t-1}
#head - zwraca wszystkie wiersze z macierzy ceny oprócz ostatniego (ceny z okresu poprzedniego)
r_t <- diff(ceny)/head(ceny, -1)
colnames(r_t) <- colnames(ceny)
r_t_df <- as.data.frame(r_t)

zwrot <- colMeans(r_t_df)
odch_stand <- apply(r_t_df, 2, sd)

print(zwrot*100)
print(odch_stand*100)


# podpunkt 4.4b

wagi <- c(0.2, 0.3, 0.5)
#prypiszujemy wagi dla danego aktywa
names(wagi) <- names(zwrot)
#print(wagi)
macierz_kowariancji <- cov(r_t_df) 
zwrot1 <- sum(wagi*zwrot)

#implementacja wzoru na wariancje dla 3 aktywów 
wariancja <- (
  wagi[1]^2 * macierz_kowariancji[1, 1]+              #w_A^2*sigma_A^2
    wagi[2]^2 * macierz_kowariancji[2, 2]+              #w_B^2*sigma_B^2
    wagi[3]^2 * macierz_kowariancji[3, 3]+              #w_C^2*sigma_C^2
    2*wagi[1]*wagi[2]*macierz_kowariancji[1, 2]+        #2*w_A*w_B*Cov(A, B)
    2*wagi[1] * wagi[3] * macierz_kowariancji[1, 3]+    #2*w_A*w_C*Cov(A, C)
    2*wagi[2]*wagi[3]*macierz_kowariancji[2, 3]         #2*w_B*w_C*Cov(B, C)
)

odch_stand1 <- sqrt(wariancja)

print(as.numeric(wariancja))
print(as.numeric(zwrot1*100))
print(as.numeric(odch_stand1*100))
#_______________________________________________________________________________
#
#------------------------------Zadanie 4.5--------------------------------------
#
#_______________________________________________________________________________
# Dla notowań spółek giełdowych A,B,C z pliku NotowaniaABC.csv wyznacz,
# korzystając z odpowiednich twierdzeń z wykładu 4:
#
# a) wagi portfela o minimalnej wariancji;
# b) wagi portfela o minimalnej wariancji i oczekiwanym zwrocie 15%.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -

# podpunkt 4.5a
sigma <- macierz_kowariancji
invsigma <- solve(sigma)
jedynki <- matrix(rep(1, length(zwrot)), ncol=1)

#jedynki i zwrot wektor kolumnowy zatem wedlug wykladu:
A <- as.numeric(t(jedynki) %*% invsigma %*% jedynki)
B <- as.numeric(t(jedynki) %*% invsigma %*% zwrot)
C <- as.numeric(t(zwrot) %*% invsigma %*% zwrot)

w_MV <- invsigma%*%jedynki/A
w_MV <- as.numeric(w_MV)
names(w_MV) <- names(zwrot)

print(w_MV*100)


# podpunkt 4.5b

zwrot_oczek <- 0.15
#analogicznie jak na wykladzie w materiale dodatkowym - wzory Cramera
det1 <- (1 * C) - (zwrot_oczek * B)
det2 <- (A * zwrot_oczek) - (B * 1)
detD <- (A * C) - (B * B)

#wzór na wagi portfela minimalnej wariancji przy zadanym zwrocie:
w <- (det1 * (t(jedynki)  %*% invsigma) + det2 * (t(zwrot) %*% invsigma)) / detD

#kolumnowy wektor wag
w <- t(w)
w <- as.numeric(w)
names(w) <- names(zwrot)

print(w)
#_______________________________________________________________________________
#
#------------------------------Zadanie 4.6--------------------------------------
#
#_______________________________________________________________________________
# Korzystając z funkcji solve.QP z pakietu quadprog wykonaj zadanie 4.5.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
library(quadprog)
Dmat <- 2*sigma
dvector <- rep(0, length(zwrot))
#podpunkt 4.5a za pomocą solve.QP z pakietu quadprog
#rozwiązuje =min(1/2)*w^T*Dmat*w- dvec^T * w
#dlatego przemnazamy nasza macierz razy 2 do tej funkcji 
#A^T x >= b
A_a <- matrix(jedynki, ncol = 1)  
b_a <- 1

wynik_a <- solve.QP(Dmat = Dmat, dvec = dvector, Amat = A_a, bvec = b_a, meq = 1)
w_a <- wynik_a$solution
names(w_a) <- colnames(zwrot)
print(w_a)

# podpunkt 4.5b za pomocą solve.QP z pakietu quadprog

A_b<- cbind(jedynki, zwrot)   
b_v <- c(1, zwrot_oczek)

wynik_b <- solve.QP(Dmat = Dmat, dvec = dvector, Amat = A_b, bvec = b_v, meq = 2)
w_b <- wynik_b$solution
names(w_b) <- names(zwrot)
print(w_b)

#_______________________________________________________________________________
#
#------------------------------Zadanie 4.7--------------------------------------
#
#_______________________________________________________________________________
# Czy (i ewentualnie jak?) zmieni się odpowiedź do zadania 4.6, przy założeniu,
# że krótka sprzedaż nie jest dostępna? Co w przypadku, gdy oczekiwany zwrot 
# będzie równy 10% a nie 15%? 
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -


# podpunkt 4.5a za pomocą solve.QP z pakietu quadprog i bez krótkiej sprzedaży
# ograniczenia: suma wag = 1 (meq = 1) oraz w_i >= 0
A_a <- cbind(jedynki, diag(length(zwrot)))  
b_a <- c(1, rep(0, length(zwrot)))          

wynik_a_ns <- solve.QP(Dmat = Dmat, dvec = dvector, Amat = A_a, bvec = b_a, meq = 1)
w_a_ns <- wynik_a_ns$solution
names(w_a_ns) <- names(zwrot)
print(w_a_ns)

# podpunkt 4.5b za pomocą solve.QP z pakietu quadprog i bez krótkiej sprzedaży

A_b <- cbind(jedynki, zwrot, diag(length(zwrot))) 
b_b <- c(1, 0.15, rep(0, length(zwrot)))
#

wynik_b_ns <- solve.QP(Dmat = Dmat, dvec = dvector, Amat = A_b, bvec = b_b, meq = 2)
#w_b_ns <- wynik_b_ns$solution
#names(w_b_ns) <- names(zwrot)
#print(w_b_ns)

# podpunkt 4.5b za pomocą solve.QP z pakietu quadprog i bez krótkiej sprzedaży
# i przy oczekiwanym zwrocie równym 10% zamiast 15%

b_b_10 <- c(1, 0.10, rep(0, length(zwrot)))

wynik_b10_ns <- solve.QP(Dmat = Dmat, dvec = dvector, Amat = A_b, bvec = b_b_10, meq = 2)
w_b10_ns <- wynik_b10_ns$solution
names(w_b10_ns) <- names(zwrot)
print(w_b10_ns)
