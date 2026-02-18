
#-----------------*************** Lista 2 MRF ***************-------------------

#_______________________________________________________________________________
#
#------------------------------Zadanie 2.1--------------------------------------
#
#_______________________________________________________________________________
# Dłużnik spłaca pierwsza ratę długu 
# na koniec pierwszego roku w wysokości 8 000 PLN oraz 
# drugą na koniec drugiego roku w wysokości 6 000$ PLN. 
# Jaka jest obecna wartość długu przy założeniu oprocentowania R = 4% ?
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
C1 <- 8000
C2 <- 6000
R <- 0.04
#Na koniec roku = na koniec okresu czyli przypadek płatności z dołu 
#Interesuje nas policzenie wartości bieżącej PV - wzór z wykładu 
PV <- C1/(1+R)^1 + C2/(1+R)^2 
cat("Wartość bieżąca (obecna) długu wynosi:", round(PV, 2), "PLN")
#_______________________________________________________________________________
#
#------------------------------Zadanie 2.2--------------------------------------
#
#_______________________________________________________________________________
# Wpłacamy na konto dzisiaj 5000 PLN oraz przez kolejne 11 miesiecy po 
# 1 000 PLN. Jaką kwotę na koncie ujrzymy na koniec roku, jeśli oprocentowanie 
# w skali roku to R = 11% ? Zakładamy kapitalizację miesięczną i wpłaty 
# na początku każdego kolejnego miesiąca.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
R <- 0.11
kapitalizacja <- 12  
stopa <- R/kapitalizacja
PV0 <- 5000

#Mamy do czynienia z płatnością z góry - wzór z wykładu na FV
#Przypadek dla pojedynczej wplaty (wplaty 0)
FV <- PV0 * (1+stopa)^(kapitalizacja)

#Przypadek dla calego okresu kapitalizacji (pozostale 11 wplat)
for (k in 1:11){
  FV <- FV + 1000 * (1+stopa)^(kapitalizacja-k)
}
cat("Wartość jaką ujrzymy na koncie pod koniec roku to:", round(FV, 2), "PLN")
#_______________________________________________________________________________
#
#------------------------------Zadanie 2.3--------------------------------------
#
#_______________________________________________________________________________
# Firma zainwestowała 5.0 mln PLN PLN w pewien projekt inwestycyjny, który 
# przynosi następujące przepływy pieniezne: 1.0 mln PLN na koniec trzeciego 
# roku, 2.0 mln PLN na koniec siódmego roku, 3.0 mln PLN na koniec 
# dwunastego roku. Wyznacz IRR tej inwestycji.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
library(FinCal)
#NVM to bedza przeplywy pieniezne odjac to co zostalo pierwotnie zainwestowane
#W przeciągu 12 lat nastapily 3 przeplywy pieniezne - 3, 7, 12 (na koniec)

#zakres k od 0 do 12 (lat)
C_k <- c(-5.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 2.0, 0.0, 0.0, 0.0, 0.0, 3.0)

#znajdujemy irr za pomoca funkcji z pakietu FinCal
IRR_ulamek <- irr(C_k)
IRR_procent <- round(IRR_ulamek*100, 2)

cat("Wewnętrzna stopa zwrotu (IRR) z przedstawionej inwstycji wynosi:", IRR_procent, "%")

#Jeszcze istnieje sposób drugi - samymi wzorami i zastosowaniem funkchi uniroot
#sposób 2

NPV <- function (r){
  -5 + 1/(1+r)^3 + 2/(1+r)^7 + 3/(1+r)^12
}
#irr znajdziemy poprzez znalezienie miejsca zerowego - uniroot
irr <- uniroot(NPV, c(0, 1))$root

cat("IRR wynosi:", round(irr * 100, 2), "%")
#_______________________________________________________________________________
#
#------------------------------Zadanie 2.4--------------------------------------
#
#_______________________________________________________________________________
# Efektywna roczna stopa procentowa wynosi $15\%$. Podaj nominalna równoważną 
# stope procentową przy kapitalizacji 
#
# a) kwartalnej,
# b) miesięcznej,
# c) dziennej,
# d) ciągłej.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
#Wzór ogólny to (1+r_proc)^(1/t) = 1 + r_ef = e^(r_c) (nalezy przeksztalcic - 1/t = 1) 
#przy czym r_proc=Rn/t, gdzie t to rodzaj kapitalizacji (kwatalna, miesieczna itp)
r_ef <- 0.15
RN <- function(r_ef, k){
  #wzór przekształcony
  R_n <- k*((1+r_ef)^(1/k)-1)
  return(R_n)
}
# podpunkt (a)
#kwatalna ==> t = 4
a <- 4
Rn_a <- RN(r_ef, a)
cat("a) Nominalna stopa dla kapitalizacji kwartalnej:", round(Rn_a*100, 2), "%")
# podpunkt (b)
b <- 12
Rn_b <- RN(r_ef, b)
cat("b) Norminalan stopa dla kapitalizacji miesięcznej:", round(Rn_b*100, 2), "%")
# podpunkt (c)
c <- 365
Rn_c <- RN(r_ef, c)
cat("c) Nominalna stopa dla kapitalizacji dziennej:", round(Rn_c*100, 4), "%")
# podpunkt (d)
rc_d <- log(1 + r_ef)
cat("d) Nominalna stopa dla kapitalizacji ciągłej:", round(rc_d*100, 4), "%")
#_______________________________________________________________________________
#
#------------------------------Zadanie 2.5--------------------------------------
#
#_______________________________________________________________________________
# Na rachunek (z kapitalizacja miesięczną) chcemy wpłacic 7000 PLN teraz oraz
# co miesiac przez pół roku kwoty w wysokości 800 PLN. Jakie najniższe 
# oprocentowanie w skali roku pozwoli nam zgromadzić po pół roku kwotę 
# w wysokości 12000 PLN?
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
FV_ostateczne <- 12000
PV0 <- 7000
M <- 800
kapitalizacja <- 12
#1200 = FV(7000) + FV(800) takie równanie nas interesuje - pytanie o oprocentowanie 
 
#funkcja na future value, 
fv <- function(R){
  stopa <- R/kapitalizacja
  FV <- PV0 * (1 + stopa)^6
  for(k in 0:5){
    FV <- FV + M * (1+stopa)^(5-k)
  }
  return(FV)
}

#do znalezienia minimum stosujemy funkcje uniroot 
oprocentowanie <- uniroot(function(R) fv(R) - FV_ostateczne, c(0, 1))$root
cat("Minimalna roczna stopa procentowa R wynosi:", round(oprocentowanie*100, 2), "%")
#_______________________________________________________________________________
#
#------------------------------Zadanie 2.6--------------------------------------
#
#_______________________________________________________________________________
# Każda z osób A,B,C,D zaciąga kredyt w wysokości K na n okresów. 
# Spłaty rat kredytu następują na koniec każdego z okresów. 
# Oprocentowanie kredytu w skali okresu wynosi r, przy czym
#
# - A spłaca kredyt w jednakowych ratach,
#
# - B spłaca kredyt metodą "jednakowych rat kapitałowych"
#   tzn. każda rata spłaty jest równa K/n plus odsetki od kwoty pozostałej 
#   do spłaty na początku okresu,
#
# - C w pierwszych n-1 ratach spłaca jedynie odsetki za kończący się okres,
#   a w ostatniej spłaca cały kapitał K plus odsetki za n-ty okres,
#
# - D spłaca całość zobowiązań na koniec n-tego okresu, przy czym 
#   odsetki są kapitalizowane na koniec każdego okresu.
#
#   Napisz funkcję KalkulatorRatalny(TypeFlag = c("A", "B", "C", "D"), K, n, r)}
#   zwracającą wektor wszystkich rat spłaty kredytu dla każdej z osób A,B,C,D.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
#K - wysokość kredytu, n - liczba okresów, r - oprocentowanie w skali okresu
#płatność z dołu
KalkulatorRatalny <- function(TypeFlag =c("A", "B", "C", "D"), K, n, r){
  if (K <= 0 || n <= 0 || r <= 0){
    stop("K, n i r muszą być dodatnie")        
  }
  raty <- c()
  #Przypadek A - jednakowe raty - tutaj pomocna okazuje się biblioteka FinCal
  # a dokladnie komenda pmt która zwrca wysokość rat (estimate period payment)
  #rep - powielenie czynnosci n razy 
  if (TypeFlag == "A"){
    raty <- rep(pmt(r, n, -K, fv = 0), n)
  } 
  #Przypadek B - jednakowe raty kapitalowe 
  else if (TypeFlag == "B"){
    rata_kap <- K/n
    for (i in 1:n){
      #zgodnie z wyjasnieniem w poleceniu - raty to K/n plus odsetki
      kapital <- K - (i - 1) * rata_kap
      odsetki <- kapital * r
      raty[i] <- rata_kap + odsetki
    }
  }
    else if (TypeFlag == "C") {
      #Przypadek C - odsetki co okres, a kapitał na końcu
      if (n > 1) {
        #Raty 1 do n-1 - tylko odsetki
        raty[1:(n-1)] <- K*r
      }
      #Rata n - kapitał + odsetki (z ostatniego miesaca)
      raty[n] <- K * (1+r)
      
    } else if (TypeFlag == "D") {
      #Pzypadek D - całość na końcu
      #Raty 1 do n-1 są zerowe
      raty[1:(n-1)]<- 0
      #Rata n - skapitalizowany kapitał
      raty[n] <- K*(1+r)^n
  }
  return(raty)
}

K <- 100000 
n <- 12    
r <- 0.4

splataA <- KalkulatorRatalny("A", K, n, r)
splataB <- KalkulatorRatalny("B", K, n, r)
splataC <- KalkulatorRatalny("C", K, n, r)
splataD <- KalkulatorRatalny("D", K, n, r)

print(splataA)
print(splataB)
print(splataC)
print(splataD)
#_______________________________________________________________________________
#
#------------------------------Zadanie 2.7--------------------------------------
#
#_______________________________________________________________________________
# Bank może nam udzielić kredytu w wysokości 16 000 PLN na okres 4 lat.
# Możemy wybrac pomiędzy jednym z dwóch sposobów spłaty kredytu:
#
# - spłata kredytu w dwóch ratach po 10000 PLN każda 
#   (na koniec drugiego i czwartego roku) 
#
# lub
#
# - spłata kredytu w czterech ratach po 5000 PLN każda.
#
# Ile wyniesie RRSO w obydwu propozycjach i która z propozycji spłaty 
# jest dla nas korzystniejsza?
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
library(FinCal)
#Podobnie jak w zadaniu 2.3 skorzystamy do wyliczania rrso komende irr z pakietu FinCal
#1 opcja - na koniec 2  i 4 roku 
RRSO1 <- irr(c(-16000, 0, 10000, 0, 10000))
#2 opcja - w 4 ratach po 5000
RRSO2 <- irr(c(-16000, 5000, 5000, 5000, 5000))
RRSO_1 <- round(RRSO1*100, 4)
RRSO_2 <- round(RRSO2*100, 4)
cat("RRSO dla pierwszej opcji wynosi:", RRSO_1, "%")
cat("RRSO dla drugiej opcji wynosi:", RRSO_2, "%")
#Korzystniejszą propozycją jest opcja 1
#_______________________________________________________________________________
#
#------------------------------Zadanie 2.8--------------------------------------
#
#_______________________________________________________________________________
# Bank może nam udzielić kredytu w wysokości 200 000 PLN na okres 5 lat.
# Kredyt będzie spłacany metodą równych rat kapitałowych tj. 
# każda w wysokości 40 000 PLN, płatne na początku roku.
#
# Stopa procentowa wynosi 4%.
#
# W chwili t=0 pobierane są następujące opłaty
#
# - prowizja 6000 PLN,
# - opłata przygotowawcza 2000 PLN,
# - wycena zabezpiecenia 1000 PLN.
# 
# Ponadto na początku każdego okresu płacone jest również 
# ubezpieczenie spłaty w wysokości 2% kwoty kredytu pozostałej do spłaty.
#
# Ile wynosi RRSO tego kredytu?
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
library (FinCal)
#mamy nastepujace rownania z polecenia:
#dla t=0 dostajemy nasze 200000 oraz placimy lacznie rozne oplaty wysokoci 9000
#oraz ubezpieczenie 2%:
t0 <- 200000 - 9000 - 0.02*200000
#t1 do t5 do juz sa oplatty = raty
t1 <- -40000 - 0.04*200000 - 0.02*160000
t2 <- -40000 - 0.04*160000 - 0.02*120000
t3 <- -40000 - 0.04*120000 - 0.02*80000
t4 <- -40000 - 0.04*80000 - 0.02*40000
t5 <- -40000 - 0.04*40000 - 0.02*0

przeplywy <- c(t0, t1, t2, t3, t4, t5)
RRSO <- irr(przeplywy)
cat("RRSO tego kredytu wynosi:", round(RRSO*100, 4), "%")


