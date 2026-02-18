\
#-----------------*************** Lista 3 MRF ***************-------------------

#_______________________________________________________________________________
#
#------------------------------Zadanie 3.1--------------------------------------
#
#_______________________________________________________________________________
# Ile wyniosła cena "brudna" obligacji PS0123 kupionej na GPW w dniu 
# D=12.02.2019 po kursie 102.40? 
# Przyjmujemy tutaj, że dzień rozliczenia transakcji to D+2.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

F <- 1000
kurs <- 102.40
r <- 0.025

#Obliczenie liczby dni 
dni_od_kuponu <- as.numeric(as.Date("2019-02-14") - as.Date("2019-01-25")) #20
dni_w_okresie <- as.numeric(as.Date("2020-01-25") - as.Date("2019-01-25")) # 365 ale można odjąć

# Obliczenie Odsetek 
kupon <- F * r
odsetki <- kupon * (dni_od_kuponu / dni_w_okresie)

# Obliczenie Ceny Czystej i Ceny Brudnej
cena_czysta <- F * (kurs / 100)
cena_brudna <- cena_czysta + odsetki

cat(paste("Cena Brudna:", round(cena_brudna, 2), "PLN\n"))

#_______________________________________________________________________________
#
#------------------------------Zadanie 3.2--------------------------------------
#
#_______________________________________________________________________________
# Jedna sztuka obligacji OK0521 została kupiona na Giełdzie Papierów 
# Wartościowych (GPW) w dniu D=20.02.2019 po kursie 96,90. 
# Jaka jest rentowność tej inwestycji dla  kupującego 
# (zakładając, że będzie trzymał obligację do dnia wykupu), 
# jeśli prowizja maklerska jaką płaci kupujący wynosi 0,12% 
# wartości transakcji? Przyjmujemy tutaj, że dzień rozliczenia transakcji 
# to D+2.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

# Dane
F <- 1000         
kurs <- 96.90 / 100  
prowizja_mak <- 0.0012         

#Obliczenie ceny zakupu
P <- F * kurs

#Dodanie prowizji
prowizja_kwota <- P * prowizja_mak
P_prowizja <- P + prowizja_kwota

#Liczba dni do wykupu 
liczba_dni <- as.numeric(as.Date("2021-05-25") - as.Date("2019-02-22"))

#Obliczenie rentowności (YTM)
YTM <- (F / P_prowizja)^(365 / liczba_dni) - 1
YTM_procent <- YTM * 100

cat("Rentowność YTM (procent):", round(YTM_procent, 4), "%\n")

#_______________________________________________________________________________
#
#------------------------------Zadanie 3.3--------------------------------------
#
#_______________________________________________________________________________
# Dana jest obligacja zerokuponowa, w przypadku której do terminu wykupu 
# pozostały dwa lata i 115 dni. Jej wartość nominalna wynosi 100 PLN,
# a wymagana stopa dochodu inwestora 10%. Dokonaj wyceny obligacji. 
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

#Dane
F <- 100        
r <- 0.1         
t <- (2 * 365) + 115
t_lata <- t / 365
P <- F / (1 + r)^t_lata

cat("Bieżąca cena obligacji:", round(P, 2), "PLN\n")

#_______________________________________________________________________________
#
#------------------------------Zadanie 3.4--------------------------------------
#
#_______________________________________________________________________________
# Pewien inwestor zakupił obligację zerokuponową w przypadku której do
# terminu wykupu pozostało 10 lat. Rynkowa stopa rentowności przy zakupie
# wynosiła 7,25%. Inwestor ten, po 25 miesiącach sprzedał obligację,
# przy stopie rentowności 6,75%. Jaką stopę zwrotu uzyskał inwestor 
# na tej obligacji?
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

r_1 <- 0.0725             
r_2 <- 0.0675          

t_posiadania <- 25 / 12
t_sprzedaz <- 10 - t_posiadania

# Wzór: P = F / (1 + r)^t
F <- 1 #może być dowolna, bo jakby podstawić do stopy zwrotu to się skróci
P_1 <- F / (1 + r_1)^10 #10 lat
P_2 <- F / (1 + r_2)^t_sprzedaz

stopa_zwrotu <- (P_2 - P_1)/P_1

cat("Roczna stopa zwrotu:", round(stopa_zwrotu * 100, 2), "%\n")

#_______________________________________________________________________________
#
#------------------------------Zadanie 3.5--------------------------------------
#
#_______________________________________________________________________________
# Inwestor rozważa zakup obligacji zerokuponowych o terminie do wykupu jeden,
# trzy lub pięć lat. W tym momencie rentowności obligacji zerokuponowych 
# 
# 1-, 2-, 3-, 4-, 5-letnich
# 
# to odpowiednio 
#
# 3,1%, 3,8%, 4%, 4,2%  4,3%
#
# przy czym rentowność jest wyrażona w skali roku z kapitalizacją co pół roku.
#
# Inwestor planuje sprzedaż kupowanych dziś obligacji za rok. 
# Rozważa przy tym dwa następujące scenariusze:
# 
# I. Stopy procentowe za rok będą takie sama jak dziś i dlatego rentowności 
# obligacji 1-, 2-, 3-, 4- i 5-letnich wyniosą odpowiednio 
# 
# 3,1%, 3,8%, 4%, 4,2%  4,3%
#
# II. Stopy procentowe (dla wszystkich okresów) za rok będą o $0,5$ p.p. 
# (punktu procentowego) wyższe niż dziś tzn. 
# rentowność obligacji 1-rocznych wyniesie 3,6%,
# dwuletnich 4,3% itd, przy czym rentowność jest tu również wyrażona 
# w skali roku z kapitalizacją co pół roku.
#
# Które z obligacji powinien zakupić inwestor w każdym z tych dwóch scenariuszy,
# aby uzyskać jak najwyższą stopę zwrotu z tej rocznej inwestycji?
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 


F <- 100        # może być jakakolwiek
m <- 2                   
r_1 <- 0.031
r_2 <- 0.038
r_3 <- 0.040
r_4 <- 0.042
r_5 <- 0.043

P1 <- F / (1 + r_1/m)^(m * 1)
P3 <- F / (1 + r_3/m)^(m * 3) 
P5 <- F / (1 + r_5/m)^(m * 5)

P1_2 <- F
P3_2 <- F / (1 + r_2/m)^(m * 2) 
P5_2 <- F / (1 + r_4/m)^(m * 4)

# Roczna Stopa Zwrotu
YTM1_I <- (P1_2 - P1)/P1
YTM3_I <- (P3_2 - P3)/P3
YTM5_I <- (P5_2 - P5)/P5

YTM_I <- c("1Y"=YTM1_I, "3Y"=YTM3_I, "5Y"=YTM5_I) * 100
#print(round(YTM_I, 2))
cat("\nScenariusz I: Najwyższy zwrot daje obligacja", names(which.max(YTM_I)))

# II SCENARIUSZ 

r2_II <- r_2 + 0.005 
r4_II <- r_4 + 0.005 

P1_2_II <- F
P3_2_II <- F / (1 + r2_II/m)^(m * 2)
P5_2_II <- F / (1 + r4_II/m)^(m * 4)

# Roczna Stopa Zwrotu 
YTM1_II <- (P1_2_II - P1)/P1
YTM3_II <- (P3_2_II - P3)/P3
YTM5_II <- (P5_2_II - P5)/P5

YTM_II <- c("1Y"=YTM1_II, "3Y"=YTM3_II, "5Y"=YTM5_II) * 100
# print(round(YTM_II, 4))
cat("\nScenariusz II: Najwyższy zwrot daje obligacja ", names(which.max(YTM_II)))


#_______________________________________________________________________________
#
#------------------------------Zadanie 3.6--------------------------------------
#
#_______________________________________________________________________________
# Znajdź YTM dla 30-letniej obligacji o wartości nominalnej 1000 PLN 
# i kuponach 40 PLN płaconych na koniec każdego roku. 
# Cena obligacji wynosi 1200 PLN.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

P <- 1200  
F <- 1000 
C <- 40    
n <- 30   

YTM <- function(r) {
  P_liczone=C/r +(F - C/r)*(1+r)^(-30)
  return(P - P_liczone)
}

YTM <- uniroot(YTM, c(1e-6,1e+6))$root

cat("Rentowność do wykupu (YTM) w procentach:", round(YTM*100, 2), "%\n")

#_______________________________________________________________________________
#
#------------------------------Zadanie 3.7--------------------------------------
#
#_______________________________________________________________________________
# Rozpatrujemy obligacje skarbowe serii PS0728. 
# Oblicz YTM tej obligacji kupionej na przetargu, 
# który był rozliczany 25.01.2023.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

P_przetarg <- 1070.00       
F <- 1000.00                      
C <- 75.00             
data_rozliczenia <- as.Date("2023-01-25")
data_ostatniego_kuponu <- as.Date("2022-07-25") 

daty_kuponow <- as.Date(c(
  "2023-07-25", 
  "2024-07-25", 
  "2025-07-25", 
  "2026-07-27", 
  "2027-07-26", 
  "2028-07-25"  
))


t_naliczone <- as.numeric(data_rozliczenia - data_ostatniego_kuponu)  / 365 

odsetki <- C * t_naliczone
#Cena brudna
P <- P_przetarg + odsetki

# Liczba dni od daty rozliczenia do każdej płatności
dni_do_kuponow <- as.numeric(daty_kuponow - data_rozliczenia)

T_i <- dni_do_kuponow / 365

kupony <- rep(C, 6) # bo 6 kuponów

YTM_funkcja <- function(r) {
  P_obliczone <- sum(kupony  / (1 + r)^T_i)
  P_obliczone <- P_obliczone + F / (1 + r)^T_i[6]
  return(P - P_obliczone)
}

YTM <- uniroot(YTM_funkcja, interval = c(0, 1))$root

cat("YTM:", round(YTM * 100, 2), "%\n")


#_______________________________________________________________________________
#
#------------------------------Zadanie 3.8--------------------------------------
#
#_______________________________________________________________________________
# Rozpatrzmy obligację z dwuletnim terminem wykupu, o wartości nominalnej 
# 1000 PLN, 20% kuponie płatnym co pół roku i YTM równym 15%. 
#
# (a) Jaka jest jej bieżąca wartość (cena)?
# (b) Jaki jest czas trwania obligacji?
# (c) Jaki jest zmodyfikowany czas trwania obligacji?
# (d) Jak i w przybliżeniu o ile zmieni się cena obligacji, gdy YTM 
#     spadnie do 14%?
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

F <- 1000      
t <- 2      
r_kupon <- 0.20
r_roczne <- 0.15
m <- 2           

n <- t * m        
r_polroczne <- r_roczne / m 
C <- F * r_kupon / m  #Kupon półroczny

# (a) 
P =C/r_polroczne +(F - C/r_polroczne)*(1+r_polroczne)^(-n)
cat("P =", round(P, 2), "PLN\n")

# (b)
suma_kuponow <- 0
for (t in 1:n) {
  suma_kuponow <- suma_kuponow + (t * C) / (1 + r_polroczne)^t
}

# Macaulay Duration 
# w okresach półrocznych
MacD <- (1 / P) * (suma_kuponow + (n * F) / (1 + r_polroczne)^n)
#na lata
MacD_lata <- MacD / m

cat("MacD (w okresach półrocznych) =", round(MacD, 2), "\n")
cat("MacD (w latach) =", round(MacD_lata, 2), "lat\n")

# (c) 
ModD <- MacD_lata / (1 + r_polroczne)
cat("ModD =", round(ModD, 2), "lat\n")

# (d) 
r_nowe_roczne <- 0.14

# Wzór na zmianę ceny: delta_P/P = -ModD * delta YTM
delta_YTM <- r_nowe_roczne - r_roczne #roczne bo ModD roczne
delta_P_przyblizenie <- P * -ModD * delta_YTM

# Obliczenie dokładnej różnicy (chyba nie trzeba)
#r_nowe_polroczne <- r_nowe_roczne / m 
#P_nowa_dokladna <- C/r_nowe_polroczne +(F - C/r_nowe_polroczne)*(1+r_nowe_polroczne)^(-n)
#delta_P_dokladne <- P_nowa_dokladna - P
#cat("Różnica dokładna:", round(delta_P_dokladne, 4), "PLN\n")

cat("Różnica przybliżona:", round(delta_P_przyblizenie, 4), "PLN\n")




