
#-----------------*************** Lista 5 MRF ***************-------------------
#Dominik Kowalczyk
#Matylda Mordal 

#_______________________________________________________________________________
#
#------------------------------Zadanie 5.1--------------------------------------
#
#_______________________________________________________________________________
# Na rynku występują jedynie akcje dwóch spółek Alfa i Omega.
# Cena jednej akcji spółki Alfa wynosi 30 PLN. 
# Liczba akcji spółki Alfa równa jest 10 000. 
# Współczynnik beta akcji spółki Alfa wynosi 1,1. 
# Cena jednej akcji spółki Omega wynosi 10 PLN. 
# Liczba akcji spółki Omega jest równa 20 000. 
# Wyznacz wartość współczynnika beta dla akcji spółki Omega.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
#Informacje Alfa
Alfa_cena <- 30 
Alfa_akcje <- 10000
Alfa_beta <- 1.1

#Informacje Omega
Omega_cena <- 10 
Omega_akcje <- 20000
#Omega_beta niewidaoma - szukana 

#Wartości rynkowe (kapitalizacje):
kapitalizacja_Alfa <- Alfa_akcje*Alfa_cena
kapitalizacja_Omega <- Omega_cena*Omega_akcje

#Wartość portfela 
portfel <- kapitalizacja_Omega + kapitalizacja_Alfa

#Wagi 
waga_Alfa <- kapitalizacja_Alfa/portfel
waga_Omega <- kapitalizacja_Omega/portfel

#Wiemy że beta_portfela = waga_Alfa*beta_Alfa+waga_Omega*beta_Omega = 1
beta_portfela = 1
#zatem po przekształceniu:  
Omega_beta <- (beta_portfela - waga_Alfa*Alfa_beta)/waga_Omega
print(Omega_beta)
#_______________________________________________________________________________
#
#------------------------------Zadanie 5.2--------------------------------------
#
#_______________________________________________________________________________
# Załóżmy, że współczynnik korelacji pomiędzy stopą zwrotu z akcji A,
# a stopą zwrotu z portfela rynkowego wynosi 0.9.
# Jaką część całkowitego ryzyka stopy zwrotu z akcji A
# stanowi tutaj ryzyko niesystematyczne?
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
#całkowite ryzyko (z wykładu):(sigma_A)^2=(beta_A)^2*(sigma_M)^2+Var(epsilon_A)
#systematyczna <- (beta_A)^2*(sigma_M)^2
#niesystematyczna <- Var(epsilon_A)
#całkowite ryzyko <- 1
#do przekształceń używamy wzorów z wykładu:
#beta_A=Cov(K_A,K_M)/(sigma_M)^2
#korelacja=Cov(K_A,K_M)/(sigma_A*sigma_M)
#beta_A=korelacja*(sigma_A/sigma_M)
#po podstawieniu do pierwszego wzoru mamy:


korelacja <- 0.9
#ryzyko systematyczne
R_kwadrat <- korelacja^2
#ryzyko niesystematyczne
ryzyko_niesystematyczne <- 1 - R_kwadrat 
print(ryzyko_niesystematyczne*100)
#_______________________________________________________________________________
#
#------------------------------Zadanie 5.3--------------------------------------
#
#_______________________________________________________________________________
# Oczekiwana stopa zwrotu z portfela rynkowego wynosi 18% a wariancja 
# tej stopy zwrotu jest równa 7%. Oczekiwana stopa zwrotu z akcji 
# spółki A wynosi 24%. Stopa zwrotu z aktywów wolnych od ryzyka to 4%. 
# Wyznacz kowariancję między stopą zwrotu z portfela rynkowego i stopa zwrotu 
# z portfela akcji spółki A.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
mu_m <- 0.18        
wariancja_m <- 0.07       
mu_a <- 0.24       
rf <- 0.04          

#mu_a=beta*(mu_m-rf)+rf -->  beta=(mu_a-rf)/(mu_m-rf)
beta_a <- (mu_a-rf)/(mu_m-rf)

#beta=cov/var --> cov=beta*var
kowariancja <- beta_a*wariancja_m
print(kowariancja)
#_______________________________________________________________________________
#
#------------------------------Zadanie 5.4--------------------------------------
#
#_______________________________________________________________________________
# Portfel inwestycyjny składa się z 5 akcji (od A1 do A5). 
# Współczynnik beta dla portfela wynosi 1,7. 
# Każda z akcji ma równy wartościowy udział w portfelu.
# Współczynnik beta dla akcji A1 wynosi 1,8. 
# Akcja A1 zostałą sprzedana i w jej miejsce zakupiono akcję X. 
# Ile powinien wynieść współczynnik beta dla nowo zakupionej akcji X, 
# aby współczynnik beta dla portfela osiągnął poziom 1,65?
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
waga <- 1/5                  #równy udział każdej akcji
beta_portfela_przed <- 1.7    
beta_A1 <- 1.8              
beta_portfela_po <- 1.65   

#wkład akcji A1 i pozostałych 
A1 <- waga*beta_A1
pozostale <- beta_portfela_przed - A1

#waga*beta_x = beta_portfela_po-wklad_reszty
x <- beta_portfela_po - pozostale
beta_x <- x/waga
print(beta_x)
#_______________________________________________________________________________
#
#------------------------------Zadanie 5.5--------------------------------------
#
#_______________________________________________________________________________
# Współczynnik beta akcji spółki ETA wynosi 1,2, a oczekiwana stopa zwrotu 
# z akcji tej spółki to 8%. Oczekiwana stopa zwrotu z portfela rynkowego 
# wynosi 7%. Korzystając z CAPM wyznacz wartość stopy wolnej od ryzyka. 
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
beta_eta <- 1.2
mu_eta <- 0.08   
mu_m <- 0.07     

#mu_eta - beta_eta*mu_m = rf*(1-beta_eta)
rf <- (mu_eta - beta_eta * mu_m) / (1 - beta_eta)
print(rf*100)
#_______________________________________________________________________________
#
#------------------------------Zadanie 5.6--------------------------------------
#
#_______________________________________________________________________________
# Kurs akcji A w dniu 1 stycznia 2023 to 120. Posiadacz akcji A 
# otrzymuje dywidendę wypłacana 1 lipca 2023 w wysokości 1 (na każdą akcję) 
# i ponownie w dniu 1 października 2023 w wysokości 2. 
# Stopa procentowa w roku 2023 wynosi 12% w skali roku dla każdego okresu
# (kapitalizacja ciągła). Cena akcji A w kontrakcie terminowym “forward” 
# z dostawą w dniu 1 listopada 2023 to 131. W obliczeniach załóż, że każdy 
# miesiąc to dokładnie 1/12 roku.
#
# (a) Uzasadnij, że w dniu 1 stycznia 2023 istniała możliwość arbitrażu.
#
# (b) Oblicz zysk z tego arbitrażu na dzień 1 listopada 2023. 
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

# podpunkt 5.5(a)





# podpunkt 5.5(b)





#_______________________________________________________________________________
#
#------------------------------Zadanie 5.7--------------------------------------
#
#_______________________________________________________________________________
# Jest 01.12.2024. Kurs akcji S wynosi 400. Wiadomo, że na każdą akcję S w
# dniu 1.01.2025 będzie wypłacana dywidenda w wysokości 15. Stopa wolna od
# ryzyka (kapitalizacja ciągła) wynosi 6% dla wszystkich okresów.
#
# (a) Jaka jest teoretyczna cena jednorocznego kontraktu forward na tę akcję?
# 
# (b) Pośrednik kwotuje kontakty na forward na tę akcję po 420
#     (prowizja wynosi 1 za kontrakt, płatne z góry). Jesteś arbitrażystą. 
#     Możesz się finansować po stopie 6,25% w skali roku i lokować wolne środki
#     finansowe wg stopy 5,75% w skali roku. Jak wygląda Twoja strategia?
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 

# podpunkt 5.6(a)





# podpunkt 5.6(b)




#_______________________________________________________________________________
#
#------------------------------Zadanie 5.8--------------------------------------
#
#_______________________________________________________________________________
# Cena spot srebra wynosi 48 USD za uncję. 
# Koszty przechowywania wynoszą 0.64 USD za uncję na rok 
# płatne kwartalnie z góry. Zakładając, że stopa procentowa w USD wynosi 
# 4.5% na rok (kapitalizacja ciągła) dla wszystkich okresów oblicz cenę srebra 
# w kontraktach futures z dostawą za 9 miesięcy.
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
S0 <- 48            
r <- 0.045         
T <- 9/12           
koszt_roczny <- 0.64
liczba_platnosci_w_roku <- 4
koszt_kwartalny <- koszt_roczny/liczba_platnosci_w_roku

#płatne "z góry" (t=0)i kontrakt na 9 mies (3 kwartały):
momenty_platnosci <- c(0, 0.25, 0.50)

#suma Z_k*exp(-r*s_k)
pv_koszt <- sum(koszt_kwartalny * exp(-r * momenty_platnosci))

#F=(S0+pv_koszt)*exp(r*T)
cena_futures <- (S0 + pv_koszt) * exp(r * T)
print(cena_futures)
#_______________________________________________________________________________
#
#------------------------------Zadanie 5.9--------------------------------------
#
#_______________________________________________________________________________
# Czy dla podanych kursów EUR/PLN możliwy jest arbitraż? 
# Jeśli tak, to podaj zysk z niego przy inwestycji 1 000 000 PLN.
#
#             Kupno (Bid)   Sprzedaż (Ask) 
#
#   Rynek 1     4.3157        4.3227 
#
#   Rynek 2     4.3257        4.3360 
#
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
#Tak - Arbitraż możliwy --> kupno_2 > sprzedaż_1
#Możemy taniej kupić EURO na Rynku 1 i drożej sprzedać na Rynku 2.
ask1 <- 4.3227   
bid2 <- 4.3257
inwestycja <- 1000000
kupno_euro <- inwestycja/ask1
sprzedaz_euro <- kupno_euro*bid2
zysk <- sprzedaz_euro - inwestycja
print(zysk)
#_______________________________________________________________________________
#
#------------------------------Zadanie 5.10--------------------------------------
#
#_______________________________________________________________________________
# Wiadomo, że kursy walut wynoszą
#
#   USD/EUR = 0.9405,
#   USD/JPY = 157.771,
#   EUR/JPY = 168.708.
#
# Czy jest tutaj możliwy arbitraż dla osoby posiadającej dolary? 
# Jeśli tak, to jaki byłby z niego zysk przy inwestycji 100 000 USD?
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
#Arbitraż możliwy ścieżką: 
#USD->EURO (*0.9405), 
#EURO->JPY (*168.709), 
#JPY->USD(/157.771)
inwestycja <- 100000
kurs_usd_euro <- 0.9405   
kurs_usd_jpy <- 157.771  
kurs_euro_jpy <- 168.708  

#USD->EURO
posiadane_euro <- inwestycja*kurs_usd_euro
#EURO->JPY 
posiadane_jpy <- posiadane_euro*kurs_euro_jpy
#JPY->USD 
koncowe_usd <- posiadane_jpy/kurs_usd_jpy

zysk <- koncowe_usd - inwestycja
#print(koncowe_usd)
print(zysk)

