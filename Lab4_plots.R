#Zad1 
wybraneAuta<-head(cars, 10) 
plot(x=wybraneAuta$speed, # na osi X umieszczamy szybkość samochodów
     y=wybraneAuta$dist, # na osi Y umieszczamy dystans
     xlab='szybkosc',   # podpis osi X
     ylab='dystans',    # podpis osi Y
     main='wykres szybkosc vs dystans',  # tytuł wykresu
     col='green', #kolor punktow 
     pch=17 #trojkat
)
#Zad2 
plot(wybraneAuta, 
     type="p",  # type = "p" oznacza wykres punktowy
     main="type = 'p' - punkty"
     ) 
plot(wybraneAuta, 
     type="b",  # type = "b" oznacza punkty połączone liniami
     main="type = 'b' - punkty i linie"
     )
plot(wybraneAuta,
     type="h", # type = "h" oznacza linie
     main="type = 'h' - slupki"
     )
plot(wybraneAuta, 
     type="s", # type = "s" oznacza wykres schodkowy 
     main="type = 's' - schodki"
     ) 
#Zad3 
plot(wybraneAuta, 
     type="b", 
     bty="l",  # pudełko wykresu w kształcie litery L
     main = "bt ='l'"
     ) 
plot(wybraneAuta, 
     type="b", 
     bty="7", 
     main= "bty='7'" # pudełko wykresu w kształcie podobnym do cyfry 7
     ) 
plot(wybraneAuta, 
     type="b", 
     bty="c", 
     main="bty='c'" # pudełko wykresu w kształcie podobnym do litery C
     ) 
plot(wybraneAuta, 
     type = "b", 
     bty = "u", 
     main = "bty = 'u'" # pudełko wykresu w kształcie podobnym do litery U
     )
plot(wybraneAuta, 
     type = "b", 
     bty = "]", 
     main = "bty = ']'" # pudełko wykresu w kształcie prawego nawiasu kwadratowego
     ) 
#Zad4 
plot(x = wybraneAuta$speed, # na osi X szybkość
     y = wybraneAuta$dist,  # na osi Y dystans
     xlab = "szybkosc", # podpis osi X
     ylab = "dystans", # podpis osi Y
     main = "Wykres szybkosc vs dystans", # tytuł wykresu
     col = "blue", 
     pch = 16 # pełne kółka jako punkty
)
abline(v = mean(wybraneAuta$speed), # dodanie pionowej linii w miejscu średniej szybkości
       col="green", 
       lty=2, # typ linii: przerywana
       lwd=2) # grubość linii większa niż domyślna
#Zad5 
plot(wybraneAuta$speed, #wartosci szybkosci 
     xlab = "numer auta", # oś X oznacza numer samochodu w zbiorze
     ylab = "szybkość", # oś Y oznacza szybkość
     main = "Wykres szybkości",  # tytuł wykresu
     col = "blue", 
     pch = 20)

# Najszybsze
najszybsze <- wybraneAuta$speed[wybraneAuta$speed > 9]
#wybrane zostaja auta o szybkosci wiekszej niz 9 
idNajszybsze <- which(wybraneAuta$speed > 9) #pobranie numerow najszybszych samochodow 
points(idNajszybsze, 
       najszybsze, 
       col = "red", 
       pch = 17 # kształt punktów: trójkąt 
       )
# Najwolniejsze 
min_speed <- min(wybraneAuta$speed) 
id_min <- which(wybraneAuta$speed == min_speed) #indeksy samochodów o najmniejszej szybkości
min_values <- wybraneAuta$speed[id_min] #zapisujemy wartości najmniejszej szybkości

points(id_min,  # współrzędne X najwolniejszych samochodów
       min_values,  # współrzędne Y, czyli najmniejsza szybkość
       col = "purple", 
       pch = 15 # pch = 15 oznacza pełny kwadrat
       )
abline(h = mean(wybraneAuta$speed),  # dodanie poziomej linii średniej szybkości
       col="red"
       ) # kolor linii czerwony
text(2.5, 
     8.3, 
     "średnia szybkość", 
     col = "red"
     )

#dane potrzebne do zad 6 i zad 7  
wiekPrzypadkowychLudzi2<-data.frame(
  grupa=c("kobieta", "mezczyzna", "dziecko",
          "kobieta", "mezczyzna", "dziecko",
          "kobieta", "mezczyzna", "dziecko",
          "kobieta", "mezczyzna", "dziecko"),  
  wiek=c(27, 30, 5,
         25, 35, 10,
         29, 29, 7,
         40, 42, 15)
)
wiekPrzypadkowychLudzi2 #wyswietlenie ramki danych 
#Zad6 
boxplot(wiek~grupa,   # tworzymy wykres pudełkowy wieku w zależności od grupy
        data=wiekPrzypadkowychLudzi2, #wskazanie na ramke danych  
        horizontal=TRUE, #wykres poziomy tj. horyzontalny 
        col=c("green", "red", "blue"), #kolory pudelek 
        xlab="wiek", #podpis osi X
        ylab="grupa", #podpis osi Y 
        main="Wiek-wykres pudelkowy") #tytul wykresu  

#Zad 7 
par(mfrow=c(1,2)) #podzielenie okna: 1 wiersz i 2 kolumny 
boxplot(wiek~grupa, # pierwszy wykres: boxplot wieku względem grup
        data=wiekPrzypadkowychLudzi2, #źrodlo danych 
        col=c("blue", "green", "pink"), # kolory pudełek
        xlab="grupa",  # podpis osi X
        ylab="wiek", # podpis osi Y
        main="Boxplot") # tytuł pierwszego wykresu

stripchart(wiek~grupa,  # drugi wykres: stripchart wieku względem grup
           data=wiekPrzypadkowychLudzi2, # źródło danych
           vertical=TRUE, # wykres ma być pionowy
           pch=16, # punkty jako pełne kółka
           col=c("blue", "green", "red"), # kolory punktów
           xlab="grupa", # podpis osi X
           ylab="wiek", # podpis osi Y
           main="Stripchart") #tytul  
par(mfrow=c(1,1)) # przywrócenie standardowego układu

#Zad 8 
#install.packages("plotrix") 
library(plotrix) 
pewneStatystyki <- data.frame(
  grupa=c("lubi czekolade", "nie lubi czekolady", "brak opinii"), 
  licznosc=c(86,30,9) 
)
pie3D(pewneStatystyki$licznosc, # wartości liczbowe do wykresu kołowego 3D 
      labels=pewneStatystyki$grupa, #etykiety 
      main="Jak bardzo lubimy czekolade", #tytul wykresu kolowego 
      col=c('blue', 'green', 'red') #kolory 
) 
#Zad9 
# Dane z przykładu 6.1
pewneStatystyki <- data.frame(
  grupa = c("lubi czekolade", "nie lubi czekolady", "brak opinii"),
  licznosc = c(86, 30, 9)
)
# Obliczenie sumy wszystkich odpowiedzi
suma <- sum(pewneStatystyki$licznosc)
# Obliczenie procentowego udziału każdej grupy
procenty <- round(pewneStatystyki$licznosc / suma * 100, 1)
# Etykiety na wykresie kołowym
etykiety <- paste(procenty, "%")
# Opisy do legendy
opis_legendy <- paste(pewneStatystyki$grupa,
                      pewneStatystyki$licznosc)
# Zapisanie starych ustawień graficznych
stare_par <- par(no.readonly = TRUE)

# Funkcja par() pozwala zmieniać ustawienia graficzne.
# mar ustawia marginesy 
# Tutaj ustawiamy większy dolny margines, czyli 7,
# ponieważ pod wykresem umieszczam legendę.
par(mar = c(7, 4, 4, 2))

# Wykres kołowy
pie(pewneStatystyki$licznosc,
    main = "Jak bardzo lubimy czekolade?",
    labels = etykiety,
    col = c("#99cc00", "#660099", "#0047b3"),
    cex = 0.9) # rozmiar tekstu etykiet na wykresie

# Legenda pod wykresem
# xpd = TRUE pozwala rysować legendę poza standardowym obszarem wykresu
legend("bottom",  # legenda umieszczona na dole
       inset = c(0, -0.25), #przesuniecie legendy w doł
       xpd = TRUE,
       horiz = FALSE,
       cex = 0.8,
       legend = opis_legendy,
       fill = c("#99cc00", "#660099", "#0047b3"),
       title = "legenda",
       bty = "n")

# Przywrócenie poprzednich ustawień graficznych
par(stare_par)
#Zad 10 
library(igraph) 
wierzcholki<-c(1,2,3,4,5,6,7,8) # Tworzymy wektor z numerami wierzchołków grafu.
# Losujemy 5 wartości z wektora wierzcholki.
# replace = TRUE oznacza, że ta sama liczba może zostać wylosowana kilka razy.
v1<-sample(wierzcholki, 12, replace=TRUE) 
v2<-sample(wierzcholki, 12, replace=TRUE)
krawedzie<-data.frame(v1, v2)
# Ramka danych z dwiema kolumnami: v1 i v2.
# Każdy wiersz tej tabeli oznacza jedną krawędź grafu.
krawedzie 
#usuniecie petli wlasnych 
krawedzie<-krawedzie[krawedzie$v1!=krawedzie$v2, ] 
#utworzenie grafu nieskierowanego 
graf<-graph_from_data_frame(krawedzie, directed=FALSE) 
#zapis do pliku jpeg 
jpeg("losowy_graf.jpeg",  
     width=1200,  # szerokość obrazka w pikselach
     height=900, # wysokość obrazka w pikselach
     quality = 100  # jakość obrazka 
     ) 
#rysunek grafu 
plot(
  graf, 
  main="Losowy graf ", # tytuł wykresu
  vertex.color="red", # kolor wierzchołków
  vertex.size=35, # rozmiar wierzchołków
  edge.color="black", # kolor krawędzi
  edge.width=3
)
#zamkniecie 
dev.off() 