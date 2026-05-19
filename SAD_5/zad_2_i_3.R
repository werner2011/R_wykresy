#ZAD 2 i 3 
# Ustawienie katalogu roboczego, czyli folderu, w którym R szuka i zapisuje pliki
setwd("C:/Users/HP/Documents/SAD_5")
#getwd() #czy sa pliki
#list.files()
# Przygotowanie danych - studentow i ocen 
studenci <- c("Student_1", "Student_2", "Student_3", "Student_4", "Student_5",
              "Student_6", "Student_7", "Student_8", "Student_9", "Student_10",
              "Student_11", "Student_12", "Student_13", "Student_14", "Student_15",
              "Student_16", "Student_17", "Student_18", "Student_19", "Student_20")
oceny_mozliwe <- c(2, 3, 3.5, 4, 4.5, 5)

# ramka danych z ocenami, replace - oceny mogą się powtarzac 
oceny <- data.frame(
  Student = studenci,
  Matematyka = sample(oceny_mozliwe, 20, replace = TRUE), #wylosowanie 20 ocen 
  Biologia = sample(oceny_mozliwe, 20, replace = TRUE),
  Chemia = sample(oceny_mozliwe, 20, replace = TRUE),
  Programowanie = sample(oceny_mozliwe, 20, replace = TRUE),
  Statystyka = sample(oceny_mozliwe, 20, replace = TRUE)
)

# Zapisujemy utworzony plik z ocenami do pliku CSV
write.csv(oceny, file = "oceny_example.csv", row.names = FALSE)
# Wczytujemy dane z pliku CSV
oceny <- read.csv("oceny_example.csv", sep = ",")

oceny 
# Funkcja licząca średnią dla każdego studenta
dodaj_srednia <- function(dane) {
  # pusty wektor, w którym będą zapisane średnie
  srednie <- c()
  # Pętla przechodzi przez każdy wiersz (studenta) 
  for (i in 1:nrow(dane)) { #nrow zwraca liczbe wierszy w ramce danych 
    suma <- 0
    # Pętla przechodzi przez kolumny z ocenami
    # Kolumny 2:6  5 przedmiotów
    for (j in 2:6) {
      suma <- suma + dane[i, j]
    }
    # Obliczamy średnią arytmetyczną z 5 ocen
    srednia <- suma / 5
    # Zapisujemy średnią do wektora
    srednie[i] <- srednia
  }
  
  # Dodajemy nową kolumnę ze średnią do ramki danych
  dane$srednia <- srednie
  return(dane)
}

# Wywołujemy funkcję i zapisujemy wynik w zmiennej oceny
oceny <- dodaj_srednia(oceny)
# Zapisujemy dane z dodatkową kolumną srednia do nowego pliku CSV
write.csv(oceny, file = "oceny_ex_srednie.csv", row.names = FALSE)

# Zakładamy, że pierwszy student ma najwyższą średnią
najwyzsza_srednia <- oceny$srednia[1]

# Zapamiętujemy numer najlepszego studenta
numer_najlepszego <- 1

# Sprawdzamy kolejnych studentów
for (i in 2:nrow(oceny)) {
  # Jeżeli aktualny student ma większą średnią niż dotychczas najwyższa,
  # to aktualizujemy najwyższą średnią i numer najlepszego studenta
  if (oceny$srednia[i] > najwyzsza_srednia) {
    najwyzsza_srednia <- oceny$srednia[i]
    numer_najlepszego <- i
  }
}
print("Student z najwyzsza srednia:")
print(oceny[numer_najlepszego, ])
# Tworzymy kolory dla słupków na wykresie
# Domyślnie każdy student będzie miał kolor niebieski
kolory <- rep("blue", nrow(oceny))

# Student z najwyższą średnią będzie oznaczony kolorem czerwonym
kolory[numer_najlepszego] <- "red"
jpeg("zad2_wykres_srednich.jpg", width = 1000, height = 600)
# Tworzymy wykres słupkowy średnich ocen
barplot(oceny$srednia,
        main = "Srednia ocen dla kazdego studenta",
        ylab = "Srednia ocen",
        names.arg = oceny$Student,
        las = 2, #las ustawia podpisy pionowe, dla czytelnosci, standardowo jest to 0 
        cex.names = 0.8, #rozmiar tekstu 
        col = kolory,
        border = "black"
)

# Dodajemy legendę do wykresu
legend("topright",
       cex = 0.8,
       c("najwyzsza srednia", "pozostali studenci"),
       fill = c("red", "blue")
)
dev.off()
#ZAD3
# Wczytujemy dane z pliku SelectedPolandData.csv
dane <- read.csv("SelectedPolandData.csv", sep = ",")
# Funkcja sprawdzająca, które kolumny są numeryczne
sprawdz_kolumny <- function(dane) {
  # Pętla przechodzi przez wszystkie kolumny w ramce danych
  for (i in 1:ncol(dane)) {
    # Sprawdzamy, czy dana kolumna jest numeryczna
    if (is.numeric(dane[, i])) {
      # Wypisujemy nazwę kolumny
      print(names(dane)[i])
      # Obliczamy wartość minimalną w kolumnie
      minimum <- min(dane[, i])
      # Obliczamy wartość maksymalną w kolumnie
      maksimum <- max(dane[, i])
      # Obliczamy wartość średnią w kolumnie
      srednia <- mean(dane[, i])
      # Wypisanie wynikow
      print(paste("Minimum:", minimum))
      print(paste("Maksimum:", maksimum))
      print(paste("Srednia:", srednia))
    }
  }
}
sprawdz_kolumny(dane)

# Wybieramy wiersze o parzystych indeksach: 2, 4, 6, 8 
parzyste <- dane[seq(2, nrow(dane), 2), ] #parzyste wiersze i wszystkie kolumny 
print("Wiersze o parzystych indeksach:")
print(parzyste)

# Wybieramy dane, gdzie:
# total_cases jest mniejsze niż 100
# oraz total_deaths jest równe 0
wybrane <- dane[dane$total_cases < 100 & dane$total_deaths == 0, ]

# Wypisujemy wybrane dane
print("Dane, gdzie total_cases < 100 i total_deaths == 0:")
print(wybrane)
# Wypisujemy liczbę takich rekordów
print("Liczba rekordow:")
print(nrow(wybrane)) 

jpeg("zad3_wykres.jpg", width = 1000, height = 600)

plot(as.Date(wybrane$date), #wartosci na osi X, kolumna date z wybrane 
     #as.Date zmienia format na daty 
     wybrane$total_cases, #wartosci na osi Y - liczba przypadkow 
     type="b", 
     col = "red",
     main = "Liczba przypadkow COVID-19 ponizej 100",
     ylab = "Calkowita liczba przypadkow",
     xlab = "data"
)
dev.off()