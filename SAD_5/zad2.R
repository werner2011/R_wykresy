setwd("C:/Users/HP/Documents/SAD_5") # katalog roboczy

getwd()
list.files() 

# Zadanie 3

dane <- read.csv("SelectedPolandData.csv", sep = ",")

# Funkcja sprawdzająca kolumny numeryczne

sprawdz_kolumny <- function(dane) {
  
  for (i in 1:ncol(dane)) {
    
    if (is.numeric(dane[, i])) {
      
      print(names(dane)[i])
      
      minimum <- min(dane[, i])
      maksimum <- max(dane[, i])
      srednia <- mean(dane[, i])
      
      print(paste("Minimum:", minimum))
      print(paste("Maksimum:", maksimum))
      print(paste("Średnia:", srednia))
    }
  }
}

sprawdz_kolumny(dane)

# Wiersze o parzystych indeksach

parzyste <- dane[seq(2, nrow(dane), 2), ]

print("Wiersze o parzystych indeksach:")
print(parzyste)

# Dane, gdzie total_cases < 100 i total_deaths == 0

wybrane <- dane[dane$total_cases < 100 & dane$total_deaths == 0, ]

print("Dane, gdzie total_cases < 100 i total_deaths == 0:")
print(wybrane)

print("Liczba takich rekordów:")
print(nrow(wybrane))

# Wykres dla wybranych danych

jpeg("zad3_wykres.jpg", width = 1000, height = 600)

plot(as.Date(wybrane$date), wybrane$total_cases, col = "red",
     main = "Liczba przypadków COVID-19 poniżej 100",
     ylab = "Całkowita liczba przypadków",
     xlab = "data"
)

dev.off()
# Zadanie 2
oceny <- read.csv("ocenyS.csv", sep = ",")
# Srednia dla kazdego studenta
dodaj_srednia <- function(dane) {
  srednie <- c()
  for (i in 1:nrow(dane)) {
    suma <- 0
    for (j in 3:7) {
      suma <- suma + dane[i, j]
    }
    srednia <- suma / 5
    srednie[i] <- srednia
  }
  
  dane$srednia <- srednie
  
  return(dane)
}

oceny <- dodaj_srednia(oceny)
write.csv(oceny, file = "ocenyS_srednie.csv")

# Znalezienie studenta z najwyższą średnią

najwyzsza_srednia <- oceny$srednia[1]
numer_najlepszego <- 1

for (i in 2:nrow(oceny)) {
  if (oceny$srednia[i] > najwyzsza_srednia) {
    najwyzsza_srednia <- oceny$srednia[i]
    numer_najlepszego <- i
  }
}

print("Student z najwyższą średnią:")
print(oceny[numer_najlepszego, ])

# Wykres średnich

kolory <- rep("lightblue", nrow(oceny))
kolory[numer_najlepszego] <- "red"

jpeg("zad2_wykres_srednich.jpg", width = 1000, height = 600)

barplot(oceny$srednia,
        main = "Średnia ocen dla każdego studenta",
        ylab = "Średnia ocen",
        names.arg = oceny[, 1],
        las = 2,
        cex.names = 0.8,
        col = kolory,
        border = "black"
)

legend("topright",
       cex = 0.8,
       c("najwyższa średnia", "pozostali studenci"),
       fill = c("red", "lightblue")
)

dev.off()