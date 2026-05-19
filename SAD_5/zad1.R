#uruchamianie w windows powershell: 
#& - znak wywolania w PowerShell 
# & "C:\Program Files\R\R-4.5.3\bin\R.exe" CMD BATCH --vanilla "--args 25-April-owid-covid-data.csv" zad1.R output_zad1.txt
# --vanilla uruchamianie w czystym stanie 
#ZAD1 
args<-commandArgs(trailingOnly = TRUE) # trailingOnly = TRUE pobieramy tylko argumenty użytkownika

if(length(args)==0){
  stop("Brak argumentu wejsciowego")
}
# Wczytujemy plik CSV podany jako pierwszy argument
# args[1] oznacza pierwszy argument przekazany do programu
Covid_data<-read.csv(args[1], sep=",") 
# Wybieramy tylko dane dotyczące Polski
# iso_code == "POL" rekordy dla Polski
Poland_data<-with(Covid_data, Covid_data[iso_code=="POL", ]) #mozna dac inny iso_code dla innego kraju  
jpeg(
  "zad1_wykres_covid_pl.jpeg", 
  width=1000, 
  height=600
)
# Oś X - daty
# Oś Y - całkowita liczba przypadków
plot(as.Date(Poland_data$date),  # daty na osi X
     Poland_data$total_cases, # liczba przypadków na osi Y
     col = "red",
     main = "Liczba zakażonych SARS-COV-2 w Polsce", #tytul 
     ylab = "Liczba przypadków", #podpis osi X
     xlab = "data", #podpis osi Y 
     xlim = as.Date(c("2020-03-01", "2020-04-30")) #zakres dat 
)
#dodanie danych o liczbie zgonow 
lines(as.Date(Poland_data$date), 
      Poland_data$total_deaths, 
      type = "p", 
      col = "gray"
      )

legend("topleft", #legenda w lewym gornym rogu 
       cex = 0.8,
       c("przypadki potwierdzone", "przypadki śmiertelne"), # Opisy elementów legendy
       fill = c("red", "grey"),
       title = "Dane z covid.ourworldindata.org"
)

dev.off() # Zamykamy urządzenie graficzne