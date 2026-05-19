#!/usr/bin/env Rscript

args = commandArgs(trailingOnly=TRUE)
if (length(args)==0) {
  stop("Należy podać co najmniej jeden argument wejściowy")
}

PolandData <- read.csv(file=args[1], header=TRUE)


jpeg("grafika_trybWsadowy.jpg", width = 1000, height = 600) 
plot(as.Date(PolandData$date), PolandData$total_cases, col = "red", 
     main = "Liczba zarazonych na SARS-COV-2",
     ylab = "Liczba przypadkow",
     xlab = "data",
     xlim = as.Date(c("2020-03-01", "2020-04-30"))
)
lines(as.Date(PolandData$date), PolandData$total_deaths, type = "p", col = "gray")
legend("topleft", 
       cex = 0.8,
       c("przypadki potwierdzone", "przypadki śmiertelne"), 
       fill = c("red", "grey"),
       title = "Dane z covid.ourworldindata.org (25.04.2020)"
)
dev.off()
