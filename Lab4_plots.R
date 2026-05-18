#Zad1 
wybraneAuta<-head(cars, 10) 
plot(x=wybraneAuta$speed, y=wybraneAuta$dist, 
     xlab='szybkosc', 
     ylab='dystans', 
     main='wykres szybkosc vs dystans', 
     col='green', #kolor punktow 
     pch=17 #trojkat
)
#Zad2 
plot(wybraneAuta, type="p", main="type = 'p' - punkty") 
plot(wybraneAuta, type="b", main="type = 'b' - punkty i linie")
plot(wybraneAuta, type="h", main="type = 'h' - slupki")
plot(wybraneAuta, type="s", main="type = 's' - schodki") 
#Zad3 
plot(wybraneAuta, type="b", bty="l", main = "bt ='l'") 
plot(wybraneAuta, type="b", bty="7", main= "bty='7'") 
plot(wybraneAuta, type="b", bty="c", main="bty='c'") 
plot(wybraneAuta, type = "b", bty = "u", main = "bty = 'u'")
plot(wybraneAuta, type = "b", bty = "]", main = "bty = ']'") 
#Zad4 
plot(x = wybraneAuta$speed, y = wybraneAuta$dist,
     xlab = "szybkosc", ylab = "dystans",
     main = "Wykres szybkosc vs dystans",
     col = "blue", 
     pch = 16 
)
abline(v = mean(wybraneAuta$speed), col="green", lty=2, lwd=2) # v - wertykalnie, h - horyzontalnie
#Zad5 
plot(wybraneAuta$speed,
     xlab = "numer auta",
     ylab = "szybkość",
     main = "Wykres szybkości",
     col = "blue", pch = 20)

# Najszybsze
najszybsze <- wybraneAuta$speed[wybraneAuta$speed > 9]
idNajszybsze <- which(wybraneAuta$speed > 9)
points(idNajszybsze, najszybsze, col = "red", pch = 17)
# Najwolniejsze 
min_speed <- min(wybraneAuta$speed)
id_min <- which(wybraneAuta$speed == min_speed)
min_values <- wybraneAuta$speed[id_min]

points(id_min, min_values, col = "purple", pch = 15)

abline(h = mean(wybraneAuta$speed), col="red")
text(2.5, 8.3, "średnia szybkość", col = "red")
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
wiekPrzypadkowychLudzi2 
#Zad6 
boxplot(wiek~grupa, 
        data=wiekPrzypadkowychLudzi2, 
        horizontal=TRUE, 
        col=c("green", "red", "blue"), 
        xlab="wiek",
        ylab="grupa", 
        main="Wiek-wykres pudelkowy") 

#Zad 7 
par(mfrow=c(1,2)) 
boxplot(wiek~grupa, 
        data=wiekPrzypadkowychLudzi2, 
        col=c("lightblue", "lightgreen", "lightpink"), 
        xlab="grupa", 
        ylab="wiek", 
        main="Boxplot") 
stripchart(wiek~grupa, 
           data=wiekPrzypadkowychLudzi2, 
           vertical=TRUE, 
           pch=16, 
           col=c("blue", "green", "red"), 
           xlab="grupa", 
           ylab="wiek", 
           main="Stripchart") 
par(mfrow=c(1,1)) 

#Zad 8 
install.packages("plotrix") 
library(plotrix) 
pewneStatystyki <- data.frame(
  grupa=c("lubi czekolade", "nie lubi czekolady", "brak opinii"), 
  licznosc=c(86,30,9) 
)
pie3D(pewneStatystyki$licznosc, 
      labels=pewneStatystyki$grupa, 
      main="Jak bardzo lubimy czekolade", 
      col=c('blue', 'green', 'red')
) 
#Zad9 
suma<-sum(pewneStatystyki$licznosc) 
procenty<-round(pewneStatystyki$licznosc/suma * 100,1) 
etykiety<-paste(pewneStatystyki$grupa, "-", procenty, "%") 
pie(pewneStatystyki$licznosc, 
    main = "Jak bardzo lubimy czekolade?", 
    labels=etykiety, 
    col=c("blue", "green", "red")) 
legend("topright", 
       cex=0.8, 
       legend=pewneStatystyki$grupa, 
       fill=c("blue", "green", "red"), 
       title="legenda") 
#Zad 10 
oceny<-sample(c(2,3,3.5, 4, 4.5, 5), 100, replace=TRUE) 
jpeg("oceny.jpeg", width=600, height=400) 
hist(oceny, 
     col="skyblue", 
     border="darkblue", 
     main="Oceny", 
     xlab="ocena", 
     ylab="liczba ocen") 
dev.off() 