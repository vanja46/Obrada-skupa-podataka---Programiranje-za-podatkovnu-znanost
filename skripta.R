install.packages("tidyverse")
install.packages("lubridate")
install.packages("ggplot2")
install.packages("dplyr")
install.packages("ggmap")
library(tidyverse)
library(lubridate)
library(dplyr)
library(ggplot2)
library(ggmap)

register_google(key = "AIzaSyAyQsuqhwDUOw6_S6uhlaSXbIYfdqBlWMc")

# Učitavanje podataka i prevođenje imena stupaca na engleski
data <- read.csv("turkey_earthquakes(1915-2021).csv", sep = ";", header = TRUE)
colnames(data) <- c("Id", "Earthquake code", "Occurrence Date", "Occurrence Time","Latitude", "Longitude", "Depth (km)", "xM", "MD","ML", "Mw", "Ms", "Mb", "Type", "Location")

# Povezivanje datuma i vremena u datetime kako bi preciznije kasnije dobili
# prosjecno vrijeme između pojavljivanja potresa
data <- unite(data, `Occurrence DateTime`, `Occurrence Date`, `Occurrence Time`, sep=" ")
data$`Occurrence DateTime` <- ymd_hms(data$`Occurrence DateTime`)


#Stvaranje podskupa stupaca koji će se koristiti
data_subset <- data %>% select(Id, `Occurrence DateTime`,Latitude, Longitude, `Depth (km)`, xM)
data_subset <- drop_na(data_subset) #dropa samo jednu vrijednost

#Dodavanje stupca koji sadrži samo godine, kako bi kasnije lakše radili 
#analize i vizualizacije bazirane na godinama
data_subset$`Occurrence Year` <- year(data_subset$`Occurrence DateTime`)

#Mijenjanje redolsijeda stupaca
data_subset <- data_subset %>% select(Id, `Occurrence Year`, `Occurrence DateTime`,Latitude, Longitude, `Depth (km)`, xM)

#Dodavanje novog stupca koji klasificira potrese. Stupac je tipa factor
thresholds <- c(1.0, 2.9, 3.9, 4.9, 5.9, 6.9, 7.9, Inf)
labels <- c("micro", "minor", "light", "moderate", "strong", "major", "great")
data_subset$Classification <- cut(data_subset$xM, breaks = thresholds, labels = labels, left=FALSE)


#Dodavanje novog stupca sadrži vrijeme između pojavljivanja potresa
data_subset <- data_subset %>%
  mutate(`Time between earthquakes` = lag(data_subset$`Occurrence DateTime`) %>% difftime(data_subset$`Occurrence DateTime`, units = "secs") %>%
           round() %>%
           seconds_to_period())
data_subset <- drop_na(data_subset) #dropa samo jednu vrijednost

#Mijenjanje redolsijeda stupaca
data_subset <- data_subset %>% select(Id, `Occurrence Year`, `Occurrence DateTime`,`Time between earthquakes`,Latitude, Longitude, `Depth (km)`, xM, Classification)


# Dodavanje novog stupca koji kategorizira datum po desetljećima.
breaks <- c(1910, 1920,1930,1940,1950,1960,1970,1980,1990,2000,2010,2020,2030)
labels <- c("1910s","1920s","1930s","1940s","1950s","1960s","1970s","1980s", "1990s", "2000s", "2010s", "2020s")
data_subset$Decade <- cut(data_subset$`Occurrence Year`, breaks = breaks, labels = labels, right = FALSE)


#Mjere centralne tendencije i razdioba frekvencija varijable
average_time_between_earthquakes = as.numeric(data_subset$`Time between earthquakes`) %>% mean() %>% seconds_to_period() %>% as.character()
average_magnitude = mean(data_subset$xM)
average_depth = mean(data_subset$`Depth (km)`)
freq_table_class <- table(data_subset$Classification)

#Linijski graf koji prikazuje potrese i njihove magnitude kroz vrijeme
ggplot(data_subset, aes(x = `Occurrence DateTime`, y = xM )) +
  geom_point() +
  labs(x = "Year", y = "Earthquake magnitude", title = "Earthquake magnitude by year in Turkey")

#Stupčasti graf koji prikazuje broj potresa po desetljećima
ggplot(data_subset, aes(x = Decade)) +
  geom_bar(stat = "count") +
  labs(x = "Decade", y = "Earthquake count", title = "Number of earthquakes by decade")

#Stupčasti graf koji prikazuje broj srednjih ili većih potresa po desetljećima
data_moderate_and_higher = data_subset %>% filter(!(Classification %in% c("micro", "minor", "light")))
ggplot(data_moderate_and_higher, aes(x = Decade)) +
  geom_bar(stat = "count") +
  labs(x = "Decade", y = "Earthquake count", title = "Number of moderate and higher earthquakes by decade")

#Geografska karta sa svim potresima
map <- get_map(location = c(lon = mean(data_subset$Longitude), lat = mean(data_subset$Latitude)), zoom = 5)
ggmap(map) +
  geom_point(data = data_subset, aes(x = Longitude, y = Latitude, size = xM), color = "black", alpha = 0.5) +
  scale_size(range = c(0.01, 2))

#Geografska karta sa potresima srednje jačine i jačima
ggmap(map) +
  geom_point(data = data_moderate_and_higher, aes(x = Longitude, y = Latitude, size = xM), color = "black", alpha = 0.5) +
  scale_size(range = c(0.01, 2))