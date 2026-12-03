# ============================================================
# Opsætning
# ============================================================

library(readr)
library(dplyr)
library(RMariaDB)
library(DBI)
distance <- read_csv("distance_opgave_1_rettet.csv")

# ============================================================
# Hvor mange "mennesker" har passeret sensoren
# ============================================================

# gemmer en ny dataframe hvor alle NA værdier sættes til 0.
dist_new <- distance
dist_new$distance_cm <- ifelse(is.na(dist_new$distance_cm), 0, dist_new$distance_cm)

dist_new$time[1]
dist_new$date[1]

# Gemmer en ny dataframe der fjerner alle NA værdier. Bruges til plot
dist_test <- na.omit(distance)

# Beregn tidsforskel mellem observationer (i sekunder)
tidsforskel <- c(0, diff(dist_test$time))

# Opret grupper. cumsum er kumulativ sum
dist_test$person <- cumsum(tidsforskel > 25) + 1

dist_test[1,]

# lav LANGT bedre plot
plot(dist_test$time, dist_test$distance_cm)

library(ggplot2)

ggplot(dist_test, aes(x = time, y = distance_cm, group = person)) +
  geom_line() +
  geom_point() +
  labs(
    x = "Tid",
    y = "Distance (cm)",
    title = "Distance målt for hver person"
  ) +
  theme_minimal()

# ============================================================
# Lav create statement til sql server
# ============================================================

#CREATE SCHEMA IF NOT EXISTS afstandssensor
#DEFAULT CHARACTER SET utf8mb4;
#USE afstandssensor;

#CREATE TABLE measurements (
#  id bigint AUTO_INCREMENT PRIMARY KEY,
#  timestamps     datetime(3) default current_timestamp(3),
#  location      VARCHAR(255),
#  distance_cm    double,
#  measured_at VARCHAR(255)
#);


# ============================================================
# Indsæt data i sql tabel
# ============================================================

# Hent tabel via min egen remote server
afstand <- dbConnect(MariaDB(),
                host = "16.192.170.44",
                user = "remote",
                password = "Kurtwerner123!",
                db = "afstandssensor",
                port = "3306")

# tjek den kan finde tabellen
dbGetQuery(afstand, "select * from measurements limit 10")

# lav dataframet med værdierne der skal indsættes. Hvad er measured_at???
dataframe <- data.frame(
  id = 1:nrow(dist_new),
  timestamps = paste0(dist_new$date," ", dist_new$time),
  location = "Gulbergsgade lab",
  distance_cm = dist_new$distance_cm,
  measured_at = "Sensor"
)

# indsæt værdier i tabellen
dbWriteTable(afstand, "measurements", dataframe, append = T)

dbDisconnect(afstand)
# tabellen kan nu ses i mysql i serveren
