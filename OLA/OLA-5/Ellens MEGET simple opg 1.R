# ============================================================
# Opsætning
# ============================================================

library(readr)
library(dplyr)
library(RMariaDB)
library(DBI)
distance <- read_csv("C:/Users/Bruger/OneDrive/Dokumenter/Dataanalyse/R/DALE_group_11_2026/OLA/OLA-5/distance opgave 1.csv")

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

# Finder middelværdien alle afstande for hvert af minutterne med målinger
# Viser hvornår der har været mennesker
people <- aggregate(distance_cm ~ time, data = dist_test, FUN = mean)

# lav LANGT bedre plot
plot(people$time, people$distance_cm)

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

# tabellen kan nu ses i mysql i serveren
