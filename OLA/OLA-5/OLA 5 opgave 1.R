# ============================================================
# Opsætning
# ============================================================

library(readr)
library(dplyr)
library(RMariaDB)
library(DBI)
library(ggplot2)

# ============================================================
# Hvor mange "mennesker" har passeret sensoren
# ============================================================

# Hent tabel via min egen remote server
afstand <- dbConnect(MariaDB(),
                     host = "16.192.170.44",
                     user = "remote",
                     password = "Kurtwerner123!",
                     db = "Sensor",
                     port = "3306")

# Alt dataen kommer via et sql dump fra wulf
data <- dbGetQuery(afstand, "select * from measurements")

dbDisconnect(afstand)

# Jeg ved alle mine testkørsler ligger mellem minut 15:19 og 15:23
# Der laves en kolonne der hedder tid, der omregner tiden fra unix timestamp

# origin refererer til det er unix. Det skal divideres med 1000 da det er i milisekunder
options(digits.secs = 3)
data$tid <- as.POSIXct(data$measured_at / 1000, 
                       origin = "1970-01-01", 
                       tz = "Europe/Copenhagen")

# Laver en regel om, at hvis sensoren måler noget med en afstand mindre end 100cm
# betyder det der er en person
data$person <- ifelse(data$distance_cm < 100, T, F)

# Tidsintervallet for første testkørsel. Vi ved der er lavet 10 målinger
start1 <- as.POSIXct("2026-12-03 15:19:00.542", tz = "Europe/Copenhagen")
slut1  <- as.POSIXct("2026-12-03 15:20:48.299", tz = "Europe/Copenhagen")

# Tidsintervallet for anden testkørsel. Vi ved der er lavet 10 målinger
start2 <- as.POSIXct("2026-12-03 15:22:00.025", tz = "Europe/Copenhagen")
slut2  <- as.POSIXct("2026-12-03 15:22:59.924", tz = "Europe/Copenhagen")

# Gemmer alt inden for den givne tidsperiode for de 2 testkørsler
test_data1 <- subset(data, tid >= start1 & tid <= slut1)
test_data2 <- subset(data, tid >= start2 & tid <= slut2)

# Der dukker flere målinger op med en afstand på præcis 6.84 cm.
# De anses som outliers ligesom målingerne på -1.
test_data1 <- test_data1[test_data1$distance_cm > 0,]
test_data1 <- test_data1[!test_data1$distance_cm == 6.84,]

test_data2 <- test_data2[test_data2$distance_cm > 0,]
test_data2 <- test_data2[!test_data2$distance_cm == 6.84,]

# Der laves en kolonne der hedder interval for begge,
# Så det kan ses hvad der hører sammen når de 2 datasæt sammenlægges
test_data1$interval <- "Interval 1"
test_data2$interval <- "Interval 2"

# De 2 datasæt sammenlægges
dist_test <- rbind(test_data1, test_data2)

# Der laves nu et loop, der samler alle TRUE målinger der kommer i træk,
# som den samme måling, hvis der er mindre end 12 cm mellem målingerne
# grunden til 12, er at der var nogen der havde lige præcis 10,5 cm mellem sig
samlet_data <- data.frame()
i <- 1

while (i <= nrow(dist_test)) {
  if (dist_test$person[i] == TRUE) {
    start <- i
    
    while (
      i < nrow(dist_test) &&
      dist_test$person[i + 1] == TRUE &&
      abs(dist_test$distance_cm[i + 1] - dist_test$distance_cm[i]) < 12
    ) {
      i <- i + 1
    }
    
    samlet_data <- rbind(samlet_data, data.frame(
      tid = mean(dist_test$tid[start:i]),
      distance_cm = mean(dist_test$distance_cm[start:i]),
      interval = dist_test$interval[start]
    ))
  }
  i <- i + 1
}

# Der laves nu et plot af de personer der er observeret over tid
ggplot(
  samlet_data,
  aes(x = tid, y = distance_cm, color = interval)
) +
  geom_segment(
    aes(xend = tid, y = 0, yend = distance_cm),
    alpha = 0.5
  ) +
  geom_point(size = 2) +
  scale_x_datetime(
    date_labels = "%H:%M:%S",
    breaks = seq(
      min(samlet_data$tid),
      max(samlet_data$tid),
      by = "15 sec"
    )
  ) +
  labs(
    x = "Tidspunkt",
    y = "Distance (cm)",
    title = "Distance målt for hver person",
    color = "Tidsinterval",
    caption = "kilde: Arduino, sensor, wulf sql dump og egne beregninger"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )
