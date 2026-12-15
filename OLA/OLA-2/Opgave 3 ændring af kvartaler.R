# ØV DE TO TING, LÆREREN SPURGTE ELLEN OM
# Små tal, som du kan regne efter i hovedet. Kræver ingen pakker og intet internet.

# 1. FRA MÅNEDER TIL KVARTALER -------------------------------------------------

maaned <- data.frame(
  Dato  = as.Date(c("2009-01-01", "2009-02-01", "2009-03-01",
                    "2009-04-01", "2009-05-01", "2009-06-01")),
  value = c(-9.1, -11.3, -11.7, -4.4, -4.7, -5.5)     # DST's forbrugertillid
)

# Trin 1: giv hver måned datoen for kvartalets første dag
maaned$Kvartal <- as.Date(cut(maaned$Dato, "quarter"))
maaned    # januar, februar og marts har nu samme Kvartal

# Trin 2: tag gennemsnittet for hvert kvartal
aggregate(value ~ Kvartal, data = maaned, FUN = mean)
mean(c(-9.1, -11.3, -11.7))    # samme svar i hånden: -10,7

# 2. ÅRLIG REALVÆKST -----------------------------------------------------------

# Forbruget i mia. kr. (2020-priser), 1. kvt. 2008 til 4. kvt. 2009
x <- c(238.6, 239.5, 235.8, 226.5, 224.5, 227.0, 227.4, 226.4)
n <- length(x)

x[5:n]          # kvartalerne i 2009
x[1:(n - 4)]    # de samme kvartaler i 2008

# Del nu med året før, træk 1 fra, og gang med 100 for at få pct.
(x[5:n] / x[1:(n - 4)] - 1) * 100

(224.5 / 238.6 - 1) * 100      # første tal i hånden: -5,91 pct.

# Hvorfor 4 tilbage?    Der er 4 kvartaler på et år.
# Hvorfor minus 1?      224,5 / 238,6 = 0,941. Minus 1 giver ændringen: -0,059.
# Hvorfor realvækst?    Tallene er i faste priser, så prisstigninger er fjernet.
# Hvorfor året før?     Så sammenligner vi samme årstid, fx jul med jul.


# BACKUP, HVIS DKSTAT DRILLER
# Henter de samme tre tabeller direkte fra Danmarks Statistiks API og gemmer dem
# i ola2_data.rds. Kør derefter OLA2_opgave3_samlet.R, som selv finder filen.
# Koden bruger kun almindelig R, så der skal ikke installeres noget.

hent_dst <- function(tabel, valg) {
  # valg er teksten med de koder, vi vil have, fx "INDIKATOR=F1,F2&Tid=*"
  # CodeAndValue giver både kode og tekst, ligesom dkstat gør
  url <- paste0("https://api.statbank.dk/v1/data/", tabel,
                "/CSV?lang=da&valuePresentation=CodeAndValue&", valg)
  
  # read.csv2() passer til semikolon og decimalkomma. ".." betyder manglende tal.
  d <- read.csv2(url, na.strings = "..", fileEncoding = "UTF-8-BOM")
  
  # Tiden står som "2009M01 2009M01" eller "2009K1 2009K1". Lav den om til en dato.
  aar <- substr(d$TID, 1, 4)
  typ <- substr(d$TID, 5, 5)                             # M = måned, K = kvartal
  nr  <- as.integer(sub("^.{5}(\\d+).*", "\\1", d$TID))  # nummeret på måned eller kvartal
  mdr <- ifelse(typ == "K", (nr - 1) * 3 + 1, nr)        # kvartal 1-4 starter i måned 1, 4, 7, 10
  d$TID <- as.Date(paste(aar, mdr, 1, sep = "-"))
  
  # Kald talkolonnen value, ligesom dkstat gør
  names(d)[names(d) == "INDHOLD"] <- "value"
  d
}

raa <- list(
  forv   = hent_dst("FORV1",   "INDIKATOR=F1,F2,F4,F9,F10&Tid=*"),
  fork   = hent_dst("NKN1",    "TRANSAKT=P31S14D&PRISENHED=LKV_M&S%C3%86SON=Y&Tid=*"),
  gruppe = hent_dst("NKHC021", "FORMAAAL=*&PRISENHED=LKV&S%C3%86SON=Y&Tid=*")
)

# Tjek, at alle tre tabeller har tal
sapply(raa, nrow)

saveRDS(raa, "ola2_data.rds")