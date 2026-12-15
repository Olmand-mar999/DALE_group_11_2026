################################################################################
# OLA 2, OPGAVE 3 - AL KODE SAMLET, MED NOTER
#
# Indhold
#   1. Pakker
#   2. Hent data
#   3. Klargør forbrugertillid
#   4. Klargør forbrug
#   5. Saml de to tabeller
#   6. Opgave 3.1: modeller og forudsigelser
#   7. Opgave 3.2: residualer og to separate grafer
#   8. Opgave 3.3: RSS og TSS
#   9. Opgave 3.4: forklaringsgraden R^2
#  10. Ekstra data: hvad faldt under kriserne?
#  11. Ekstra: se optimeringen live
#  12. Ekstra: hent data uden dkstat
#
# Sådan bruger du filen: kør den fra toppen. Afsnit 11 og 12 er funktioner, som
# først gør noget, når du selv kalder dem.
#
# Symboler, du skal kunne forklare
#   <-   gemmer noget under et navn
#   $    vælger en kolonne i en tabel
#   [ , ] vælger rækker (før kommaet) og kolonner (efter kommaet)
#   ~    "forklaret ved", fx vækst ~ tillid
################################################################################
#HViS jeg ønsker og indhente data fra statistikbankens api^

url <- "https://api.statbank.dk/v1/data/NKN1/CSV?TRANSAKT=P31S14D&PRISENHED=LKV_M&Tid=*&S%C3%86SON=Y"
tal <- read.csv2(url, na.strings = "..")
tail(tal)

x <- tal$INDHOLD
vaekst <- c()
for (i in 5:length(x)) {
  vaekst[i] <- (x[i] / x[i - 4] - 1) * 100
}
tail(vaekst, 1)   


# 1. PAKKER ====================================================================

require(dkstat)    # henter tabeller fra Danmarks Statistik (stopper ikke koden, hvis den driller)
library(ggplot2)   # laver grafer


# 2. HENT DATA =================================================================

# file.exists() spørger, om vi allerede har gemt data på computeren.
#   Ja:  vi læser den gemte fil med readRDS(). Så virker koden uden internet.
#   Nej: vi henter tabellerne og gemmer dem med saveRDS().
# Vil du have helt nye tal, så slet filen ola2_data.rds og kør igen.

if (file.exists("ola2_data.rds")) {
  raa <- readRDS("ola2_data.rds")
} else {
  raa <- list(
    # FORV1: forbrugertillid pr. måned. "*" betyder "giv mig alle værdier".
    forv = dst_get_data("FORV1", query = list(INDIKATOR = "*", Tid = "*")),
    
    # NKN1: nationalregnskabet pr. kvartal. Her ligger husholdningernes forbrug.
    fork = dst_get_data("NKN1", query = list(TRANSAKT = "*", PRISENHED = "*", SÆSON = "*", Tid = "*")),
    
    # NKHC021: forbruget delt op i 15 grupper. Bruges til at forklare kriserne.
    gruppe = dst_get_data("NKHC021", query = list(FORMAAAL = "*", PRISENHED = "*", SÆSON = "*", Tid = "*"))
  )
  saveRDS(raa, "ola2_data.rds")
}


# 3. KLARGØR FORBRUGERTILLID ===================================================

Forventninger <- raa$forv

# TID er dato og klokkeslæt. as.Date() gør det til en ren dato.
Forventninger$Dato <- as.Date(Forventninger$TID, tz = "Europe/Copenhagen")

# Behold kun rækker fra 2000 og frem.
Forventninger <- Forventninger[Forventninger$Dato >= as.Date("2000-01-01"), ]

# cut(..., "quarter") giver hver måned datoen for kvartalets første dag.
# Januar, februar og marts 2009 får altså alle datoen 2009-01-01.
Forventninger$Kvartal <- as.Date(cut(Forventninger$Dato, "quarter"))

# Vi skal gøre det samme for fem spørgsmål, så vi laver en funktion.
# kode er spørgsmålets nummer, fx "F2".
hent_spm <- function(kode) {
  # grepl() finder de rækker, hvor teksten starter med koden.
  # ^ betyder "starter med". Mellemrummet sikrer, at F1 ikke også finder F10.
  raekker <- grepl(paste0("^", kode, " "), Forventninger$INDIKATOR)
  
  # aggregate() tager gennemsnittet (mean) af månederne i hvert kvartal.
  aggregate(value ~ Kvartal, data = Forventninger[raekker, ], FUN = mean)
}

F1  <- hent_spm("F1")    # DST's samlede forbrugertillidsindikator
F2  <- hent_spm("F2")    # familiens økonomi i dag mod for et år siden
F4  <- hent_spm("F4")    # Danmarks økonomi i dag mod for et år siden
F9  <- hent_spm("F9")    # er det fordelagtigt at købe større forbrugsgoder nu?
F10 <- hent_spm("F10")   # vil I købe større forbrugsgoder de næste 12 måneder?

# DI's indikator er det simple gennemsnit af F2, F4, F9 og F10.
fti <- data.frame(
  Kvartal = F1$Kvartal,
  DST_FTI = F1$value,
  DI_FTI  = (F2$value + F4$value + F9$value + F10$value) / 4
)


# 4. KLARGØR FORBRUG ===========================================================

fk <- raa$fork

# Find den ene serie, vi skal bruge. & betyder "og".
#   P31S14D = husholdningernes forbrugsudgifter
#   LKV_M   = kædede værdier (2020-priser), så prisstigninger er fjernet
#   Y       = sæsonkorrigeret, så fx julehandel ikke forstyrrer
fk <- fk[grepl("^P31S14D", fk$TRANSAKT) &
           grepl("^LKV_M ", fk$PRISENHED) &
           grepl("^Y ", fk$SÆSON), ]

# Sortér efter tid. Det er vigtigt, fordi vi om lidt tæller 4 rækker tilbage.
fk <- fk[order(fk$TID), ]

x <- fk$value      # forbruget i mia. kr.
n <- length(x)     # antal kvartaler

# Årlig realvækst = (forbrug nu / forbrug for 4 kvartaler siden - 1) * 100
# x[5:n] er alle kvartaler fra nr. 5, og x[1:(n - 4)] er de samme et år før.
# Eksempel, 1. kvt. 2009: (224,5 / 238,6 - 1) * 100 = -5,91 pct.
vaekst <- data.frame(
  Kvartal        = as.Date(fk$TID[5:n], tz = "Europe/Copenhagen"),
  Forbrug_vaekst = (x[5:n] / x[1:(n - 4)] - 1) * 100
)


# 5. SAML DE TO TABELLER =======================================================

# merge() sætter rækkerne sammen, når de har samme Kvartal.
# Kvartaler, der kun findes i den ene tabel, falder ud.
d_est <- merge(fti, vaekst, by = "Kvartal")

# Fjern rækker uden væksttal. ! betyder "ikke", og is.na() finder tomme værdier.
d_est <- d_est[!is.na(d_est$Forbrug_vaekst), ]

nrow(d_est)    # 107 kvartaler: 1. kvt. 2000 til 3. kvt. 2026
tail(d_est, 1)    # nyeste kvartal: 3. kvt. 2026, vækst 1,81 pct.


# 6. OPGAVE 3.1: MODELLER OG FORUDSIGELSER =====================================

# lm() betyder linear model. Den finder den linje, der giver den mindste RSS.
# Læs ~ som "forklaret ved": væksten forklaret ved forbrugertilliden.
model_DI  <- lm(Forbrug_vaekst ~ DI_FTI,  data = d_est)
model_DST <- lm(Forbrug_vaekst ~ DST_FTI, data = d_est)

# coef() viser skæring (B0) og hældning (B1).
#   B0 = forventet vækst, når forbrugertilliden er 0
#   B1 = ændring i væksten, når forbrugertilliden stiger 1 point
coef(model_DI)     # 2,245 og 0,185
coef(model_DST)    # 1,439 og 0,153

# Forudsigelsen i hånden: y_hat = B0 + B1 * x
y_pred_DI  <- coef(model_DI)[1]  + coef(model_DI)[2]  * d_est$DI_FTI
y_pred_DST <- coef(model_DST)[1] + coef(model_DST)[2] * d_est$DST_FTI

# Kontrol mod R's egen predict(). abs() fjerner fortegnet, og max() tager den
# største forskel. Vi brugte før sum(), men i en sum kan plus og minus gå ud
# med hinanden, så en fejl kan skjule sig.
max(abs(y_pred_DI  - predict(model_DI)))     # ca. 0
max(abs(y_pred_DST - predict(model_DST)))    # ca. 0


# 7. OPGAVE 3.2: RESIDUALER ====================================================

# Residual = faktisk vækst - forudsagt vækst
#   Negativt: forbruget voksede mindre, end modellen troede
#   Positivt: forbruget voksede mere, end modellen troede
y <- d_est$Forbrug_vaekst
d_est$Res_DI  <- y - y_pred_DI
d_est$Res_DST <- y - y_pred_DST

# De seks største fejl i DI-modellen.
# order() sorterer, og minus foran abs() sætter de største øverst.
d_est[order(-abs(d_est$Res_DI)), c("Kvartal", "Forbrug_vaekst", "Res_DI")][1:6, ]

# De to kvartaler, oplægget handler om: -4,78 og -4,56
d_est[d_est$Kvartal %in% as.Date(c("2009-01-01", "2020-04-01")),
      c("Kvartal", "Forbrug_vaekst", "Res_DI", "Res_DST")]

# Autokorrelation: ligner et kvartals fejl fejlen kvartalet før?
# 0 betyder nej. Her er tallet højt, så fejlene kommer i bølger.
k <- nrow(d_est)
cor(d_est$Res_DI[2:k],  d_est$Res_DI[1:(k - 1)])     # 0,58
cor(d_est$Res_DST[2:k], d_est$Res_DST[1:(k - 1)])    # 0,63

# Start og slut på de perioder, vi skygger grå i graferne
kriser <- data.frame(
  navn  = c("Finanskrise", "Corona", "Inflation"),
  start = as.Date(c("2008-07-01", "2020-01-01", "2022-04-01")),
  slut  = as.Date(c("2009-12-31", "2021-12-31", "2023-12-31"))
)

# Én funktion til begge grafer. Så får de præcis samme akser og kan sammenlignes.
#   data    = tabellen
#   kolonne = navnet på residualkolonnen, fx "Res_DI"
#   farve   = farven på punkterne
#   titel   = overskriften
residual_graf <- function(data, kolonne, farve, titel) {
  data$res <- data[[kolonne]]    # [[ ]] henter en kolonne ud fra dens navn
  
  ggplot(data, aes(x = Kvartal, y = res)) +
    # Grå felter bag kriserne
    geom_rect(data = kriser, inherit.aes = FALSE,
              aes(xmin = start, xmax = slut, ymin = -10, ymax = 10), fill = "grey90") +
    # Krisernes navne, midt i hvert felt
    geom_text(data = kriser, inherit.aes = FALSE,
              aes(x = start + (slut - start) / 2, y = c(9.3, -9.3, 9.3), label = navn),
              colour = "grey30", size = 4.5) +
    # Stiplet linje ved 0: her rammer modellen præcist
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
    # Streg fra hvert punkt ned til 0: længden er fejlens størrelse
    geom_segment(aes(xend = Kvartal, yend = 0), colour = farve, alpha = 0.45) +
    # Ét punkt pr. kvartal
    geom_point(colour = farve, size = 2.4) +
    # Årstal for hvert 4. år
    scale_x_date(date_breaks = "4 years", date_labels = "%Y") +
    # Aksen går til +/-10. Med -8 til 8 fjernede ggplot det største punkt (8,06).
    scale_y_continuous(limits = c(-10, 10), breaks = seq(-10, 10, 5)) +
    labs(title = titel, x = NULL, y = "Residual (procentpoint)",
         caption = "Stiplet linje: modellen rammer præcist. Over linjen voksede forbruget mere end forudsagt.\nKilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger") +
    # Enkelt udseende og kilden til venstre
    theme_minimal(base_size = 16) +
    theme(plot.caption = element_text(hjust = 0, colour = "grey30"),
          panel.grid.minor = element_blank())
}

graf_DI  <- residual_graf(d_est, "Res_DI",  "#D1447F", "Residualer i DI-modellen")
graf_DST <- residual_graf(d_est, "Res_DST", "#5C3317", "Residualer i DST-modellen")
graf_DI
graf_DST


# 8. OPGAVE 3.3: RSS OG TSS ====================================================

# RSS = summen af de kvadrerede fejl. Det, modellen IKKE forklarer.
# Vi kvadrerer, fordi plus og minus ellers går ud med hinanden, og fordi store
# fejl så tæller ekstra meget.
RSS_DI  <- sum(d_est$Res_DI^2)     # 499,64
RSS_DST <- sum(d_est$Res_DST^2)    # 592,46

# TSS = al variation i væksten omkring gennemsnittet.
# Den er ens for begge modeller, fordi den kun bruger den faktiske vækst.
TSS <- sum((y - mean(y))^2)        # 796,03


# 9. OPGAVE 3.4: FORKLARINGSGRADEN R^2 =========================================

# RSS / TSS er andelen, der IKKE er forklaret. 1 minus den er andelen, der er.
R2_DI  <- 1 - RSS_DI  / TSS        # 0,372 = 37 pct.
R2_DST <- 1 - RSS_DST / TSS        # 0,256 = 26 pct.
R2_DI
R2_DST

# Kontrol mod R's egen beregning. TRUE betyder, at tallene er ens.
all.equal(R2_DI,  summary(model_DI)$r.squared)
all.equal(R2_DST, summary(model_DST)$r.squared)

# Hvad sker der uden corona? | betyder "eller".
uden_corona <- d_est[d_est$Kvartal < as.Date("2020-01-01") |
                       d_est$Kvartal > as.Date("2021-12-31"), ]
summary(lm(Forbrug_vaekst ~ DI_FTI,  data = uden_corona))$r.squared    # 0,43
summary(lm(Forbrug_vaekst ~ DST_FTI, data = uden_corona))$r.squared    # 0,29


# 10. EKSTRA DATA: HVAD FALDT UNDER KRISERNE? ==================================

gr <- raa$gruppe

# Behold kædede værdier og sæsonkorrigerede tal, ligesom i afsnit 4.
gr <- gr[grepl("kædede", gr$PRISENHED) & grepl("Sæsonkorrigeret", gr$SÆSON), ]
gr$Dato <- as.Date(gr$TID, tz = "Europe/Copenhagen")

# sub() fjerner koden foran navnet, hvis den er der: "CPH Køb af ..." -> "Køb af ..."
gr$Gruppe <- sub("^CP[A-Z] ", "", gr$FORMAAAL)

# Sammenligner to kvartaler for alle grupper.
krise_tabel <- function(foer, efter) {
  a <- gr[gr$Dato == as.Date(foer),  c("Gruppe", "value")]
  b <- gr[gr$Dato == as.Date(efter), c("Gruppe", "value")]
  m <- merge(a, b, by = "Gruppe", suffixes = c("_foer", "_efter"))
  m$mia <- (m$value_efter - m$value_foer) / 1000        # mio. kr. til mia. kr.
  m$pct <- (m$value_efter / m$value_foer - 1) * 100     # ændring i pct.
  m[order(m$mia), ]                                     # største fald øverst
}

finans <- krise_tabel("2008-01-01", "2009-01-01")    # 1. kvt. 2008 mod 1. kvt. 2009
corona <- krise_tabel("2019-04-01", "2020-04-01")    # 2. kvt. 2019 mod 2. kvt. 2020
finans    # køb af køretøjer falder mest: -42 pct.
corona    # restauranter og hoteller falder mest: -58 pct.

# Vandret søjlediagram. Den gruppe, der faldt mest, får farve. Resten er grå.
krise_graf <- function(tabel, titel) {
  # Fjern totalen, og vis kun ændringer på mindst 1 mia. kr. != betyder "ikke lig med".
  t <- tabel[tabel$Gruppe != "I alt" & abs(tabel$mia) >= 1, ]
  t$stoerst <- t$mia == min(t$mia)    # TRUE for den gruppe, der faldt mest
  
  # Tal på søjlerne: fortegn, én decimal og dansk komma
  t$tekst <- sub("-", "−", sub("\\.", ",", sprintf("%+.1f", t$mia)))
  
  # reorder() sorterer søjlerne efter størrelse i stedet for alfabetisk
  ggplot(t, aes(x = mia, y = reorder(Gruppe, -mia), fill = stoerst)) +
    geom_col(width = 0.65) +
    geom_vline(xintercept = 0, colour = "grey40") +
    # ifelse() sætter tallet til venstre for fald og til højre for stigninger
    geom_text(aes(label = tekst, hjust = ifelse(mia < 0, 1.2, -0.2)), size = 5) +
    scale_fill_manual(values = c("TRUE" = "#D1447F", "FALSE" = "grey70"), guide = "none") +
    # Deler lange navne over to linjer
    scale_y_discrete(labels = function(s) sapply(s, function(z) paste(strwrap(z, 26), collapse = "\n"))) +
    scale_x_continuous(limits = c(-12, 4), breaks = seq(-12, 4, 4)) +
    labs(title = titel, x = "Ændring på et år (mia. kr., 2020-priser)", y = NULL,
         caption = "Viser grupper med en ændring på mindst 1 mia. kr.\nKilde: Danmarks Statistik (NKHC021) og egne beregninger") +
    theme_minimal(base_size = 16) +
    theme(plot.caption = element_text(hjust = 0, colour = "grey30"),
          plot.caption.position = "plot",
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_blank())
}

graf_finans <- krise_graf(finans, "Finanskrisen: bilkøbet faldt mest (1. kvt. 2009)")
graf_corona <- krise_graf(corona, "Corona: restauranter og hoteller faldt mest (2. kvt. 2020)")
graf_finans
graf_corona


# 11. EKSTRA: SE OPTIMERINGEN LIVE =============================================

# Viser, hvordan man kan finde den bedste linje ved at prøve sig frem.
# Metoden hedder gradient descent. lm() regner svaret direkte, men ender samme sted.
# Start den ved at skrive: vis_optimering()
vis_optimering <- function(skridt = 0.1, antal = 100, pause = 0.08) {
  tillid <- d_est$DI_FTI
  faktisk <- d_est$Forbrug_vaekst
  
  # Standardisering: gennemsnit 0 og spredning 1. Så går søgningen hurtigere.
  z <- (tillid - mean(tillid)) / sd(tillid)
  
  a <- 0       # første gæt på skæringen
  b <- -1.5    # første gæt på hældningen, med vilje forkert
  
  for (i in 1:antal) {                 # gentag, fx 100 gange
    gaet <- a + b * z                  # linjens gæt
    fejl <- faktisk - gaet             # residualerne
    
    plot(tillid, faktisk, pch = 19, col = "#5C3317",
         xlab = "DI-FTI", ylab = "Årlig realvækst (pct.)",
         main = paste0("Skridt ", i, ": RSS = ", round(sum(fejl^2), 1)))
    segments(tillid, faktisk, tillid, gaet, col = "#F3B6CB")             # fejlene
    lines(range(tillid), a + b * range(z), col = "#D1447F", lwd = 4)     # linjen
    dev.flush()                        # vis billedet nu
    Sys.sleep(pause)                   # vent lidt, så øjet kan følge med
    
    a <- a + skridt * mean(fejl)       # flyt linjen op eller ned
    b <- b + skridt * mean(fejl * z)   # drej linjen
  }
  
  # Regn tilbage til den almindelige skala
  B1 <- b / sd(tillid)
  B0 <- a - B1 * mean(tillid)
  round(c(B0 = B0, B1 = B1), 3)        # 2,245 og 0,185
}
# vis_optimering()               # fjern # forrest for at køre den
# vis_optimering(pause = 0.3)    # langsommere


# 12. EKSTRA: HENT DATA UDEN DKSTAT ============================================

# dkstat er et lag oven på Danmarks Statistiks API. Her kalder vi API'et direkte.
# Start den ved at skrive: hent_uden_dkstat()
hent_uden_dkstat <- function() {
  # Adressen siger: tabel NKN1, format CSV og præcis de koder, vi skal bruge.
  # %C3%86 er bogstavet Æ, som ikke må stå direkte i en adresse.
  url <- paste0("https://api.statbank.dk/v1/data/NKN1/CSV?",
                "TRANSAKT=P31S14D&PRISENHED=LKV_M&S%C3%86SON=Y&Tid=*")
  
  # read.csv2() passer til danske filer: semikolon mellem kolonner og decimalkomma.
  # ".." er Danmarks Statistiks tegn for en manglende værdi.
  tal <- read.csv2(url, na.strings = "..", fileEncoding = "UTF-8-BOM")
  
  # Lav "2009K1" om til en dato: kvartal 1, 2, 3, 4 starter i måned 1, 4, 7, 10
  aar <- substr(tal$TID, 1, 4)
  kvt <- as.integer(substr(tal$TID, 6, 6))
  data.frame(Kvartal = as.Date(paste(aar, (kvt - 1) * 3 + 1, 1, sep = "-")),
             Forbrug = tal$INDHOLD)
}
# tail(hent_uden_dkstat())       # fjern # forrest for at køre den