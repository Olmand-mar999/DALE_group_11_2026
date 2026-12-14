library(dkstat)
library(tidyr)
library(ggplot2)

# Spørgsmål der indgår i alle kombinationer
# F2  Familiens økonomi i dag vs. for et år siden
# F3  Familiens økonomiske situation om et år, sammenlignet med i dag
# F4  Danmarks økonomi i dag vs. for et år siden
# F5  Danmarks økonomiske situation om et år, sammenlignet med i dag
# F6  Priser i dag, sammenlignet med for et år siden
# F7  Priser om et år, sammenlignet med i dag
# F8  Arbejdsløsheden om et år, sammenlignet med i dag
# F9  Fordelagtigt at købe forbrugsgoder nu
# F10 Forbrugsgoder de næste 12 måneder
# F11 Fornuftigt at spare op i den nuværende situation
# F12 Regner med at kunne spare op i de kommende 12 måneder
# F13 Familiens økonomiske situation lige nu: kan spare / penge slår til / bruger mere end man tjener

## Opgave 2.1 – Opdatering af DI’s forbrugertillidsindikator ----

alltable <- dst_get_tables()

alltable[grep("forbrugerforventninger", 
              alltable$text, 
              ignore.case = T),]

primeta <- dst_meta("FORV1")
primeta$variables
primeta$values$INDIKATOR
primeta$values$Tid

# --- Klargøring af DST & DI - FTI ---
# Hentning af data for forbrugerforventninger

query <- data.frame(
 INDIKATOR = "*",
 TID = "*")

Forventninger <- dst_get_data("FORV1", query = query)

# Behold kun rækker fra og med 1. januar 2000
Forventninger <- Forventninger[Forventninger$TID >= ("2000-01-01"), ]

# Placér hver måned i sit kvartal. Kvartalet får datoen på kvartalets første dag
# skal stå as posixt, ellers laves det om til faktorer grundet cut.
Forventninger$Kvartal <- as.POSIXct(cut(Forventninger$TID, "quarter"))

# Beregn gennemsnittet af value for hver kombination af kvartal og indikator

KV_lang <- aggregate(value ~ Kvartal + INDIKATOR, data = Forventninger, FUN = mean)

# Gør tabel bred. Ændret fra reshape til pivot wider
KV <- as.data.frame(pivot_wider(KV_lang, names_from = INDIKATOR, values_from = value))

# DI-FTI's fire spørgsmål.
# [[]] henter kolonnen som en vektor
F2  <- KV[[grep("^F2 ",  colnames(KV))]]   # Familiens økonomi i dag vs. for et år siden
F4  <- KV[[grep("^F4 ",  colnames(KV))]]   # Danmarks økonomi i dag vs. for et år siden
F9  <- KV[[grep("^F9 ",  colnames(KV))]]   # Fordelagtigt at købe forbrugsgoder nu
F10 <- KV[[grep("^F10 ", colnames(KV))]]   # Forbrugsgoder de næste 12 måneder
F12 <- KV[[grep("^F12 ", colnames(KV))]]   # Regner med at kunne spare op i de kommende 12 måneder

# DI-FTI er det simple gennemsnit af de fire spørgsmål
DI_FTI <- (F2 + F4 + F9 + F10) / 4

# DST's forbrugertillidsindikator
DST_FTI <- KV[[grep("^F1 ", colnames(KV))]]

bedste_kombi <- (F4 + F9 + F10 + F12) / 4

# Samling af begge indikatorer med kvartalsdatoen i én tabel
fti <- data.frame(
  Kvartal = KV$Kvartal, 
  DST_FTI = DST_FTI, 
  DI_FTI = DI_FTI,
  bedste_kombi = bedste_kombi
  )

# --- Forbrugsdata ---

alltable[grep("forsyningsbalance", alltable$text, ignore.case = T),]

# Tjek af variabel navne for forbrugsdata
primeta <- dst_meta("VNKN1")
primeta$variables
primeta$values$VERSION
primeta$values$PRISENHED
primeta$values$SÆSON
primeta$values$Tid

query <- data.frame(
  TRANSAKT = "P.31 Husholdningernes forbrugsudgifter",
  PRISENHED = "2020-priser, kædede værdier, (mia. kr.)",
  SÆSON = "Sæsonkorrigeret",
  TID = "*")

# Hentning af forbrugsdata
forbrug <- dst_get_data("NKN1", query = query)

# ---- Årlig realvækst pr. kvartal ----
# Forbruget som almindelig vektor og antal kvartaler
x <- forbrug$value
n <- length(x)

# Vækst i pct. for hvert kvartal i forhold til samme kvartal året før (4 kvartaler tidligere)
vaekst <- (x[5:n] / x[1:(n - 4)] - 1) * 100

# Saml kvartalsdato og vækst i en tabel
vaekst <- data.frame(Kvartal = forbrug$TID[5:n],
                     Forbrug_vaekst = vaekst)

# Sæt vækst og indikatorer sammen via kvartalsdatoen
data <- merge(fti, vaekst, by = "Kvartal")

model_DI  <- lm(Forbrug_vaekst ~ DI_FTI,  data = data)
model_DST <- lm(Forbrug_vaekst ~ DST_FTI, data = data)
model_bedst <- lm(Forbrug_vaekst ~ bedste_kombi, data = data)

Summary_DI <- summary(model_DI)
Summary_DST <- summary(model_DST)
Summary_bedst <- summary(model_bedst)

# 3.1 --------------------------
# Ligningen for de estimerede værdier er følgende:
# y^ = B^0 + B^1 * X

# DI
DI_B0 <- Summary_DI$coefficients[1,1]
DI_B1 <- Summary_DI$coefficients[2,1]
DI_B0
DI_B1

y_pred_DI <- DI_B0 + DI_B1 * data$DI_FTI

# DST
DST_B0 <- Summary_DST$coefficients[1,1]
DST_B1 <- Summary_DST$coefficients[2,1]
DST_B0
DST_B1

y_pred_DST <- DST_B0 + DST_B1 * data$DST_FTI

# bedste kombination
bedst_B0 <- Summary_bedst$coefficients[1,1]
bedst_B1 <- Summary_bedst$coefficients[2,1]
bedst_B0
bedst_B1

y_pred_bedst <- bedst_B0 + bedst_B1 * data$bedste_kombi

# Sammenligning med predict funktionen
sum(y_pred_DI - predict(model_DI)) # Skal give liste af 0
sum(y_pred_DST - predict(model_DST)) # Skal give liste af 0
sum(y_pred_bedst - predict(model_bedst)) # Skal give liste af 0

# 3.2 -----------------------------------------------------------------------

# Residuals = y - y^
y <- data$Forbrug_vaekst
Res_DI <- y - y_pred_DI
Res_DST <- y - y_pred_DST
Res_bedst <- y - y_pred_bedst

# brug den her i plot for at se DI og DST mod hinanden
tid_resid <- data.frame(
  tid = rep(data$Kvartal, 2),
  residual = c(Res_DI, Res_DST),
  model = c(rep("DI's forbrugertillidsindikator", length(Res_DI)), 
            rep("DST's forbrugertillidsindikator", length(Res_DST)))
)

# brug den her i plot for at se DI og den bedste model mod hinanden.
# factor bestemmer rækkefølgen de plottes i
tid_resid2 <- data.frame(
  tid = rep(data$Kvartal, 2),
  residual = c(Res_DI, Res_bedst),
  model = c(rep("DI's forbrugertillidsindikator", length(Res_DI)), 
            rep("Den bedste forbrugertillidsindikator", length(Res_bedst)))
)
tid_resid2$model <- factor(tid_resid2$model,levels = 
    c("DI's forbrugertillidsindikator", "Den bedste forbrugertillidsindikator"))

farver_model <- c("DI's forbrugertillidsindikator" = "#FDAE6B", 
                  "DST's forbrugertillidsindikator" = "#A63603",
                  "Den bedste forbrugertillidsindikator" = "#A63603")

# Graf: ét punkt for hvert kvartal, med tiden på x-aksen og farve efter model
ggplot(tid_resid, aes(x = tid, y = residual, colour = model)) +
  # Stiplet linje ved 0: her ville punkterne ligge, hvis modellen ramte præcist
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  # Ét punkt for hvert kvartal (farven kommer fra modellen)
  geom_point(size = 2, alpha = 0.9) +
  # De to modeller ved siden af hinanden
  facet_wrap(~ model, axes = "all", axis.labels = "all") +
  # Brug de to orange farver (ingen forklaringsboks, da modelnavnet står over hver graf)
  scale_colour_manual(values = farver_model, guide = "none") +
  # X-aksen starter i 2000: årstal for hvert 4. år og en gitterlinje for hvert år
  scale_x_datetime(limits = c(as.POSIXct("2000-01-01"), as.POSIXct("2026-12-31")), 
               breaks = seq(as.POSIXct("2000-01-01"), as.POSIXct("2024-01-01"), by = "4 years"), 
               minor_breaks = seq(as.POSIXct("2000-01-01"), as.POSIXct("2026-01-01"), by = "1 year"), 
               date_labels = "%Y", expand = c(0, 0)) +
  # Y-aksen: et tal for hvert 2. procentpoint og en gitterlinje for hvert procentpoint
  scale_y_continuous(limits = c(-6, 9), breaks = seq(-6, 9, 2), minor_breaks = seq(-6, 9, 1)) +
  # Titel, akser og kilde
  labs(title = "DI model har færre udsving fra den faktiske realvækst", 
       subtitle = "Modellerne får generelt større udsving under kriser", 
       x = "År", y = "Residual (procentpoint)", 
       caption = "  De stiplede linjer viser hvad den faktiske realvækst er
  Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger") +
  # Enkelt tema
  theme_minimal() +
  # Fed skrift på modelnavne, kilden til venstre, mørk ramme om hver graf og luft imellem
  theme(strip.text = element_text(face = "bold"), 
        plot.caption = element_text(hjust = 0), 
        panel.border = element_rect(colour = "grey30", fill = NA, linewidth = 0.8), 
        panel.spacing = unit(2, "lines"))

# 3.3 -----------------------------------------------------------------------

y_pred_DI <- predict(model_DI)
y_pred_DST <- predict(model_DST)
y_pred_bedst <- predict(model_bedst)


# TSS = (y - mean(y))^2 = sd^2*(n-1)
y <- data$Forbrug_vaekst
TSS <- sum((y - mean(y))^2)
TSS

# beregnelse af TSS ud fra standardafvigelsen
sd(data$Forbrug_vaekst)^2 * (nrow(data) - 1)

# RSS = (y - y^)^2

# DI
RSS_DI <- sum((y - y_pred_DI)^2)
RSS_DI

# DST
RSS_DST <- sum((y - y_pred_DST)^2)
RSS_DST

# bedste
RSS_bedst <- sum((y - y_pred_bedst)^2)
RSS_bedst


# 3.4 ------------------------------------------------------------------------

# r^2 = 1 - (RSS/TSS)
r_squared_DI <- 1 - (RSS_DI / TSS)
r_squared_DST <- 1 - (RSS_DST / TSS)
r_squared_bedst <- 1 - (RSS_bedst / TSS)

r_squared_DI
Summary_DI$r.squared

r_squared_DST
Summary_DST$r.squared

r_squared_bedst
Summary_bedst$r.squared

# Plot over udviklingen i realvækst---------------------------------------------

ggplot(data, aes(x = Kvartal, y = Forbrug_vaekst)) +
  geom_line(colour = "#A63603", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  scale_x_datetime(
    limits = c(as.POSIXct("2000-01-01"), as.POSIXct("2026-12-31")),
    breaks = seq(as.POSIXct("2000-01-01"), as.POSIXct("2024-01-01"), by = "4 years"),
    date_labels = "%Y",
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    breaks = seq(-8, 8, 2)
  ) +
  labs(
    title = "Udviklingen i danskernes privatforbrug",
    subtitle = "Årlig realvækst i privatforbruget",
    x = "År",
    y = "Realvækst (pct.)",
    caption = "Kilde: Danmarks Statistik (NKN1) og egne beregninger"
  ) +
  theme_minimal() +
  theme(
    plot.caption = element_text(hjust = 0),
    panel.border = element_rect(colour = "grey30", fill = NA, linewidth = 0.8)
  )


# korrelationer-----------------------------------------------------------------
colnames(KV) # F11 mangler værdier

cor(data$Forbrug_vaekst, KV[1:(nrow(KV) - 1), 3]) # F10
cor(data$Forbrug_vaekst, KV[1:(nrow(KV) - 1), 5]) # F12
cor(data$Forbrug_vaekst, KV[1:(nrow(KV) - 1), 6]) # F13
cor(data$Forbrug_vaekst, KV[1:(nrow(KV) - 1), 7]) # F2
cor(data$Forbrug_vaekst, KV[1:(nrow(KV) - 1), 8]) # F3
cor(data$Forbrug_vaekst, KV[1:(nrow(KV) - 1), 9]) # F4
cor(data$Forbrug_vaekst, KV[1:(nrow(KV) - 1), 10]) # F5
cor(data$Forbrug_vaekst, KV[1:(nrow(KV) - 1), 11]) # F6 - negativ
cor(data$Forbrug_vaekst, KV[1:(nrow(KV) - 1), 12]) # F7 - positiv men vendes alligevel
cor(data$Forbrug_vaekst, KV[1:(nrow(KV) - 1), 13]) # F8 - negativ
cor(data$Forbrug_vaekst, KV[1:(nrow(KV) - 1), 14]) # F9
