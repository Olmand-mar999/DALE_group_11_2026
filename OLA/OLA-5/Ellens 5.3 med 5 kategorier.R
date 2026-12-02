# =============================================================================
# 0. Kode og funktioner til plot der bruges senere
# =============================================================================

# ---- Farver (kun brun og lyserød) -------------------------------------------
# Negative svar = brune nuancer, positive svar = lyserøde nuancer.
# Navnene gør, at hver svarkategori altid får samme farve i alle figurer.
farver <- c("Meget dårlige" = "#4A2F26",   # mørkebrun
            "Dårlige"       = "#8A5444",   # mellembrun
            "Neutrale"      = "#C9A397",   # lys brun-rosa
            "Gode"          = "#E8B4B0",   # lyserød
            "Meget gode"    = "#C77A7E",   # dyb rosa
            "Ved ikke"      = "#CDB4AA")   # lys gråbrun

# Kildeangivelse, som skrives nederst på alle plots
kilde <- paste0("Kilde: Egne beregninger på data fra ",
                "'regnskaber_industri_transport_byg_5_25000_ansatte_anonym' ",
                "(spørgsmålet er fiktivt)")

# Tekstfarve inde i søjlerne: hvid på mørke farver, brun på lyse farver
tekstfarve <- c("Meget dårlige" = "white",
                "Dårlige"       = "white",
                "Neutrale"      = "#3B2620",
                "Gode"          = "#3B2620",
                "Meget gode"    = "white")


#Hjælpefunktion: baggrund med firkanter
baggrund <- function(antal_lodrette = 12, farve = "#EBC9C5") {
  u <- par("usr")                                   # plottets kanter: x1, x2, y1, y2
  abline(h = axTicks(2), col = farve, lwd = 1)      # vandrette linjer ved y-akse-tallene
  abline(v = seq(u[1], u[2], length.out = antal_lodrette + 1),
         col = farve, lwd = 1)                      # lodrette linjer
}

# =============================================================================
# 1. Indlæs data og gem relevante variable. Find fordelingen af svar
# =============================================================================

library(ordinal)
library(readxl)
library(stringr)

#Indlæs data
df <- read_excel("C:/Users/Bruger/OneDrive/Dokumenter/Dataanalyse/R/DALE_group_11_2026/OLA/OLA-5/regnskaber.xlsx")

# Første række indeholder det spørgsmål vi vil have svarene på
svar_raa <- df[,1]

# Se hvilke svar der findes, og hvor mange af hver
table(svar_raa)

# 22 virksomheder har svaret "Dårlig" i stedet for "Dårlige".
# Dårlig sættes lig Dårlige, så de 2 valgmuligheder slås sammen
svar_raa[svar_raa == "Dårlig"] <- "Dårlige"

# OBS: Datasættets nyeste regnskaber er fra 2021, men 2021-tallene mangler
# for ca. 89 % af virksomhederne. Derfor bruges regnskabstal fra 2020.

# Etableringsår. Står som de første 4 characters. Skal være numeric for at udregne alderen
etab_aar <- as.numeric(substr(df$Etableringsdato, 1,4))

# Saml de variable, vi skal bruge, i én ny og overskuelig data.frame.

# ---- Valg af forklarende variable (inspireret af artiklerne) ---------------
#  - Soliditetsgrad: høj egenkapitalandel = mindre risiko for banken
#  - Afkastningsgrad: virksomheder der tjener penge er mere kreditværdige
#  - Størrelse (log antal ansatte): større virksomheder har bedre adgang
#  - Alder: ældre virksomheder har længere historik over for banken
#  - Sektor: industri, transport og byggeri

data <- data.frame(
  svar      = svar_raa,
  soliditet = df[,"Soliditetsgrad 2020 (%)"],    # egenkapital / aktiver i %
  afkast    = df[,"Afkastningsgrad 2020 (%)"],   # resultat / aktiver i %
  ansatte   = df[,"Antal ansatte Cvr-nr."],
  alder     = 2026 - etab_aar             # virksomhedens alder i 2026
  #sektor    = sektor
)
colnames(data) <- c("svar", "soliditet", "afkast", "ansatte", "alder")

summary(data)   # hurtigt overblik: min, max, median og manglende værdier (NA)

# Den rigtige rækkefølge fra dårligst til bedst.
# "Ved ikke" er ikke med, fordi det ikke hører hjemme på skalaen.
niveauer <- c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode")

# R sorterer alfabetisk, factor gør vi selv bestemmer rækkefølgen
antal  <- table(factor(data$svar, levels = c(niveauer, "Ved ikke")))
# prop giver fordeling i %
andele <- prop.table(antal)

# =============================================================================
# 2. OPGAVE 3.1 – Plot af fordelingen af svar
# =============================================================================

# barplot() returnerer søjlernes x-positioner (bp), så vi kan sætte tekst over
# Trin 1: tomt plot (usynlige søjler), så akserne bliver sat op
barplot(100 * andele, col = NA, border = NA, axes = FALSE, names.arg = "",
        ylim = c(0, 55))
# Trin 2: baggrund med firkanter
baggrund()
# Trin 3: de rigtige søjler tegnes oven på baggrunden (add = TRUE)
bp <- barplot(100 * andele,
              add    = TRUE,
              col    = farver,  # farve pr. søjle
              border = NA,      # ingen kant om søjlerne
              ylim   = c(0, 55),
              las    = 1,       # vandrette tal på y-aksen
              ylab   = "Andel af besvarelser (%)",
              cex.names = 0.9)  # lidt mindre tekst under søjlerne
title(ylab = "Andel af besvarelser (%)")   # y-aksens titel

# Procent og antal over hver søjle (decimal.mark = "," giver dansk komma)
text(bp, 100 * andele, pos = 3, offset = 0.4,   # pos = 3: teksten placeres lige over søjlen
     labels = paste0(format(round(100 * andele, 1), decimal.mark = ","),
                     " %\n(n = ", antal, ")"),
     cex = 0.8, col = "#3B2620")

# Titel og undertitel (adj = 0 = venstrestillet)
title("Hvordan ser du mulighederne for at låne penge til din virksomhed?",
      adj = 0, line = 2.6, cex.main = 1.1, col.main = "#3B2620")
mtext(paste0("Virksomheder i industri, transport og byggeri med 5+ ansatte (n = ",
             sum(antal), ")"),
      side = 3, adj = 0, line = 1.2, cex = 0.85, col = "#6B4334")

# Kilde nederst til venstre
mtext(kilde, side = 1, adj = 0, line = 4, cex = 0.7, col = "#6B4334")


# =============================================================================
# 3. OPGAVE 3.2 – CUMULATIVE LINK MODEL
# =============================================================================
# En CLM bruges, når svaret er ORDNET (har en rækkefølge), men afstanden
# mellem kategorierne ikke er et tal. Modellen beregner, hvordan de
# forklarende variable påvirker oddsen for at svare i en mere positiv kategori.

# ---- Klargør data til modellen ---------------------------------------------
# Behold kun svar på skalaen (dvs. fjern "Ved ikke")
model_data <- data[data$svar %in% niveauer, ]

# ordered = TRUE fortæller R, at kategorierne har en rækkefølge. Er nødvendigt for clm
model_data$svar <- factor(model_data$svar, levels = niveauer, ordered = TRUE)

# Log af antal ansatte: forskellen på 5 og 10 ansatte betyder mere end
# forskellen på 1000 og 1005. Log gør effekten "pr. procent større".
model_data$log_ansatte <- log(model_data$ansatte)

# Byggeri sættes som referencegruppe, så de andre sektorer sammenlignes med den
#model_data$sektor <- relevel(factor(model_data$sektor), ref = "Byggeri")

# Fjern rækker med manglende data
model_data <- na.omit(model_data)

# ---- Byg modellerne trin for trin ------------------------------------------
# link = "logit" giver en ordinal logistisk regression (proportional odds)
# Vi laver modellen ud fra alle de variable vi vurderede som signifikante
model_original <- clm(svar ~ soliditet + afkast + log_ansatte + alder,
          data = model_data, link = "logit")

# summary viser afkastningsgraden ikke er signifikant. Den fjernes fra modellen
# Det vurderes den til at være siden estimatet er negativt.
summary(model_original)

# ny model med de signifikante variable
model <- clm(svar ~ soliditet + log_ansatte + alder,
             data = model_data, link = "logit")
summary(model)



# ---- Udvidet model: partial proportional odds ------------------------------
# nominal = ~ log_ansatte lader størrelse have sin egen effekt ved hvert
# svartrin, mens de øvrige variable stadig har én fælles effekt.
model_ansatte <- clm(svar ~ soliditet + alder, nominal = ~ log_ansatte,
          data = model_data, link = "logit")

# model_ansatte er statistisk signifikant
anova(model, model_ansatte)
summary(model_ansatte)
summary(model)

# Siden ansatte har den største z-værdi samt model_ansatte er statistisk signifikant
# går vi med den som at have den største betydning og laver vores analyser ud fra den variabel


# ---- Forudsagte sandsynligheder ---------------------------------------------
# Hvad er sandsynligheden for hvert svar for en "typisk" byggevirksomhed
# med forskellig størrelse? (øvrige variable sat til medianen)
nye_data <- data.frame(
  soliditet   = median(model_data$soliditet),
  log_ansatte = log(c(5, 10, 25, 50, 100, 250)),
  alder       = median(model_data$alder)
)

# predict giver sandsynligheden for de forskellige svartyper ved forskellige niveauer af ansatte
pred <- predict(model, newdata = nye_data, type = "prob")$fit


# =============================================================================
# 3. OPGAVE 3.3 – FORKLARENDE VARIABEL VS. SVAR
# =============================================================================

# ---- Hjælpefunktion: stablet 100 %-søjlediagram ----------------------------
stablet_plot <- function(gruppe, svar, titel, undertitel, xlab) {
  
  tab <- table(svar, gruppe)                    # rækker = svar, kolonner = grupper
  pct <- 100 * prop.table(tab, margin = 2)      # margin = 2: procent inden for hver gruppe
  navn <- paste0(colnames(tab), "\n(n = ", colSums(tab), ")")   # gruppenavn + antal
  
  par(mar = c(6.5, 5, 5, 9), xpd = TRUE)          # stor højre margen til forklaringen
  
  # Tomt plot -> baggrund med firkanter -> søjlerne oven på (add = TRUE)
  barplot(pct, col = NA, border = NA, axes = FALSE, names.arg = rep("", ncol(pct)),
          space = 0.4)
  par(xpd = FALSE)          # baggrunden må ikke gå ud over plotområdet
  baggrund()
  par(xpd = TRUE)           # tekst og forklaring må gerne stå i margenen
  
  bp <- barplot(pct,
                add       = TRUE,
                col       = farver[rownames(pct)],
                border    = "white",
                las       = 1,
                names.arg = navn,
                ylab      = "Andel af virksomheder (%)",
                cex.names = 0.85,
                space     = 0.4)                # afstand mellem søjlerne
  title(ylab = "Andel af virksomheder (%)")     # y-aksens titel
  mtext(xlab, side = 1, line = 3.6, col = "#3B2620")
  
  # Placér procenttal midt i hvert farvefelt (kun felter på mindst 4 %)
  midt <- apply(pct, 2, function(x) cumsum(x) - x / 2)
  for (j in seq_len(ncol(pct))) {
    vis <- pct[, j] >= 4
    text(bp[j], midt[vis, j], paste0(round(pct[vis, j]), " %"),
         col = tekstfarve[rownames(pct)[vis]], cex = 0.75)
  }
  
  # Forklaring (legend) til højre for diagrammet
  legend(par("usr")[2] + 0.2, 100,
         legend = rev(rownames(pct)),
         fill   = rev(farver[rownames(pct)]),
         border = NA, bty = "n",
         title  = "Lånemuligheder", cex = 0.8)
  
  title(titel, adj = 0, line = 2.6, cex.main = 1.1, col.main = "#3B2620")
  mtext(undertitel, side = 3, adj = 0, line = 1.2, cex = 0.85, col = "#6B4334")
  mtext(kilde, side = 1, adj = 0, line = 5.2, cex = 0.7, col = "#6B4334")   # kilde
  round(pct, 1)   # returnér procenttabellen, så den også kan ses i konsollen
}


# ---- Data til figurerne (uden "Ved ikke") ----------------------------------
med_svar <- data[data$svar %in% niveauer, ]
svar_fak <- factor(med_svar$svar, levels = niveauer)


# ---- Figur 3.3: svar efter antal ansatte -----------------------------------
# Størrelse er den stærkeste forklarende variabel i modellen.
str_gruppe <- cut(med_svar$ansatte,
                  breaks = c(4, 9, 19, 49, 99, Inf),
                  labels = c("5-9", "10-19", "20-49", "50-99", "100+"))

stablet_plot(str_gruppe, svar_fak,
             "Jo større virksomhed, desto bedre ser den lånemulighederne",
             "Svarfordeling efter antal ansatte ('Ved ikke' udeladt)",
             "Antal ansatte")


# ---- Ekstra figur: svar efter soliditetsgrad -------------------------------
# right = FALSE: grænsen hører til gruppen ovenover (fx 20 % er i "20-40 %")
sol_gruppe <- cut(med_svar$soliditet,
                  breaks = c(-Inf, 20, 40, 60, Inf),
                  labels = c("Under 20 %", "20-40 %", "40-60 %", "Over 60 %"),
                  right  = FALSE)

stablet_plot(sol_gruppe, svar_fak,
             "Lånemuligheder efter soliditetsgrad",
             "Svarfordeling efter soliditetsgrad 2020 ('Ved ikke' udeladt)",
             "Soliditetsgrad (egenkapital / samlede aktiver)")

# =============================================================================
# 4. SIDEQUEST – LÅNEMULIGHEDS-BEREGNER
# =============================================================================
# Funktionen bruger den endelige model (m4) til at forudsige, hvordan en
# virksomhed med de valgte egenskaber vil svare på spørgsmålet.
# Den returnerer sandsynligheden for hvert svar og tegner et søjlediagram.

laaneberegner <- function(ansatte, soliditet, alder, sektor = "Byggeri") {
  
  # 1) Lav en "ny virksomhed" med samme variabelnavne som i modellen
  ny <- data.frame(
    soliditet   = soliditet,
    log_ansatte = log(ansatte),            # modellen bruger log(ansatte)
    alder       = alder
  )
  
  # 2) predict() giver sandsynligheden for hvert af de fem svar
  p <- predict(model, newdata = ny, type = "prob")$fit[1, ]
  names(p) <- niveauer
  
  # 3) Tegn resultatet
  #par(mar = c(5.5, 5, 5, 1), xpd = FALSE)
  barplot(100 * p, col = NA, border = NA, axes = FALSE, names.arg = "", ylim = c(0, 100))
  baggrund()
  bp <- barplot(100 * p, add = TRUE, col = farver[niveauer], border = NA,
                las = 1, ylim = c(0, 100), cex.names = 0.9)
  title(ylab = "Sandsynlighed (%)", xlab = "Forudsagt svar")
  text(bp, 100 * p, paste0(format(round(100 * p, 1), decimal.mark = ","), " %"),
       pos = 3, offset = 0.4, cex = 0.85, col = "#3B2620")
  title(paste0("Mest sandsynlige svar: ", niveauer[which.max(p)]),
        adj = 0, line = 2.6, cex.main = 1.1, col.main = "#3B2620")
  mtext(paste0(ansatte, " ansatte · soliditet ", soliditet, " % · ", alder,
               " år · ", sektor),
        side = 3, adj = 0, line = 1.2, cex = 0.85, col = "#6B4334")
  mtext(paste(kilde, "· model m4"), side = 1, adj = 0, line = 4.3, cex = 0.7, col = "#6B4334")
  
  round(p, 3)   # returnér sandsynlighederne
}

# ---- Prøv beregneren --------------------------------------------------------
laaneberegner(ansatte = 6,   soliditet = 25, alder = 18)
laaneberegner(ansatte = 250, soliditet = 55, alder = 45)
