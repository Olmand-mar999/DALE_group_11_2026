###############################################################################
# OLA 5 – Sidequest: lånemuligheds-beregner (Shiny) – udgave til shinyapps.io
# Gruppe 11
#
# Denne fil kører af sig selv (den skal ikke bruge opgave3_clm.R, når den er
# lagt op). Modellen m5 hentes fra filen m5.rds i samme mappe.
# m5.rds laves én gang med deploy_beregner.R.
###############################################################################

library(shiny)
library(ordinal)   # skal være indlæst, for at predict() virker på en clm-model

# ---- Modellen og faste værdier ----------------------------------------------
m5 <- readRDS("m5.rds")

niveauer <- c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode")

farver <- c("Meget dårlige" = "#4A2F26", "Dårlige" = "#8A5444", "Neutrale" = "#C9A397",
            "Gode" = "#E8B4B0", "Meget gode" = "#C77A7E", "Ved ikke" = "#CDB4AA")

kilde <- paste0("Kilde: Egne beregninger på data fra ",
                "'regnskaber_industri_transport_byg_5_25000_ansatte_anonym' ",
                "(spørgsmålet er fiktivt)")

# Baggrund med firkanter (samme som i opgave3_clm.R)
baggrund <- function(antal_lodrette = 12, farve = "#EBC9C5") {
  u <- par("usr")
  abline(h = axTicks(2), col = farve, lwd = 1)
  abline(v = seq(u[1], u[2], length.out = antal_lodrette + 1), col = farve, lwd = 1)
}

# ---- Beregneren (samme som laaneberegner() i opgave3_clm.R) -----------------
laaneberegner <- function(ansatte, aktiver) {   # aktiver i mio. kr.
  ny <- data.frame(log_ansatte = log(ansatte),
                   log_balance = log(aktiver * 1000))   # balancen er i 1.000 kr.
  p <- predict(m5, newdata = ny, type = "prob")$fit[1, ]
  names(p) <- niveauer

  par(mar = c(5.5, 5, 5, 1), xpd = FALSE)
  barplot(100 * p, col = NA, border = NA, axes = FALSE, names.arg = "", ylim = c(0, 100))
  baggrund()
  bp <- barplot(100 * p, add = TRUE, col = farver[niveauer], border = NA,
                las = 1, ylim = c(0, 100), cex.names = 0.9)
  title(ylab = "Sandsynlighed (%)", xlab = "Forudsagt svar")
  text(bp, 100 * p, paste0(format(round(100 * p, 1), decimal.mark = ","), " %"),
       pos = 3, offset = 0.4, cex = 0.85, col = "#3B2620")
  title(paste0("Mest sandsynlige svar: ", niveauer[which.max(p)]),
        adj = 0, line = 2.6, cex.main = 1.1, col.main = "#3B2620")
  mtext(paste0(ansatte, " ansatte · aktiver ", format(aktiver, decimal.mark = ","), " mio. kr."),
        side = 3, adj = 0, line = 1.2, cex = 0.85, col = "#6B4334")
  mtext(paste(kilde, "· model m5"), side = 1, adj = 0, line = 4.3, cex = 0.7, col = "#6B4334")
  round(p, 3)
}

# ---- Relevante lånemuligheder (vores egen tommelfingerregel) ----------------
laanemuligheder <- function(p, ansatte, soliditet, sektor) {
  pos     <- unname(p["Gode"] + p["Meget gode"])
  smv     <- ansatte <= 250
  lav_sol <- soliditet < 30

  niveau <- c(
    "Banklån"            = ifelse(pos >= 0.6, 3, ifelse(pos >= 0.4, 2, 1)),
    "Kassekredit"        = ifelse(pos >= 0.6, 3, 2),
    "Leasing"            = ifelse(lav_sol | sektor %in% c("Transport", "Byggeri"), 3, 2),
    "Factoring"          = ifelse(pos < 0.6 | lav_sol, 2, 1),
    "EIFO Vækstkaution"  = ifelse(!smv, 1, ifelse(pos < 0.75, 3, 2)),
    "EIFO Vækstlån"      = ifelse(pos < 0.6, 3, 2),
    "EIFO Soliditetslån" = ifelse(smv & lav_sol, 3, 1)
  )
  beskrivelse <- c(
    "Banklån"            = "Lån til en bestemt investering med faste afdrag",
    "Kassekredit"        = "Fleksibel kredit til den daglige drift",
    "Leasing"            = "Leje af biler/maskiner – aktivet er selv sikkerheden",
    "Factoring"          = "Salg af ubetalte fakturaer – penge med det samme",
    "EIFO Vækstkaution"  = "Staten kautionerer for en del af banklånet (op til 250 ansatte)",
    "EIFO Vækstlån"      = "Lån fra EIFO sammen med banken til vækstinvesteringer",
    "EIFO Soliditetslån" = "Styrker egenkapitalen, banken medfinansierer min. 50 % (op til 250 ansatte)"
  )
  vurdering <- c("Mindre relevant", "Kan være relevant", "Oplagt")[niveau]

  res <- data.frame(Lånetype = names(niveau), Vurdering = vurdering,
                    Hvad = beskrivelse[names(niveau)], niveau = niveau,
                    row.names = NULL, check.names = FALSE)
  res <- res[order(-res$niveau), ]
  res$niveau <- NULL
  res
}

# ---- Kilder og forklaringer til lånetyperne ---------------------------------
kilder <- list(
  pwc         = c("PwC: Få indblik i, hvilke lån du kan få gennem et pengeinstitut",
                  "https://www.pwc.dk/da/services/sme/artikler/bankfinansiering.html"),
  kvk         = c("KVK: Types of financing (leasing og factoring)",
                  "https://kvk.nl/en/finance/types-of-financing"),
  op          = c("OP: Financing of growth and investments (leasing)",
                  "https://www.op.fi/corporate-customers/customer-relationship/financial-coaching-for-entrepreneurs/investments-and-financing-growth/financing-of-growth-and-investments"),
  wk          = c("Wolters Kluwer: Asset-based financing for small businesses (factoring)",
                  "https://www.wolterskluwer.com/da-dk/expert-insights/asset-based-financing-for-small-businesses"),
  kaution     = c("EIFO: Produktark Vækstkaution (2024)",
                  "https://eifo.dk/media/0jupqbpq/produktark-vaekstkaution-version-13112024.pdf"),
  vaekstlaan  = c("EIFO: Vækstlån",
                  "https://eifo.dk/media/ykwklnaa/vaekstlaan.pdf"),
  em          = c("Erhvervsministeriet: Faktaark om EIFO's vækstlåneordning",
                  "https://www.em.dk/Media/638743882713711210/Faktaark%20om%20v%c3%a6kstl%c3%a5neordning.pdf"),
  soliditet   = c("EIFO: Soliditetslån – produktside (2024)",
                  "https://eifo.dk/media/lwvf1rqv/soliditetslaan-produktside-paa-eifodk-april-2024.pdf"),
  soliditet25 = c("EIFO: SME-præsentation, Soliditetslån (december 2025)",
                  "https://eifo.dk/media/cnppjy0n/sme-standardpraesentation_december-2025-soliditetsla-n.pdf")
)

laanetyper <- list(
  list(navn = "Banklån",
       hvad = "Et lån fra banken til en bestemt investering, fx nyt it-udstyr eller en maskine. Lånet betales typisk tilbage med faste månedlige eller kvartalsvise afdrag over udstyrets levetid.",
       passer = "Virksomheder med stabil økonomi, som banken vurderer kreditværdige.",
       obs = "Banken kreditvurderer virksomheden, og hvor godt virksomheden er forberedt, kan påvirke, hvor meget den kan låne.",
       kilder = c("pwc")),
  list(navn = "Kassekredit",
       hvad = "En kredit knyttet til virksomhedens driftskonto. Virksomheden kan trække på den efter behov og betale tilbage, når der kommer penge ind.",
       passer = "Udsving i den daglige likviditet, fx når kunderne betaler sent.",
       obs = "Bruges til drift og ikke til større investeringer. Kræver ligesom banklån en kreditvurdering.",
       kilder = c("pwc")),
  list(navn = "Leasing",
       hvad = "Virksomheden lejer fx biler eller maskiner i stedet for at købe dem. Leasingselskabet ejer aktivet, og virksomheden betaler et fast beløb hver måned.",
       passer = "Køretøjer, maskiner og udstyr – og virksomheder, der ikke vil binde kapital. Aktivet fungerer selv som sikkerhed.",
       obs = "Virksomheden ejer ikke aktivet. Ved aftalens udløb kan det afhængigt af aftalen afleveres, lejes videre eller købes.",
       kilder = c("kvk", "op")),
  list(navn = "Factoring",
       hvad = "Virksomheden sælger sine ubetalte fakturaer til et factoringselskab og får pengene hurtigt i stedet for at vente på kunderne. Det er et salg af tilgodehavender og ikke et lån.",
       passer = "Virksomheder med midlertidige likviditetsproblemer, fx fordi de vokser hurtigt.",
       obs = "Factoring er ikke billigt, fordi factoringselskabet køber fakturaerne med rabat.",
       kilder = c("kvk", "wk")),
  list(navn = "EIFO Vækstkaution",
       hvad = "EIFO (Danmarks Eksport- og Investeringsfond) kautionerer for en del af et lån, så banken, realkreditinstituttet eller leasing- og factoringselskabet tør yde finansieringen.",
       passer = "Små og mellemstore virksomheder med op til 250 ansatte og dansk CVR-nummer.",
       obs = "Det er finansieringsinstituttet, fx banken, der kreditvurderer virksomheden og anmelder lånet til EIFO. EIFO kautionerer højst for de første 10 år.",
       kilder = c("kaution")),
  list(navn = "EIFO Vækstlån",
       hvad = "Lån direkte fra EIFO til virksomheder, der skal investere – fx i nye produktionsfaciliteter, nye markeder eller grøn omstilling – men ikke kan skaffe nok kapital i deres bank.",
       passer = "Virksomheder med en investeringsplan, hvor banken ikke kan løfte hele finansieringen.",
       obs = "Lånet ydes i samarbejde med private parter, ofte virksomhedens bank, men man kan også søge direkte hos EIFO.",
       kilder = c("vaekstlaan", "em")),
  list(navn = "EIFO Soliditetslån",
       hvad = "Et lån, der styrker virksomhedens soliditet, fx ved kapacitetsudvidelse eller generationsskifte, så den står stærkere over for långivere.",
       passer = "Små og mellemstore virksomheder med højst 250 fuldtidsansatte.",
       obs = "Pengeinstituttet skal medfinansiere mindst 50 % og søger på virksomhedens vegne. Ifølge EIFO's præsentation fra december 2025 er renten CIBOR3 plus et tillæg på 6-12 % og etableringsgebyret 10.000 kr.",
       kilder = c("soliditet", "soliditet25"))
)

kilde_links <- function(noegler) {
  tagList(lapply(noegler, function(k) tags$li(tags$a(kilder[[k]][1], href = kilder[[k]][2], target = "_blank"))))
}


# ---- UI ---------------------------------------------------------------------
ui <- fluidPage(
  tags$style("h2, h3, h4 { color: #3B2620; }
              .irs-bar, .irs-single { background: #8A5444 !important; border-color: #8A5444 !important; }
              .nav-tabs > li.active > a { color: #3B2620 !important; font-weight: 600; }
              .nav-tabs > li > a { color: #8A5444; }
              .laan-kort { border: 1px solid #EBC9C5; border-radius: 10px; padding: 14px 18px; margin-bottom: 14px; }
              .laan-kort h3 { margin-top: 0; }
              .kilde { color: #6B4334; font-size: 12px; }
              a { color: #8A5444; }"),

  titlePanel("Lånemuligheds-beregner", windowTitle = "Lånemuligheds-beregner"),

  tabsetPanel(
    tabPanel("Beregner",
             br(),
             sidebarLayout(
               sidebarPanel(
                 numericInput("ans", "Antal ansatte", value = 16, min = 5, max = 1000, step = 1),
                 numericInput("aktiver", "Samlede aktiver (mio. kr.)", value = 11, min = 0.5, max = 5000, step = 1),
                 helpText("Modellen (m5) bruger kun antal ansatte og aktiver."),
                 hr(),
                 helpText("Bruges kun til vurderingen af lånetyperne:"),
                 sliderInput("sol", "Soliditetsgrad (%)", min = 8, max = 88, value = 41),
                 radioButtons("sektor", "Sektor",
                              choices = c("Byggeri", "Industri", "Transport", "Øvrige"),
                              selected = "Industri", inline = TRUE)
               ),
               mainPanel(
                 plotOutput("plot", height = "420px"),
                 h4("Sandsynligheder"),
                 tableOutput("tabel"),
                 h4("Relevante lånemuligheder"),
                 tableOutput("laan"),
                 p("Vurderingen af lånetyperne er vores egen tommelfingerregel og ikke en del af modellen. ",
                   "Banken laver altid sin egen kreditvurdering. Se fanen 'Lånetyperne forklaret' for detaljer.",
                   class = "kilde"),
                 h4("Kilder"),
                 tags$ul(class = "kilde",
                         tags$li("Model: egne beregninger på data fra 'regnskaber_industri_transport_byg_5_25000_ansatte_anonym' (spørgsmålet er fiktivt), model m5 (balance + antal ansatte) estimeret med ordinal::clm()"),
                         kilde_links(names(kilder)))
               )
             )
    ),
    tabPanel("Lånetyperne forklaret",
             br(),
             p("Her er de lånetyper, som beregneren vurderer. Teksten bygger på kilderne under hver lånetype."),
             lapply(laanetyper, function(l) {
               div(class = "laan-kort",
                   h3(l$navn),
                   p(strong("Hvad er det? "), l$hvad),
                   p(strong("Passer til: "), l$passer),
                   p(strong("Vær opmærksom på: "), l$obs),
                   tags$ul(class = "kilde", kilde_links(l$kilder)))
             })
    )
  )
)


# ---- Server -----------------------------------------------------------------
server <- function(input, output, session) {

  ansatte <- reactive({
    a <- input$ans
    if (is.null(a) || is.na(a)) a <- 16
    min(max(round(a), 5), 1000)
  })

  aktiver <- reactive({
    a <- input$aktiver
    if (is.null(a) || is.na(a)) a <- 11
    min(max(a, 0.5), 5000)
  })

  sandsynlighed <- reactive({
    ny <- data.frame(log_ansatte = log(ansatte()),
                     log_balance = log(aktiver() * 1000))
    p <- predict(m5, newdata = ny, type = "prob")$fit[1, ]
    names(p) <- niveauer
    p
  })

  output$plot <- renderPlot({
    laaneberegner(ansatte(), aktiver())
  })

  output$tabel <- renderTable({
    p <- sandsynlighed()
    data.frame(Svar = niveauer,
               Sandsynlighed = paste0(format(round(100 * p, 1), decimal.mark = ","), " %"))
  })

  output$laan <- renderTable({
    laanemuligheder(sandsynlighed(), ansatte(), input$sol, input$sektor)
  })
}

shinyApp(ui = ui, server = server)
