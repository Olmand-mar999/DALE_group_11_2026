library(chromote)
library(rvest)
library(stringr)
library(dplyr)
library(RMariaDB)
library(DBI)
library(logr)

# Opret logmappe, hvis den ikke eksisterer
logmappe <- "/home/ubuntu/scrape_logs"

if (!dir.exists(logmappe)) {
  dir.create(logmappe, recursive = TRUE)
}

# Navngiv logfil efter dato og tidspunkt
logfil <- file.path(
  logmappe,
  paste0(
    "bilbasen_",
    format(Sys.time(), "%Y-%m-%d_%H-%M-%S"),
    ".log"
  )
)

log_open(logfil)

# Starttidspunkt
start_tid <- Sys.time()

log_print("======================================")
log_print("Bilbasen scraper startet")
log_print(paste("Starttidspunkt:", start_tid))
log_print("======================================")

baseurl <- "https://www.bilbasen.dk/brugt/bil/vw?fuel=3&includeengroscvr=true&includeleasing=false&page="

log_print("Starter webscraping")
log_print(paste("Base URL:", baseurl))

options(chromote.headless = T)
browser_sesh <- ChromoteSession$new()

alle_sider <- list() 

for (i in 1:100) {
  side_url <- str_c(baseurl, i)
  browser_sesh$Page$navigate(side_url)
  Sys.sleep(sample(3:7,1,replace = F))
  alle_sider[[i]] <- browser_sesh$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  print(str_c("Side ", i, " hentet"))
}

browser_sesh$close()

log_print("Webscraping gennemført")

# Funktion der laver én dataframe ud fra én sides HTML
lav_df <- function(html_tekst) {
  tryCatch({
    side  <- read_html(html_tekst)
    biler <- html_elements(side, "article[class*='Listing_listing']")   # én pr. bil
    data.frame(
      model    = html_text2(html_element(biler, "[class*='Listing_makeModel']")),
      pris_txt = html_text2(html_element(biler, "[class*='Listing_price']")),
      detaljer = sapply(biler, function(b) {
      paste(html_text2(html_elements(b, "[class*='ListingDetails_listItem']")),
              collapse = " | ")
      }),
      lokation = html_text2(html_element(biler, "[class*='Listing_location']")),
      link     = html_attr(html_element(biler, "a"), "href"),
      logo     = sub("\\?.*", "", html_attr(html_element(biler, "img[class*='dealerLogoCard']"), "src")),
     stringsAsFactors = FALSE
   )
  }, error = function(e) {
    log_print(paste("FEJL i lav_df:", conditionMessage(e)))
    return(NULL) # returnerer null, for den side der ikke kunne indlæses. Fortsættes efter det
    
  })
}

# Kør på alle sider og saml til én dataframe
df_liste <- lapply(alle_sider, lav_df)
bilbasen_df <- do.call(rbind, df_liste)

# gem alle unikke biler
bilbasen_df <- unique(bilbasen_df)

# Sørger for jeg faktisk har biler i mit scrape, ellers vil alle mine biler registreres som solgte  
if (nrow(bilbasen_df) < 1000) {
  log_print("FEJL: For få biler hentet. Databaseopdatering afbrudt.")
  stop("Scrapingresultatet er for lille!")
}


log_print(paste(
  "Antal unikke biler hentet:",
  nrow(bilbasen_df)
))

# ID: tallet til sidst i linket ".../58-pro-performance-family-5d/7031939" -> 7031939
bilbasen_df$id <- as.numeric(sub(".*/([0-9]+).*", "\\1", bilbasen_df$link))

bilbasen_df <- distinct(bilbasen_df, id, .keep_all = TRUE)
bilbasen_df$scrapedate <- Sys.Date()

# Pris som tal: "249.900 kr." -> 249900
bilbasen_df$pris <- as.numeric(gsub("[^0-9]", "", bilbasen_df$pris_txt))

# Kilometer: tag tallet foran "km |" eller "km" sidst (ikke "km rækkevidde")
km_match <- regexpr("[0-9.]+ km( \\||$)", bilbasen_df$detaljer)
bilbasen_df$km <- NA
bilbasen_df$km[km_match != -1] <- as.numeric(gsub("[^0-9]", "",
                                                  regmatches(bilbasen_df$detaljer, km_match)))

# Årgang: "3/2019" -> 2019
bilbasen_df$aargang <- ifelse(grepl("[0-9]{1,2}/[0-9]{4}", bilbasen_df$detaljer),
                              as.numeric(sub(".*?[0-9]{1,2}/([0-9]{4}).*", "\\1",
                                             bilbasen_df$detaljer)),NA)

# Rækkevidde for elbiler: "420 km rækkevidde" -> 420
bilbasen_df$raekkevidde <- ifelse(grepl("[0-9]+ km rækkevidde", bilbasen_df$detaljer),
                                  as.numeric(sub(".*?([0-9]+) km rækkevidde.*", "\\1",
                                                 bilbasen_df$detaljer)),NA)


wc <- dbConnect(MariaDB(),
              host = "localhost",
              user = "root",
              password = "kurtwerner",
              db = "bilbasen2",
              port = "3306")

log_print("Databaseforbindelse oprettet")

# ============================================================
# 1. Hent det eksisterende data fra databasen
# ============================================================

# Eksisterende forhandlere
eksisterende_forhandlere <- dbGetQuery(wc, "
  SELECT * FROM forhandler
")

log_print(paste(
  "Eksisterende forhandlere hentet fra databasen:",
  nrow(eksisterende_forhandlere)
))

# Eksisterende biler
eksisterende_biler <- dbGetQuery(wc, "
  SELECT * FROM biler
")

log_print(paste(
  "Eksisterende biler hentet fra databasen:",
  nrow(eksisterende_biler)
))

# Hele prishistorikken
eksisterende_priser <- dbGetQuery(wc, "
  SELECT * FROM bil_priser
")

log_print(paste(
  "Eksisterende prisregistreringer hentet fra databasen:",
  nrow(eksisterende_priser)
))


# ============================================================
# 2. Find og indsæt nye forhandlere
# ============================================================

nye_forhandlere <- bilbasen_df %>%
  filter(!is.na(logo), logo != "") %>%
  distinct(logo) %>%
  anti_join(
    eksisterende_forhandlere,
    by = c("logo" = "logo_link")
  )

log_print(paste(
  "Nye forhandlere fundet:",
  nrow(nye_forhandlere)
))

# Indsæt kun nye forhandlere
if (nrow(nye_forhandlere) > 0) {
  
  forhandlere_til_sql <- data.frame(
    logo_link = nye_forhandlere$logo,
    scraped_at = Sys.Date()
  )
  
  dbWriteTable(
    wc,
    "forhandler",
    forhandlere_til_sql,
    append = TRUE,
    row.names = FALSE
  )
}

# Hent forhandlerlisten igen, så nye ID'er kommer med
fmap <- dbGetQuery(wc, "
  SELECT forhandler_id, logo_link
  FROM forhandler
")


# ============================================================
# 3. Tilføj forhandler_id til det nye scrape
# ============================================================

bilbasen_df$forhandler_id <-
  fmap$forhandler_id[
    match(bilbasen_df$logo, fmap$logo_link)
  ]


# ============================================================
# 4. Find nye biler
# ============================================================

nye_biler <- bilbasen_df %>%
  anti_join(
    eksisterende_biler,
    by = c("id" = "car_id")
  )

log_print(paste(
  "Nye biler fundet:",
  nrow(nye_biler)
))

# Indsæt nye biler i bil-tabellen
if (nrow(nye_biler) > 0) {
  
  biler <- nye_biler %>%
    transmute(
      car_id = id,
      model = model,
      forhandler_id = forhandler_id,
      aargang = aargang,
      km = km,
      raekkevidde = raekkevidde,
      link = link,
      scraped_at = scrapedate
    )
  
  dbWriteTable(
    wc,
    "biler",
    biler,
    append = TRUE,
    row.names = FALSE
  )
}


# ============================================================
# 5. Find seneste prisregistrering for hver bil
# ============================================================

# Sortér prishistorikken og behold seneste registrering
seneste_priser <- eksisterende_priser %>%
  arrange(scraped_at, pris_id) %>%
  group_by(car_id) %>%
  slice_tail(n = 1) %>%
  ungroup()


# ============================================================
# 6. Find nye priser og prisændringer
# ============================================================

nye_priser <- bilbasen_df %>%
  left_join(
    seneste_priser %>%
      select(
        car_id,
        gammel_pris = pris,
        gammel_sold = sold
      ),
    by = c("id" = "car_id")
  ) %>%
  filter(
    is.na(gammel_pris) |
      pris != gammel_pris |
      gammel_sold == 1
  ) %>%
  transmute(
    car_id = id,
    pris = pris,
    scraped_at = scrapedate,
    sold = 0
  )

log_print(paste(
  "Nye prisregistreringer:",
  nrow(nye_priser)
))

# ============================================================
# 7. Find solgte biler
# ============================================================

# Biler, der tidligere var aktive, men ikke længere findes
# i det nye scrape.

solgte_priser <- seneste_priser %>%
  filter(sold == 0) %>%
  anti_join(
    bilbasen_df,
    by = c("car_id" = "id")
  ) %>%
  transmute(
    car_id = car_id,
    pris = pris,
    scraped_at = Sys.Date(),
    sold = 1
  )

log_print(paste(
  "Solgte biler registreret:",
  nrow(solgte_priser)
))

# ============================================================
# 8. Indsæt nye priser og solgte biler
# ============================================================

if (nrow(solgte_priser) > 0) {
  
  dbWriteTable(
    wc,
    "bil_priser",
    solgte_priser,
    append = TRUE,
    row.names = FALSE
  )
}

if (nrow(nye_priser) > 0) {
  
  dbWriteTable(
    wc,
    "bil_priser",
    nye_priser,
    append = TRUE,
    row.names = FALSE
  )
}


# ============================================================
# 9. Afslut
# ============================================================

log_print("======================================")
log_print("Bilbasen scraper afsluttet")

antal_biler_efter <- dbGetQuery(
  wc,
  "SELECT COUNT(*) AS antal FROM biler"
)$antal

log_print(paste(
  "Biler i databasen efter opdatering:",
  antal_biler_efter
))

log_print(paste(
  "Samlet køretid:",
  round(difftime(Sys.time(), start_tid, units = "mins"), 2),
  "minutter"
))

log_close()

dbDisconnect(wc)
