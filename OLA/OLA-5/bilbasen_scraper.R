library(chromote)
library(rvest)
library(stringr)
library(dplyr)
library(DBI)
library(RMySQL)

# ============================================================
# Opsætning
# ============================================================

invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
Sys.setenv(TZ = "Europe/Copenhagen")
Sys.setenv(CHROMOTE_CHROME = "/usr/bin/google-chrome-stable")
set_chrome_args(c("--no-sandbox", "--disable-gpu", "--disable-dev-shm-usage"))

# Rscript bilbasen_scraper.R --test henter 2 sider og ruller databasen tilbage
TEST      <- "--test" %in% commandArgs(trailingOnly = TRUE)
MAX_SIDER <- if (TEST) 2 else 300
logfil    <- "/home/ubuntu/bilbasen/koersel.log"

log_msg <- function(...) {
  l <- paste0(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " | ", ...)
  cat(l, "\n", file = logfil, append = TRUE, sep = "")
  cat(l, "\n", sep = "")
}

# De to lukkede søgninger
soegninger <- c(
  vw_el_suv = "https://www.bilbasen.dk/brugt/bil/vw?cartype=mikro&cartype=stationcar&cartype=suv&cartype=cuv&fuel=3&includeengroscvr=true&includeleasing=false&page="
)

# ============================================================
# Scrape bilbasen.dk
# ============================================================

# Funktion der laver én dataframe ud fra én sides HTML
lav_df <- function(html_tekst) {
  side  <- read_html(html_tekst)
  if (grepl("ingen resultater der matcher", html_text(side))) return(NULL)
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
}

# Gør tallene rene: id, pris, km, årgang og rækkevidde
rens <- function(d) {
  d <- unique(d)
  d$id <- as.numeric(sub(".*/([0-9]+).*", "\\1", d$link))
  d <- d[!is.na(d$id), ]
  d <- distinct(d, id, .keep_all = TRUE)
  d$scrapedate <- Sys.Date()

  d$pris <- as.numeric(gsub("[^0-9]", "", d$pris_txt))

  km_match <- regexpr("[0-9.]+ km( \\||$)", d$detaljer)
  d$km <- NA
  d$km[km_match != -1] <- as.numeric(gsub("[^0-9]", "", regmatches(d$detaljer, km_match)))

  d$aargang <- suppressWarnings(
    ifelse(grepl("[0-9]{1,2}/[0-9]{4}", d$detaljer),
           as.numeric(sub(".*?[0-9]{1,2}/([0-9]{4}).*", "\\1", d$detaljer)), NA))

  d$raekkevidde <- suppressWarnings(
    ifelse(grepl("[0-9]+ km r\u00e6kkevidde", d$detaljer),
           as.numeric(sub(".*?([0-9]+) km r\u00e6kkevidde.*", "\\1", d$detaljer)), NA))
  d
}

# Henter alle sider i én søgning, og prøver hver side op til 3 gange
scrape <- function(baseurl) {
  b <- ChromoteSession$new()
  samlet <- list()
  set_id <- c()

  for (i in 1:MAX_SIDER) {
    df <- NULL
    for (forsog in 1:3) {
      df <- tryCatch({
        b$Page$navigate(str_c(baseurl, i))
        Sys.sleep(sample(3:7, 1))
        lav_df(b$Runtime$evaluate("document.documentElement.outerHTML")$result$value)
      }, error = function(e) NULL)
      if (!is.null(df) && nrow(df) > 0) break
      Sys.sleep(5)
    }

    if (is.null(df) || nrow(df) == 0) { log_msg("  Side ", i, ": ingen annoncer, stopper"); break }

    ids <- as.numeric(sub(".*/([0-9]+).*", "\\1", df$link))
    if (all(ids %in% set_id)) { log_msg("  Side ", i, ": ingen nye annoncer, stopper"); break }

    set_id <- c(set_id, ids)
    samlet[[i]] <- df
    if (i %% 10 == 0) log_msg("  side ", i, " hentet")
  }

  b$close()
  if (length(samlet) == 0) return(NULL)
  rens(do.call(rbind, samlet))
}

# ============================================================
# Indsæt data i sql
# ============================================================

# dbWriteTable virker ikke med RMySQL på serveren, så vi laver INSERT selv
q <- function(x) paste0("'", gsub("'", "''", gsub("\\\\", "\\\\\\\\", x)), "'")

indsaet <- function(con, tabel, d) {
  if (nrow(d) == 0) return(invisible())

  tekst <- function(k) {
    v <- if (is.numeric(k)) format(k, scientific = FALSE, trim = TRUE) else q(as.character(k))
    v[is.na(k)] <- "NULL"
    v
  }

  for (idx in split(seq_len(nrow(d)), ceiling(seq_len(nrow(d)) / 400))) {
    r <- do.call(paste, c(unname(lapply(d[idx, , drop = FALSE], tekst)), sep = ", "))
    dbExecute(con, paste0("INSERT INTO ", tabel, " (",
                          paste0("`", names(d), "`", collapse = ", "),
                          ") VALUES ", paste0("(", r, ")", collapse = ", ")))
  }
}

gem <- function(con, df, alle_ids, commit) {

  # seneste pris for hver bil i databasen
  senste <- dbGetQuery(con, paste0(
    "SELECT p.car_id AS id, p.pris AS pris_db, p.sold FROM bil_priser p JOIN ",
    "(SELECT car_id, MAX(pris_id) AS m FROM bil_priser GROUP BY car_id) x ",
    "ON x.m = p.pris_id"))
  eks_biler <- dbGetQuery(con, "SELECT car_id FROM biler")$car_id
  eks_fh    <- dbGetQuery(con, "SELECT logo_link FROM forhandler")$logo_link

  dbExecute(con, "START TRANSACTION")

  tryCatch({
    # nye forhandlere
    fh <- df[!is.na(df$logo) & !duplicated(df$logo) & !df$logo %in% eks_fh, ]
    indsaet(con, "forhandler", data.frame(logo_link  = fh$logo,
                                          lokation   = substr(fh$lokation, 1, 150),
                                          scraped_at = fh$scrapedate))

    fmap <- dbGetQuery(con, "SELECT forhandler_id, logo_link FROM forhandler")
    df$forhandler_id <- fmap$forhandler_id[match(df$logo, fmap$logo_link)]

    # nye biler
    nye <- anti_join(df, data.frame(id = eks_biler), by = "id")
    indsaet(con, "biler", data.frame(car_id        = nye$id,
                                     model         = substr(nye$model, 1, 100),
                                     forhandler_id = nye$forhandler_id,
                                     aargang       = nye$aargang,
                                     km            = nye$km,
                                     raekkevidde   = nye$raekkevidde,
                                     link          = substr(nye$link, 1, 500),
                                     scraped_at    = nye$scrapedate))

    # nye priser: nye biler, ændrede priser og biler der er kommet til salg igen
    p <- df[!is.na(df$pris), ] %>%
      left_join(senste, by = "id") %>%
      filter(is.na(pris_db) | pris != pris_db | sold == 1)

    indsaet(con, "bil_priser", data.frame(car_id     = p$id,
                                          pris       = p$pris,
                                          sold       = rep(0, nrow(p)),
                                          scraped_at = p$scrapedate))

    # solgte biler: aktive i databasen, men ikke længere på bilbasen
    aktive <- filter(senste, sold == 0)
    solgte <- anti_join(aktive, data.frame(id = alle_ids), by = "id")

    # hvis scrapet er alt for lille, markeres ingen som solgt
    if (nrow(solgte) > 0 && length(alle_ids) < 0.8 * nrow(aktive)) {
      log_msg("ADVARSEL: for få biler hentet i forhold til aktive, ingen markeres som solgt")
      solgte <- solgte[0, ]
    }

    indsaet(con, "bil_priser", data.frame(car_id     = solgte$id,
                                          pris       = solgte$pris_db,
                                          sold       = rep(1, nrow(solgte)),
                                          scraped_at = rep(Sys.Date(), nrow(solgte))))

    dbExecute(con, if (commit) "COMMIT" else "ROLLBACK")
    log_msg("Gemt: ", nrow(nye), " nye biler, ", nrow(p), " nye prisrækker, ",
            nrow(solgte), " solgte", if (!commit) " (test, rullet tilbage)" else "")

  }, error = function(e) {
    try(dbExecute(con, "ROLLBACK"), silent = TRUE)
    log_msg("FEJL ved skrivning, rullet tilbage: ", conditionMessage(e))
    quit(status = 1)
  })
}

# ============================================================
# Kør
# ============================================================

log_msg("===== Kørsel start", if (TEST) " (test)" else "", " =====")

if (any(grepl("SAET_URL_IND", soegninger))) {
  log_msg("FEJL: den anden søgning er ikke udfyldt")
  quit(status = 1)
}

alle <- list()
fejl <- FALSE

for (navn in names(soegninger)) {
  log_msg("Søgning ", navn, " starter")
  d <- tryCatch(scrape(soegninger[[navn]]),
                error = function(e) { log_msg("FEJL: ", conditionMessage(e)); NULL })
  if (is.null(d) || nrow(d) == 0) {
    log_msg("FEJL: ingen biler hentet for ", navn)
    fejl <- TRUE
    next
  }
  log_msg("  Hentet ", nrow(d), " biler")
  alle[[navn]] <- d
}

if (fejl) {
  log_msg("Afbryder uden at skrive til databasen, en søgning fejlede")
  quit(status = 1)
}

df <- distinct(do.call(rbind, alle), id, .keep_all = TRUE)
alle_ids <- df$id

if (any(is.na(df$pris))) {
  log_msg(sum(is.na(df$pris)), " biler uden pris springes over")
  df <- df[!is.na(df$pris), ]
}

if (TEST) print(head(df[, c("id", "model", "pris", "km", "aargang", "raekkevidde", "lokation")], 10))

con <- tryCatch(
  dbConnect(RMySQL::MySQL(), user = Sys.getenv("DB_USER"), password = Sys.getenv("DB_PASS"),
            dbname = "bilbasen", host = "127.0.0.1"),
  error = function(e) { log_msg("FEJL: MySQL-forbindelse: ", conditionMessage(e)); quit(status = 1) })

dbExecute(con, "SET NAMES utf8mb4")
gem(con, df, alle_ids, commit = !TEST)
dbDisconnect(con)

log_msg("===== Kørsel slut =====")
