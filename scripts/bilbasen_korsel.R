# =====================================================================
# bilbasen_korsel.R - én automatisk kørsel (køres af cron)
#   1) scraper 50 Teslaer fra Bilbasen
#   2) gemmer nye forhandlere, modeller og biler (stamdata)
#   3) gemmer pris og km for alle 50 biler med tidsstempel (variable data)
#   4) logger kørslen i logs/bilbasen.log
# =====================================================================

library(chromote)
library(rvest)
library(dplyr)
library(DBI)

# Log: vi tilføjer linjer til samme fil hver gang, så vi kan se alle kørsler
dir.create("logs", showWarnings = FALSE)
logfil <- "logs/bilbasen.log"
skriv_log <- function(tekst) {
  cat(paste(Sys.time(), tekst, "\n"), file = logfil, append = TRUE)
}

scrapedato <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
skriv_log("Kørsel startet")

bilbasechromesession <- ChromoteSession$new()
baseurl <- "https://www.bilbasen.dk/brugt/bil/tesla?includeengroscvr=true&includeleasing=false&page="

# ---------------------------------------------------------------------
# 1) Scrape side 1 og 2 (30 biler pr. side) og behold de første 50
# ---------------------------------------------------------------------
teslaerfrabilbasen <- data.frame()

for (i in 1:2) {
  bilbasechromesession$Page$navigate(paste0(baseurl, i))
  Sys.sleep(sample(3:7, 1))

  html <- bilbasechromesession$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  page <- read_html(html)
  carlist <- page %>% html_elements("article[data-e2e='search-result-card']")

  for (j in 1:length(carlist)) {
    car <- carlist[[j]]

    model <- car %>% html_element("[class*='Listing_makeModel'] h3") %>% html_text(trim = TRUE)
    variant <- car %>% html_element("[class*='Listing_makeModel']") %>% html_text(trim = TRUE)
    variant <- trimws(sub(model, "", variant))
    pris <- car %>% html_element("[class*='Listing_price']") %>% html_text(trim = TRUE)
    detaljer <- car %>% html_elements("[class*='Listing_details'] li") %>% html_text(trim = TRUE)
    beskrivelse <- car %>% html_element("[class*='Listing_description']") %>% html_text(trim = TRUE)
    lokation <- car %>% html_element("[class*='Listing_location'] span") %>% html_text(trim = TRUE)
    link <- car %>% html_element("a[data-e2e='search-result-link']") %>% html_attr("href")
    forhandlerlogo <- car %>% html_element("img[alt='Forhandlerlogo']") %>% html_attr("src")

    tesla <- data.frame(
      carid = basename(link), model, variant, pris,
      aargang = detaljer[1], km = detaljer[2], raekkevidde = detaljer[3], braendstof = detaljer[4],
      beskrivelse, lokation, link, forhandlerlogo
    )
    teslaerfrabilbasen <- rbind(teslaerfrabilbasen, tesla)
  }
}

teslaerfrabilbasen <- head(teslaerfrabilbasen, 50)
skriv_log(paste("Biler scrapet:", nrow(teslaerfrabilbasen)))

# ---------------------------------------------------------------------
# 2) Gå ind på hver bil og hent forhandlernavn, adresse og CVR
# ---------------------------------------------------------------------
teslaerfrabilbasen$forhandlernavn <- NA
teslaerfrabilbasen$forhandleradresse <- NA
teslaerfrabilbasen$CVR <- NA

for (i in 1:nrow(teslaerfrabilbasen)) {
  tryCatch({
    bilbasechromesession$Page$navigate(teslaerfrabilbasen$link[i])
    Sys.sleep(sample(3:7, 1))

    html <- bilbasechromesession$Runtime$evaluate("document.documentElement.outerHTML")$result$value
    bilside <- read_html(html)

    teslaerfrabilbasen$forhandlernavn[i] <- bilside %>%
      html_element("[data-e2e='vip-section-dealer-info'] h2") %>% html_text(trim = TRUE)
    teslaerfrabilbasen$forhandleradresse[i] <- bilside %>%
      html_element("[data-e2e='seller-address']") %>% html_text(trim = TRUE)
    CVRforhandler <- bilside %>%
      html_element("[class*='bas-MuiSellerInfoComponent-cvr']") %>% html_text(trim = TRUE)
    teslaerfrabilbasen$CVR[i] <- trimws(sub("CVR-nr.:", "", CVRforhandler))
  }, error = function(e) {
    skriv_log(paste("Kunne ikke hente bil", teslaerfrabilbasen$carid[i]))
  })
}

bilbasechromesession$close()

# ---------------------------------------------------------------------
# 3) Rens data (samme som i opgave 2.2)
# ---------------------------------------------------------------------
renset <- teslaerfrabilbasen %>%
  mutate(
    carid = as.integer(carid),
    pris = as.integer(gsub("[^0-9]", "", pris)),
    km = as.integer(gsub("[^0-9]", "", km)),
    braendstof = ifelse(raekkevidde == "El", "El", braendstof),
    raekkevidde = ifelse(raekkevidde == "El", NA, raekkevidde),
    raekkevidde = as.integer(gsub("[^0-9]", "", raekkevidde)),
    foersteregistrering = as.character(as.Date(paste0("1/", aargang), format = "%d/%m/%Y")),
    saelgertype = ifelse(is.na(CVR), "privat", "forhandler"),
    modelnavn = trimws(sub("Tesla", "", model))
  )

# ---------------------------------------------------------------------
# 4) Gem i databasen - kun det vi ikke har i forvejen
# ---------------------------------------------------------------------
con <- dbConnect(
  RMariaDB::MariaDB(),
  host = "localhost",
  user = Sys.getenv("DB_USER"),       # står i ~/.Renviron på serveren
  password = Sys.getenv("DB_PASS"),
  dbname = "bilbasen"
)

# Forhandlere: tilføj nye
gamle_forhandlere <- dbGetQuery(con, "SELECT * FROM Forhandlere")
nye_forhandlere <- renset %>%
  filter(saelgertype == "forhandler") %>%
  distinct(CVR, ForhandlerNavn = forhandlernavn, Adresse = forhandleradresse, .keep_all = TRUE) %>%
  select(CVR, ForhandlerNavn, Adresse, LogoURL = forhandlerlogo) %>%
  anti_join(gamle_forhandlere, by = c("CVR", "ForhandlerNavn", "Adresse")) %>%
  mutate(ForhandlerID = max(c(0, gamle_forhandlere$ForhandlerID)) + row_number())
dbAppendTable(con, "Forhandlere", nye_forhandlere)

# Modeller: tilføj nye
gamle_modeller <- dbGetQuery(con, "SELECT * FROM Modeller")
nye_modeller <- renset %>%
  distinct(Model = modelnavn, Variant = variant) %>%
  anti_join(gamle_modeller, by = c("Model", "Variant")) %>%
  mutate(ModelID = max(c(0, gamle_modeller$ModelID)) + row_number(), Maerke = "Tesla")
dbAppendTable(con, "Modeller", nye_modeller)

# Biler: tilføj dem vi ikke har set før
forhandlere <- dbGetQuery(con, "SELECT ForhandlerID, CVR, ForhandlerNavn, Adresse FROM Forhandlere")
modeller <- dbGetQuery(con, "SELECT ModelID, Model, Variant FROM Modeller")
gamle_biler <- dbGetQuery(con, "SELECT CarID FROM Biler")

nye_biler <- renset %>%
  filter(!carid %in% gamle_biler$CarID) %>%
  left_join(forhandlere, by = c("CVR", "forhandlernavn" = "ForhandlerNavn", "forhandleradresse" = "Adresse")) %>%
  left_join(modeller, by = c("modelnavn" = "Model", "variant" = "Variant")) %>%
  transmute(
    CarID = carid, ModelID, ForhandlerID, SaelgerType = saelgertype,
    FoersteRegistrering = foersteregistrering, Braendstof = braendstof,
    RaekkeviddeKm = raekkevidde, Lokation = lokation, Link = link
  )
dbAppendTable(con, "Biler", nye_biler)

# Priser: alle 50 biler får en ny række med denne kørsels tidsstempel
priser <- renset %>%
  transmute(CarID = carid, ScrapeDato = scrapedato, Pris = pris, Km = km, Beskrivelse = beskrivelse)
dbAppendTable(con, "Priser", priser)

# Link hver bil til sin seneste pris
dbExecute(con, "UPDATE Biler b SET SenestePrisID = (SELECT MAX(p.PrisID) FROM Priser p WHERE p.CarID = b.CarID)")

skriv_log(paste("Nye forhandlere:", nrow(nye_forhandlere),
                "| Nye modeller:", nrow(nye_modeller),
                "| Nye biler:", nrow(nye_biler),
                "| Priser gemt:", nrow(priser)))

dbDisconnect(con)
skriv_log("Kørsel slut")
