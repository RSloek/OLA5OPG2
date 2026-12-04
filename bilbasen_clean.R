# Kører på AWS-serveren via cron:  cd ~/git/OLA5OPG2 && Rscript bilbasen_clean.R
# Bygger på 1.1_Bilbasen.R og 2_SQL.R fra OLA4

# 1. PAKKER ====================================================================
library(chromote)
library(rvest)
library(stringr)
library(DBI)
library(RMariaDB)
library(logr)


# 2. START LOG, BROWSER OG DATABASE ============================================

nu <- format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "Europe/Copenhagen")

#start browser
browsersession <- ChromoteSession$new()

#start database
con <- dbConnect(MariaDB(),
                 host     = "localhost",
                 user     = Sys.getenv("DB_BRUGER"),
                 password = Sys.getenv("DB_KODE"),
                 dbname   = "bilbasen")

# start log
log_open(file_name = paste0("bilbasen_", format(Sys.time(), "%Y.%m.%d_%H-%M-%S"), ".log"),
         show_notes = FALSE)
log_print("Script startet.")

# 3. SØGNINGER =================================================================

soegninger <- c(
  "VW el"   = "https://www.bilbasen.dk/brugt/bil/vw?cartype=mikro&fuel=3&pricetype=Retail&sellertypes=dealer",
  "Fiat el" = "https://www.bilbasen.dk/brugt/bil/fiat?cartype=mikro&fuel=3&pricetype=Retail&sellertypes=dealer&yearfrom=2020&yearto=2022"
)

for (navn in names(soegninger)) {

  # 3.1 HENT BILER FRA SØGNINGENS SIDER =========================================

  Bilbasedf <- data.frame()

  for (i in 1:5) {

    side_url <- paste0(soegninger[navn], "&page=", i)
    log_print(paste("Henter side", i, side_url))

    browsersession$Page$navigate(side_url)
    Sys.sleep(4)

    html <- browsersession$Runtime$evaluate("document.documentElement.outerHTML")$result$value
    page <- read_html(html)
    biler <- html_elements(page, "article[data-e2e='search-result-card']")

    if (i == 1) log_print(paste("Bilbasen viser:", html_text(html_element(page, "title"))))
    log_print(paste(length(biler), "annoncekort på side", i))

    for (j in 1:length(biler)) {
      tryCatch({

        testbil <- biler[[j]]

        logo_url <- html_attr(html_element(testbil, "img[class*='Listing_dealerLogoCard']"), "src")
        forhandler_id <- str_extract(logo_url, "[0-9a-f-]{36}")

        link <- html_attr(html_element(testbil, "a[class*='Listing_link']"), "href")
        Bil_id <- str_extract(link, "[0-9]+$")

        pris_text <- html_text(html_element(testbil, "[class*='Listing_price']"))
        pris <- as.numeric(str_remove_all(pris_text, "[^0-9]"))

        model <- str_replace(html_text2(html_element(testbil, "[class*='Listing_makeModel']")), "\n", " ")
        lokation_text <- html_text2(html_element(testbil, "[class*='Listing_location']"))

        tags_text <- str_squish(html_text(html_elements(testbil, "ul[class*='ListingDetails_list__'] li")))
        registrering_text <- str_subset(tags_text, "^[0-9]{1,2}/[0-9]{4}$")[1]
        km_text <- str_subset(tags_text, "^[0-9.]+ km$")[1]
        rækkevidde_text <- str_subset(tags_text, "rækkevidde")[1]
        drivmiddel <- str_subset(tags_text, "^(Benzin|Diesel|El)$")[1]

        bilraekke <- data.frame(
          Bil_id = Bil_id,
          Bilmodel = model,
          Pris = pris,
          Registrerings_år = as.numeric(str_sub(registrering_text, start = -4)),
          Kørte_km = as.numeric(str_remove_all(km_text, "[^0-9]")),
          Rækkevidde = as.numeric(str_remove_all(rækkevidde_text, "[^0-9]")),
          Drivmiddel = drivmiddel,
          Forhandler_id = forhandler_id,
          Lokation = lokation_text,
          Link = link
        )
        Bilbasedf <- rbind(Bilbasedf, bilraekke)

      }, error = function(e) {
        log_print(paste("Fejl på side", i, "ved bilkort", j, conditionMessage(e)))
      })
    }

    # Sidste side har færre end 30 biler
    if (length(biler) < 30) break
  }

  Bilbasedf <- Bilbasedf[!duplicated(Bilbasedf$Bil_id), ]
  log_print(paste(navn, "-", nrow(Bilbasedf), "biler hentet"))

  # Ingen biler = noget er galt. Rør ikke databasen, ellers bliver alle biler solgt
  if (nrow(Bilbasedf) == 0) next


  # 3.2 HENT FORRIGE KØRSEL FRA DATABASEN =======================================

  # Seneste række i "pris" for hver bil i søgningen = bilens status nu
  query <- paste0("
    SELECT b.Bil_id, p.pris AS Pris, p.sold
    FROM bil b
    JOIN pris p ON p.bil_id = b.Bil_id
    WHERE b.soegning = '", navn, "'
      AND p.pris_id = (SELECT p2.pris_id
                       FROM pris p2
                       WHERE p2.bil_id = b.Bil_id
                       ORDER BY p2.scrapedate DESC, p2.pris_id DESC
                       LIMIT 1)")

  mysqldata <- dbGetQuery(con, query)
  aktive    <- mysqldata[mysqldata$sold == 0, ]
  nytScrape <- Bilbasedf


  # 3.3 FIND FORSKELLENE ========================================================

  # nye biler
  alleBiler <- dbGetQuery(con, "SELECT bil_id FROM bil")
  nyeBiler <- nytScrape[!(nytScrape$Bil_id %in% alleBiler$bil_id), ]

  # ændrede priser
  faelles  <- merge(aktive, nytScrape[, c("Bil_id", "Pris")], by = "Bil_id", suffixes = c("_gl", "_ny"))
  aendrede <- faelles[which(faelles$Pris_gl != faelles$Pris_ny), ]

  # solgte biler
  solgte <- aktive[!(aktive$Bil_id %in% nytScrape$Bil_id), ]

  # solgte biler, der er sat til salg igen
  igen <- nytScrape[nytScrape$Bil_id %in% mysqldata$Bil_id[mysqldata$sold == 1], ]

  # nye forhandlere
  glForh  <- dbGetQuery(con, "SELECT forhandler_id FROM forhandler")
  nyeForh <- nyeBiler[!is.na(nyeBiler$Forhandler_id) & !(nyeBiler$Forhandler_id %in% glForh$forhandler_id),
                      c("Forhandler_id", "Lokation")]
  nyeForh <- nyeForh[!duplicated(nyeForh$Forhandler_id), ]

  log_print(paste(navn, "-", nrow(nyeBiler), "nye biler,", nrow(aendrede), "ændrede priser,",
                  nrow(solgte), "solgte,", nrow(igen), "til salg igen,", nrow(nyeForh), "nye forhandlere"))


  # 3.4 OPDATER DATABASEN =======================================================

  # nye forhandlere i "forhandler"
  dbWriteTable(con, "forhandler", nyeForh, append = TRUE)

  # nye biler i "bil"
  bilNy <- data.frame(
    Bil_id             = nyeBiler$Bil_id,
    forhandler_id      = nyeBiler$Forhandler_id,
    soegning           = rep(navn, nrow(nyeBiler)),
    model              = nyeBiler$Bilmodel,
    `registrerings_år` = nyeBiler$Registrerings_år,
    `kørte_km`         = nyeBiler$Kørte_km,
    drivmiddel         = nyeBiler$Drivmiddel,
    `rækkevidde`       = nyeBiler$Rækkevidde,
    link               = nyeBiler$Link,
    check.names        = FALSE)

  dbWriteTable(con, "bil", bilNy, append = TRUE)

  # nye rækker i "pris": nye biler, ændrede priser, solgte og til salg igen
  # (solgte biler får deres sidste pris og sold = 1)
  prisNy <- data.frame(
    bil_id     = c(nyeBiler$Bil_id, aendrede$Bil_id, solgte$Bil_id, igen$Bil_id),
    pris       = c(nyeBiler$Pris,   aendrede$Pris_ny, solgte$Pris,  igen$Pris),
    sold       = c(rep(0, nrow(nyeBiler) + nrow(aendrede)), rep(1, nrow(solgte)), rep(0, nrow(igen))))
  prisNy$scrapedate <- rep(nu, nrow(prisNy))

  dbWriteTable(con, "pris", prisNy, append = TRUE)

  log_print(paste(navn, "- gemt i databasen"))
}


# 4. LUK BROWSER, DATABASE OG LOG ==============================================
browsersession$close()
dbDisconnect(con)
log_print("Script færdigt.")
log_close()
