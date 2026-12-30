#!/usr/bin/env Rscript
# =============================================================================
# scraper.R
# Scrapes finn.no for-sale (bolig til salgs) listings in Oslo.
# New listings are inserted into a local SQLite database.
# Already-seen finn IDs are skipped (idempotent).
# Run by GitHub Actions twice a month, or manually: Rscript finn-housing/scraper.R
# =============================================================================

library(httr2)
library(rvest)
library(DBI)
library(RSQLite)
library(dplyr)
library(stringr)
library(lubridate)

# ── Config ────────────────────────────────────────────────────────────────────
local({
  f <- sub("--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  source(file.path(if (length(f)) dirname(normalizePath(f[1])) else getwd(), "common.R"),
         local = globalenv())
})

MAX_PAGES <- as.integer(Sys.getenv("FINN_MAX_PAGES", "10"))  # max search-result pages to scrape per run
PAGE_SLEEP <- 1.5    # seconds between search-result page fetches
DETAIL_SLEEP <- 1.2  # seconds between individual listing fetches

# How many useless fetches in a row before we conclude finn.no is blocking us
# (or has changed its HTML) and stop scraping. Keeps a blocked run from burning
# 10+ CI minutes on requests that will all fail, while keeping what we have.
MAX_CONSECUTIVE_FAILURES <- 10L

BASE_SEARCH_URL <- paste0(
  "https://www.finn.no/realestate/homes/search.html",
  "?location=0.20061",   # Oslo / Akershus region
  "&sort=PUBLISHED_DESC"
)

# The general search only reaches the newest ~500 ads, and most of those are
# flats. This second search goes straight for houses in the price range we care
# about. (property_type: 1 = enebolig, 2 = tomannsbolig, 4 = rekkehus.)
HOUSE_SEARCH_URL <- paste0(
  BASE_SEARCH_URL,
  "&property_type=1&property_type=2&property_type=4",
  # finn.no filters on asking price, we on total price (a few percent higher)
  "&price_from=", HOUSE_PRICE_MIN - 400000L, "&price_to=", HOUSE_PRICE_NEAR
)
HOUSE_MAX_PAGES <- 6L

UA <- paste0(
  "Mozilla/5.0 (Windows NT 10.0; Win64; x64) ",
  "AppleWebKit/537.36 (KHTML, like Gecko) ",
  "Chrome/124.0.0.0 Safari/537.36"
)

# ── Database setup ────────────────────────────────────────────────────────────
dir.create(dirname(DB_PATH), recursive = TRUE, showWarnings = FALSE)
con <- dbConnect(SQLite(), DB_PATH)

migrate_db(con)

existing_ids <- dbGetQuery(con, "SELECT finn_id FROM listings")$finn_id
message("Eksisterende annonser i DB: ", length(existing_ids))

# ── Crash safety net ──────────────────────────────────────────────────────────
# finn.no breaks in a new way every few months. An abort here used to take the
# whole pipeline with it: the CSV was never written, and because the step failed,
# classify.R and the commit step never ran — so an entire scrape was discarded.
# Instead: keep what the DB has, flag the run as degraded, and exit 0 so the
# analysis downstream still runs on the data that did survive. The phases below
# are individually guarded too; this is the net for the bug we have not hit yet.
scrape_degraded <- FALSE

options(error = function() {
  cat("::warning::finn.no-skrapingen stoppet uventet - lagrer delvise resultater og fortsetter.\n")
  message("\n!! Uventet feil — eksporterer det databasen har og avslutter pent.")
  try(export_snapshot(con), silent = TRUE)
  try(dbDisconnect(con), silent = TRUE)
  quit(save = "no", status = 0)
})

# ── HTML fetch helper ─────────────────────────────────────────────────────────
# Returns NULL when the ad is gone (404/410) — callers already treat NULL as
# "no data". Those codes are a definitive answer, so they are not retried:
# retrying spent ~7s per delisted ad in the backfill passes, and those passes
# are full of them. 429 and 5xx still get the full retry treatment.
fetch_html <- function(url) {
  with_retry(function() {
    resp <- request(url) |>
      req_headers("User-Agent" = UA, "Accept-Language" = "nb-NO,nb;q=0.9") |>
      req_timeout(30) |>
      req_error(is_error = function(resp)
        resp_status(resp) >= 400 && !resp_status(resp) %in% c(404L, 410L)) |>
      req_perform()
    if (resp_status(resp) %in% c(404L, 410L)) return(NULL)
    read_html(resp_body_string(resp))
  }, max_attempts = 3L, base_wait = 2)
}

# ── Parse a number from a messy string (e.g. "5 990 000 kr" → 5990000) ───────
parse_number_no <- function(x) {
  if (is.na(x) || nchar(trimws(x)) == 0) return(NA_integer_)
  n <- as.integer(gsub("[^0-9]", "", x))
  if (length(n) == 0 || is.na(n)) NA_integer_ else n
}

# ── Extract finn_id from a finn.no listing URL ────────────────────────────────
extract_finn_id <- function(href) {
  m <- str_match(href, "finnkode=(\\d+)")
  if (!is.na(m[1, 2])) return(m[1, 2])
  # Fallback: last numeric segment in URL path
  m2 <- str_match(href, "/(\\d{6,})/?$")
  if (!is.na(m2[1, 2])) return(m2[1, 2])
  NA_character_
}

# ── Scrape one search-results page → data.frame of basic listing info ─────────
# NOTE: finn.no HTML structure can change. If selectors break, inspect the page
#       and update the css() calls below. Data attributes (data-*) are more
#       stable than class names.
scrape_search_page <- function(page_num, base_url = BASE_SEARCH_URL) {
  url <- paste0(base_url, "&page=", page_num)
  message("  Henter søkeside ", page_num, ": ", url)

  doc <- tryCatch(fetch_html(url), error = function(e) {
    message("  Klarte ikke hente side ", page_num, ": ", e$message)
    NULL
  })
  if (is.null(doc)) return(NULL)

  # ── Try to find listing cards ─────────────────────────────────────────────
  # Finn.no renders listing cards as <article> elements.
  # The link to the full listing is in an <a> tag inside each card.
  cards <- html_elements(doc, "article")

  if (length(cards) == 0) {
    # Fallback: any link pointing to a realestate ad
    warning("Ingen <article>-kort funnet på side ", page_num,
            " — finn.no HTML kan ha endret seg. Faller tilbake til ren lenke-uthenting.")
    links <- html_elements(doc, "a[href*='finnkode']")
    if (length(links) == 0) {
      message("  Ingen annonsekort funnet på side ", page_num, " — stopper paginering.")
      return(NULL)
    }
    hrefs <- html_attr(links, "href")
    ids   <- vapply(hrefs, extract_finn_id, character(1))
    ids   <- unique(ids[!is.na(ids)])
    return(data.frame(finn_id = ids, title = NA_character_, price = NA_integer_,
                      size_card = NA_real_, bedrooms = NA_integer_,
                      property_type = NA_character_,
                      address = NA_character_, url = paste0("https://www.finn.no/realestate/homes/ad.html?finnkode=", ids),
                      stringsAsFactors = FALSE))
  }

  # ── Extract fields from each card ────────────────────────────────────────
  rows <- lapply(cards, function(card) {
    # Link & finn_id
    link_node <- html_element(card, "a[href*='finnkode'], a[href*='/realestate/']")
    href      <- if (!is.null(link_node)) html_attr(link_node, "href") else NA_character_
    if (is.na(href)) return(NULL)
    finn_id   <- extract_finn_id(href)
    if (is.na(finn_id)) return(NULL)
    full_url  <- if (startsWith(href, "http")) href else paste0("https://www.finn.no", href)

    # Title — usually the first heading in the card
    title_node <- html_element(card, "h2, h3, [class*='heading'], [class*='title']")
    title      <- if (!is.null(title_node)) trimws(html_text(title_node)) else NA_character_

    # The rest is plain text on the card: "... 155 m² 10 990 000 kr
    # Totalpris: 11 265 840 kr ∙ Selveier ∙ Tomannsbolig ∙ 4 soverom". New-build
    # projects show a price range; first_number() then gives the lowest price.
    # (Title removed first: it often mentions the size of a plot or a room.)
    card_text <- str_squish(gsub("\u00a0", " ", html_text2(card)))
    if (!is.na(title)) card_text <- sub(str_squish(title), "", card_text, fixed = TRUE)
    after     <- function(pattern) str_match(card_text, pattern)[, 2]
    price     <- as.integer(first_number(after("Totalpris:\\s*(\\d[\\d ]*)")))
    size_card <- first_number(after("([\\d,]+) m²"))
    bedrooms  <- as.integer(first_number(after("∙ (\\d+)[^∙]{0,6} soverom")))
    property_type <- after("∙ (Leilighet|Enebolig|Rekkehus|Tomannsbolig|Garasje/Parkering)")

    # Address — text below the title, often in a <p> or <span>
    addr_node <- html_element(card, "[class*='realestate-location'], p, [class*='address'], [class*='location']")
    address   <- if (!is.null(addr_node)) trimws(html_text(addr_node)) else NA_character_
    # Clean up: remove title duplication
    if (!is.na(title) && !is.na(address) && startsWith(address, title)) {
      address <- trimws(substring(address, nchar(title) + 1))
    }

    data.frame(finn_id = finn_id, title = title, price = price,
               size_card = size_card, bedrooms = bedrooms,
               property_type = property_type, address = address,
               url = full_url, stringsAsFactors = FALSE)
  })

  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) return(NULL)
  bind_rows(rows)
}

# ── Broker domain → display name lookup ──────────────────────────────────────
# Keyed on the first subdomain segment of the broker's external link URL.
BROKER_DOMAINS <- c(
  "dnbeiendom"     = "DNB Eiendom",
  "privatmegleren" = "PrivatMegleren",
  "eie"            = "EIE Eiendomsmegling",
  "krogsveen"      = "Krogsveen",
  "aktiv"          = "Aktiv Eiendomsmegling",
  "nordvik"        = "Nordvik",
  "obos"           = "OBOS Eiendomsmeglere",
  "garanti"        = "Garanti Eiendomsmegling",
  "sem-johnsen"    = "Sem & Johnsen",
  "usbl"           = "USBL",
  "meglerhuset"    = "Meglerhuset",
  "foss"           = "Foss & Co",
  "home"           = "Home Eiendomsmegling",
  "remax"          = "RE/MAX",
  "buysellrent"    = "Buy Sell Rent",
  "ambita"         = "Ambita",
  "estate"         = "Estate Eiendomsmegling"
)

# ── The shape of a detail record ──────────────────────────────────────────────
# Every field scrape_listing_detail() can return must be listed here. A field
# missing from the returned list arrives at dbExecute() as NULL, and SQLite
# rejects that with "Parameter N does not have length 1" — which is exactly how
# a blocked fetch used to abort the whole run: the old failure path omitted
# floor and has_balcony, so the first insert after a block killed the script.
empty_detail <- function() {
  list(title = NA_character_, price = NA_integer_,
       size_sqm = NA_real_, rooms = NA_integer_,
       address = NA_character_, neighborhood = NA_character_,
       property_type = NA_character_, year_built = NA_integer_,
       description = NA_character_, broker = NA_character_,
       floor = NA_integer_, has_balcony = NA_integer_,
       area = NA_character_, bedrooms = NA_integer_,
       plot_sqm = NA_real_, size_internal = NA_real_)
}

# ── Oslo area from the ad's breadcrumb ────────────────────────────────────────
# The trail ends "... > Eiendom > Bolig til salgs > Oslo > <område>", so the
# crumb after the city is the district. The old selector looked for a
# breadcrumb aria-label/class that finn.no does not use, which is why the
# neighborhood column ended up empty for 608 of 637 live listings.
extract_area <- function(doc) {
  trail <- str_squish(html_text(html_elements(doc, "nav a, [class*='breadcrumb'] a")))
  trail <- trail[nzchar(trail)]
  if (length(trail) == 0) return(NA_character_)

  anchors <- which(trail %in% c("Oslo", "Bolig til salgs"))
  cand <- if (length(anchors) > 0 && max(anchors) < length(trail)) {
    trail[max(anchors) + 1L]
  } else {
    trail[length(trail)]
  }

  # When the trail is missing, these site-chrome links are what is left.
  chrome <- c("Logg inn", "FINN.no", "FINN.no Mulighetenes marked", "For bedrifter",
              "Varslinger", "Ny annonse", "Gå til annonsen", "Eiendom",
              "Bolig til salgs", "Oslo")
  if (cand %in% chrome || nchar(cand) > 45) return(NA_character_)
  cand
}

# Fill in anything the parser did not produce, so every record stays bindable.
complete_detail <- function(d) {
  base <- empty_detail()
  for (nm in names(base)) base[[nm]] <- db_val(d[[nm]])
  base
}

# TRUE when a detail page yielded nothing usable — i.e. the fetch was blocked or
# the HTML changed, as opposed to a listing that is genuinely sparse.
detail_is_empty <- function(d) {
  all(is.na(c(d$title, d$price, d$size_sqm, d$address)))
}

# ── Key facts (the dt/dd pairs on an ad) ──────────────────────────────────────
# Returns a lookup function: exact label first, then "label contains key".
# partial = FALSE matters for "Rom", which is also contained in "Soverom".
fact_lookup <- function(doc) {
  labels <- tolower(str_squish(html_text(html_elements(doc, "dt"))))
  values <- str_squish(html_text(html_elements(doc, "dd")))
  n <- min(length(labels), length(values))
  labels <- labels[seq_len(n)]; values <- values[seq_len(n)]

  function(keys, partial = TRUE) {
    keys <- tolower(keys)
    for (k in keys) {
      hit <- values[labels == k & nzchar(values)]
      if (length(hit) > 0) return(hit[1])
    }
    if (partial) for (k in keys) {
      hit <- values[grepl(k, labels, fixed = TRUE) & nzchar(values)]
      if (length(hit) > 0) return(hit[1])
    }
    NA_character_
  }
}

# First number in a fact: "1 234 m² (eiet)" → 1234, "112,5 m²" → 112.5
first_number <- function(x) {
  m <- str_match(x, "(\\d{1,3}(?:[\\s\u00a0.]\\d{3})+|\\d+)(?:,(\\d+))?")
  if (is.na(m[1, 1])) return(NA_real_)
  as.numeric(paste0(gsub("[^0-9]", "", m[1, 2]), ".", if (is.na(m[1, 3])) "0" else m[1, 3]))
}

# ── The ad text ───────────────────────────────────────────────────────────────
# The ad's own "om boligen" / "beskrivelse" section if it is there, otherwise the
# longest text among the likely places. Never just the first match: that used to be the photo counter ("1/30"), so the AI
# classified thousands of listings without ever seeing a description.
extract_description <- function(doc) {
  heading <- "[self::h2 or self::h3 or self::h4][contains(translate(., 'OBM', 'obm'), 'om boligen')]"
  # Closing costs and the like sit in look-alike blocks; they are not the ad text.
  xml2::xml_remove(html_elements(doc, "[data-testid='sales-costs'], [data-testid='html-omkostninger']"))
  own <- str_squish(html_text2(html_elements(
    doc, "[data-testid='om boligen'], [data-testid='beskrivelse']")))
  own <- str_remove(own, "^(Om boligen|Beskrivelse)\\s*")
  own <- own[!is_junk_description(own)]
  if (length(own) > 0) return(str_trunc(own[which.max(nchar(own))], 6000))

  blocks <- c(
    html_text2(html_elements(doc, xpath = paste0("//*", heading, "/parent::*"))),
    html_text2(html_elements(doc, xpath = paste0(
      "//*[contains(translate(concat(@class, ' ', @id, ' ', @data-testid), 'DESCRIPTION', ",
      "'description'), 'description')]"))),
    html_attr(html_elements(doc, "meta[property='og:description'], meta[name='description']"),
              "content")
  )
  blocks <- str_squish(str_remove(blocks, "^\\s*Om boligen\\s*"))
  blocks <- blocks[!is_junk_description(blocks)]
  if (length(blocks) == 0) return(NA_character_)
  str_trunc(blocks[which.max(nchar(blocks))], 6000)
}

# ── Can this listing still be bought? ─────────────────────────────────────────
# Returns list(status, area, price) — area and price come free from the same fetch.
# "sold"     — the ad carries finn.no's Solgt badge
# "inactive" — the ad carries the Inaktiv badge: unpublished, so not for sale
#              even though it is still readable and has no Solgt badge
# "gone"     — the ad has been removed (404/410)
# "active"   — the ad is published and parseable
# NA         — could not tell (network trouble, unparseable page); left
#              unchanged in the DB so a bad network day never retires live ads.
#
# Both badges are elements whose ENTIRE text is the word. Do not grep the page
# for "solgt": every ad, sold or not, contains the phrase "Hva er denne boligen
# solgt for tidligere?".
check_listing_status <- function(finn_id, url) {
  tryCatch(
    with_retry(function() {
      resp <- request(url) |>
        req_headers("User-Agent" = UA, "Accept-Language" = "nb-NO,nb;q=0.9") |>
        req_timeout(30) |>
        # A 404 is an answer ("this ad is gone"), not a failure to retry.
        req_error(is_error = function(resp) FALSE) |>
        req_perform()

      if (resp_status(resp) >= 400) return(list(status = "gone", area = NA_character_, price = NA_integer_))

      doc    <- read_html(resp_body_string(resp))
      remember_history(con, finn_id, doc)
      labels <- str_squish(html_text(html_elements(doc, "span, div, p, strong, a, h1, h2")))
      area   <- extract_area(doc)
      price  <- as.integer(first_number(fact_lookup(doc)(c("Totalpris", "Prisantydning"))))

      # Checked in this order: a sold ad is usually unpublished too, and "sold"
      # is the more informative of the two.
      if (any(labels %in% c("Solgt", "SOLGT")))     return(list(status = "sold",     area = area, price = price))
      if (any(labels %in% c("Inaktiv", "INAKTIV"))) return(list(status = "inactive", area = area, price = price))
      if (length(html_elements(doc, "dl dt")) == 0) return(list(status = NA_character_, area = area, price = price))
      list(status = "active", area = area, price = price)
    }, max_attempts = 2L, base_wait = 2),
    error = function(e) {
      message("    Statussjekk mislyktes for ", finn_id, ": ", conditionMessage(e))
      list(status = NA_character_, area = NA_character_, price = NA_integer_)
    }
  )
}

# ── Scrape individual listing page for extra details ──────────────────────────
# url must be the ad's own: new-build projects live under /project/ and
# /projectsingle/, and answer 404 ("gone") under /homes/.
scrape_listing_detail <- function(finn_id, url) {

  doc <- tryCatch(fetch_html(url), error = function(e) {
    message("    Detaljhenting mislyktes for ", finn_id, ": ", e$message)
    NULL
  })
  if (is.null(doc)) return(empty_detail())
  remember_history(con, finn_id, doc)

  get_fact <- fact_lookup(doc)
  if (length(html_elements(doc, "dt")) == 0)
    message("    ADVARSEL: ingen dt/dd-fakta funnet for ", finn_id,
            " — finn.no HTML kan ha endret seg")

  # ── Title (h1 on the detail page) ────────────────────────────────────────
  title_node <- html_element(doc, "h1")
  title <- if (!is.null(title_node)) trimws(html_text(title_node)) else NA_character_

  # ── Price ─────────────────────────────────────────────────────────────────
  # Prefer "Totalpris" (includes shared debt / fellesgjeld for co-ops).
  # For properties with no shared debt, "Totalpris" is absent and
  # "Prisantydning" / "Pris" IS the total price — so fall back to those.
  price <- as.integer(first_number(get_fact(c("Totalpris", "Prisantydning", "Pris"))))

  # Fallback 1: dedicated price element by data-testid or class
  if (is.na(price)) {
    price_node <- html_element(
      doc,
      "[data-testid*='totalpris'], [data-testid*='Totalpris'], [data-testid*='total-price']"
    )
    if (!is.null(price_node)) price <- parse_number_no(html_text(price_node))
  }

  # Fallback 2: scan inline elements for text containing "kr" + a large number
  if (is.na(price)) {
    cands <- html_elements(doc, "span, p, div, strong, b, td, li")
    for (node in cands) {
      txt <- trimws(html_text(node))
      if (nchar(txt) > 50) next   # skip big blocks — price labels are short
      if (grepl("kr", txt, ignore.case = TRUE) &&
          grepl("[0-9][\\s\\.][0-9]{3}", txt, perl = TRUE)) {
        candidate <- parse_number_no(txt)
        if (!is.na(candidate) && candidate > 500000 && candidate < 200000000) {
          price <- candidate
          break
        }
      }
    }
  }

  # Fallback 3: regex on the raw page body near the word "totalpris"
  if (is.na(price)) {
    raw_txt <- tryCatch(html_text(html_element(doc, "body")), error = function(e) NA_character_)
    if (!is.na(raw_txt)) {
      m <- str_match(raw_txt,
                     "(?i)totalpris[^0-9]{0,30}([1-9][0-9 \\.\\u00a0]{4,14})")
      if (!is.na(m[1, 2])) {
        candidate <- parse_number_no(m[1, 2])
        if (!is.na(candidate) && candidate > 500000) price <- candidate
      }
    }
  }

  if (is.na(price)) message("    MERK: pris fortsatt NA etter alle fallbacks for ", finn_id)

  # ── Size ──────────────────────────────────────────────────────────────────
  # size_sqm is total BRA, as for every listing already stored; the interior
  # area (BRA-i) is kept in its own column.
  size_sqm      <- first_number(get_fact(c("Bruksareal", "BRA", "Primærrom", "P-ROM")))
  size_internal <- first_number(get_fact(c("Internt bruksareal", "BRA-i")))
  plot_sqm      <- first_number(get_fact(c("Tomteareal", "Tomt")))

  # ── Rooms ─────────────────────────────────────────────────────────────────
  rooms    <- as.integer(first_number(get_fact(c("Rom", "Antall rom"), partial = FALSE)))
  bedrooms <- as.integer(first_number(get_fact("Soverom")))

  # ── Address ───────────────────────────────────────────────────────────────
  # Try common selectors first, then fall back to parsing the page <title>
  addr_node <- html_element(doc, "[data-testid*='address'], h1 + p, h1 ~ p")
  address <- if (!is.null(addr_node)) trimws(html_text(addr_node)) else NA_character_
  if (is.na(address) || nchar(address) == 0) {
    page_title_text <- tryCatch(
      html_text(html_element(doc, "title")), error = function(e) NA_character_
    )
    # Page title: "3-roms leilighet - Grefsenveien 35, 0485 Oslo - FINN Eiendom"
    m_addr <- str_match(page_title_text,
                        "-\\s*([^-|]+\\d{4}\\s+[A-Za-z\u00c6\u00d8\u00c5\u00e6\u00f8\u00e5]+[^-|]*)\\s*(?:-|\\|)")
    if (!is.na(m_addr[1, 2])) address <- trimws(m_addr[1, 2])
  }

  # ── Neighborhood / municipality ───────────────────────────────────────────
  neighborhood <- get_fact(c("Bydel", "Beliggenhet", "Nabolag", "Sted"))
  if (is.na(neighborhood)) {
    bc_node <- html_element(doc, "nav[aria-label*='breadcrumb'] a:last-child,
                                  [class*='breadcrumb'] a:last-child")
    if (!is.null(bc_node)) neighborhood <- trimws(html_text(bc_node))
  }
  # Fallback: match known Oslo district names against the address string
  if (is.na(neighborhood) && !is.na(address) && nchar(address) > 0) {
    known_oslo <- c(
      "Frogner", "Grünerløkka", "Majorstuen", "St. Hanshaugen",
      "Sagene", "Gamle Oslo", "Nordstrand", "Østensjø",
      "Alna", "Bjerke", "Grorud", "Stovner", "Søndre Nordstrand",
      "Ullern", "Vestre Aker", "Nordre Aker", "Sentrum", "Marka",
      "Vålerenga", "Tøyen", "Grønland", "Torshov", "Sinsen",
      "Grefsen", "Storo", "Nydalen", "Sandaker", "Bislett",
      "Holmlia", "Lambertseter", "Romsås", "Furuset", "Helsfyr"
    )
    for (d in known_oslo) {
      if (grepl(d, address, ignore.case = TRUE)) {
        neighborhood <- d
        break
      }
    }
  }

  # ── Property type ─────────────────────────────────────────────────────────
  property_type <- get_fact(c("Boligtype", "Type", "Eiendomstype"))

  # ── Year built ────────────────────────────────────────────────────────────
  year_raw   <- get_fact(c("Bygg\u00e5r", "Bygge\u00e5r", "\u00c5r bygget"))
  year_built <- suppressWarnings(as.integer(year_raw))

  # ── Description (Om boligen) ──────────────────────────────────────────────
  description <- tryCatch(extract_description(doc), error = function(e) NA_character_)

  # ── Broker (eiendomsmegler firma) ─────────────────────────────────────────
  # Broker name is not in the facts table; identify it from external link domains.
  broker <- tryCatch({
    hrefs <- html_attr(html_elements(doc, "a[href^='http']"), "href")
    hrefs <- hrefs[!is.na(hrefs) &
                   !grepl("finn\\.no|facebook|instagram|google|maps\\.app|vitecnext", hrefs,
                           ignore.case = TRUE)]
    found <- NA_character_
    for (h in hrefs) {
      # Extract first domain segment, e.g. "dnbeiendom" from "dnbeiendom.no"
      seg <- tolower(str_match(h, "https?://(?:www\\.)?([^\\.]+)")[, 2])
      if (!is.na(seg) && seg %in% names(BROKER_DOMAINS)) {
        found <- unname(BROKER_DOMAINS[seg])
        break
      }
    }
    # Fallback: clean up first unknown external domain as display name
    if (is.na(found) && length(hrefs) > 0) {
      seg <- str_match(hrefs[1], "https?://(?:www\\.)?([^\\.]+)")[, 2]
      if (!is.na(seg))
        found <- tools::toTitleCase(gsub("[-_]", " ", seg))
    }
    found
  }, error = function(e) NA_character_)

  # ── Floor number (etasje) ─────────────────────────────────────────────────────
  floor_raw <- get_fact(c("Etasje", "Etasjenummer", "Etg"))
  floor <- if (!is.na(floor_raw)) {
    m <- str_match(floor_raw, "(\\d+)")
    if (!is.na(m[1, 2])) suppressWarnings(as.integer(m[1, 2])) else NA_integer_
  } else NA_integer_

  # ── Balcony ──────────────────────────────────────────────────────────────────
  # The fact holds square metres ("8 m²") and is left out when there is none.
  balcony_raw <- get_fact(c("Balkong/Terrasse", "Balkong", "Terrasse"))
  has_balcony <- if (length(html_elements(doc, "dt")) == 0) NA_integer_
                 else as.integer(!is.na(balcony_raw) &&
                                 !grepl("^(nei|0)\\b", tolower(balcony_raw)))

  complete_detail(
    list(title = title, price = price, size_sqm = size_sqm, rooms = rooms,
         address = address, neighborhood = neighborhood,
         property_type = property_type, year_built = year_built,
         description = description, broker = broker,
         floor = floor, has_balcony = has_balcony,
         area = extract_area(doc), bedrooms = bedrooms,
         plot_sqm = plot_sqm, size_internal = size_internal)
  )
}

# ── Main scrape loop ───────────────────────────────────────────────────────────
message("Starter finn.no-henting — ", Sys.time())

new_rows        <- list()
cards           <- list()         # every search card, also for ads we know
seen_ids        <- character(0)   # everything on the search pages = still for sale

collect_search <- function(base_url, max_pages, stop_when_seen) {
  seen_only_pages <- 0L
  for (pg in seq_len(max_pages)) {
    page_df <- scrape_search_page(pg, base_url)
    if (is.null(page_df) || nrow(page_df) == 0) {
      message("  Ingen resultater på side ", pg, " — stopper.")
      # Nothing at all on the first page means finn.no blocked us or changed its
      # HTML. Flag it, but carry on: the steps below work on existing rows.
      if (pg == 1L) {
        scrape_degraded <<- TRUE
        cat("::warning::Ingen annonser pa forste sokeside - finn.no kan ha endret HTML eller blokkert oss.\n")
      }
      return(invisible())
    }

    novel <- page_df[!page_df$finn_id %in% c(existing_ids, seen_ids), ]
    fresh <- setdiff(page_df$finn_id, seen_ids)
    seen_ids <<- c(seen_ids, fresh)
    cards    <<- c(cards, list(page_df[page_df$finn_id %in% fresh, ]))
    message("  Side ", pg, ": ", nrow(page_df), " annonser, ",
            nrow(novel), " nye (ikke i DB ennå)")

    if (nrow(novel) > 0) {
      seen_only_pages <- 0L
      new_rows <<- c(new_rows, list(novel[!duplicated(novel$finn_id), ]))
    } else {
      # finn.no now and then serves a reduced page, so one all-seen page is not
      # proof that we have caught up; two in a row is.
      seen_only_pages <- seen_only_pages + 1L
      if (stop_when_seen && seen_only_pages >= 2L) {
        message("  To sider på rad uten noe nytt — stopper paginering.")
        return(invisible())
      }
    }
    Sys.sleep(PAGE_SLEEP)
  }
}

# Houses first, so they are secured if finn.no cuts us off later in the run.
# Every page is read, also when all ads are known: showing up here is what
# confirms that a house is still for sale.
message("Søk 1: hus ", HOUSE_PRICE_MIN / 1e6, "–", HOUSE_PRICE_NEAR / 1e6, " M NOK")
collect_search(HOUSE_SEARCH_URL, HOUSE_MAX_PAGES, stop_when_seen = FALSE)
message("Søk 2: alle boliger")
collect_search(BASE_SEARCH_URL, MAX_PAGES, stop_when_seen = TRUE)

if (length(new_rows) > 0) {
  search_results <- bind_rows(new_rows)
  message("\nHenter detaljer for ", nrow(search_results), " nye annonser...")

  scraped_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S")

  # Each listing is isolated: one unparseable page, one dropped connection or
  # one rejected insert must not cost us the listings already stored. Too many
  # useless fetches in a row means we are blocked, so we stop early and let the
  # export below save what we got instead of grinding through the rest.
  consecutive_failures <- 0L
  n_saved <- 0L
  n_empty <- 0L
  n_error <- 0L

  for (i in seq_len(nrow(search_results))) {
    row <- search_results[i, ]
    message("  [", i, "/", nrow(search_results), "] finn_id=", row$finn_id)

    status <- tryCatch({
      detail <- scrape_listing_detail(row$finn_id, row$url)

      # The ad itself is the better source; the card fills in what it lacks.
      # That is mostly new-build projects, whose ads have no fact table. (The
      # size on the card is BRA-i, so it only stands in for a missing size.)
      either <- function(a, b) if (is.na(a)) b else a
      final_title    <- either(row$title, detail$title)
      final_price    <- either(detail$price, row$price)
      final_size     <- either(detail$size_sqm, row$size_card)
      final_rooms    <- detail$rooms
      final_type     <- either(detail$property_type, row$property_type)
      final_bedrooms <- either(detail$bedrooms, row$bedrooms)
      final_address  <- if (!is.na(row$address) && nzchar(row$address))
                          row$address else detail$address

      dbExecute(con, "
        INSERT OR IGNORE INTO listings
          (finn_id, title, price, size_sqm, rooms, address,
           neighborhood, property_type, year_built, description,
           broker, url, scraped_at, floor, has_balcony, area,
           bedrooms, plot_sqm, size_internal, details_checked_at)
        VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
        params = list(
          db_val(row$finn_id), db_val(final_title), db_val(final_price),
          db_val(final_size), db_val(final_rooms), db_val(final_address),
          db_val(detail$neighborhood), db_val(final_type),
          db_val(detail$year_built), db_val(detail$description),
          db_val(detail$broker), db_val(row$url), scraped_at,
          db_val(detail$floor), db_val(detail$has_balcony), db_val(detail$area),
          db_val(final_bedrooms), db_val(detail$plot_sqm), db_val(detail$size_internal),
          if (detail_is_empty(detail)) NA_character_ else scraped_at
        )
      )

      # The row is stored either way — a blank one can be completed by the
      # backfill pass later — but a blank detail page still counts as a failed
      # fetch for the purpose of noticing that we are being blocked.
      if (detail_is_empty(detail)) "empty" else "ok"
    }, error = function(e) {
      message("    Hopper over finn_id=", row$finn_id, " — ", conditionMessage(e))
      "error"
    })

    if (identical(status, "ok")) {
      n_saved <- n_saved + 1L
      consecutive_failures <- 0L
    } else {
      if (identical(status, "empty")) n_empty <- n_empty + 1L else n_error <- n_error + 1L
      consecutive_failures <- consecutive_failures + 1L
    }

    Sys.sleep(DETAIL_SLEEP)

    if (consecutive_failures >= MAX_CONSECUTIVE_FAILURES) {
      message("  ", consecutive_failures, " mislykkede henting på rad — finn.no blokkerer oss",
              " trolig. Stopper detaljhentingen og beholder det vi har.")
      cat("::warning::finn.no sluttet a svare etter ", i, " av ", nrow(search_results),
          " annonser - beholder de innsamlede dataene og fortsetter.\n", sep = "")
      scrape_degraded <- TRUE
      break
    }
  }  # end new-listings loop

  message("  Detaljhenting ferdig: ", n_saved, " med data, ", n_empty,
          " tomme, ", n_error, " feilet.")

  # Individual failures are routine — ads get pulled while we are paginating.
  # Only call the run degraded when a real share of it failed.
  n_attempted <- n_saved + n_empty + n_error
  if (n_attempted > 0 && (n_empty + n_error) > n_attempted / 3) scrape_degraded <- TRUE
} else {
  message("Ingen nye annonser funnet.")
}

total <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM listings")$n
message("\nTotalt annonser i DB: ", total)

# ── Complete listings the parser has not read properly yet ────────────────────
# Reads each ad that may still be for sale once more with the current parser, to
# fill in text, bedrooms, plot, balcony and anything else that is missing.
# details_checked_at makes it once per ad: new-build project ads never show a
# price, and used to be re-fetched on every single run because of it.
BACKFILL_BATCH <- as.integer(Sys.getenv("FINN_BACKFILL_BATCH", "300"))

needs_details <- dbGetQuery(con, paste0(
  "SELECT finn_id, url FROM listings
    WHERE details_checked_at IS NULL
      AND COALESCE(status, 'active') = 'active'
    ORDER BY COALESCE(", HOUSE_SQL, ", 0) DESC, scraped_at DESC
    LIMIT ", BACKFILL_BATCH
))

if (nrow(needs_details) > 0) {
  message("\nLeser ", nrow(needs_details), " eksisterende annonser på nytt...")
  mark_checked <- function(ids) for (id in ids)
    dbExecute(con, "UPDATE listings SET details_checked_at = ? WHERE finn_id = ?",
              params = list(format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), id))
  # Empty answers are only marked as done once a later ad has answered, so being
  # blocked does not write off the ads we were asking for at the time.
  empty_run <- character(0)
  n_filled  <- 0L

  for (i in seq_len(nrow(needs_details))) {
    fid <- needs_details$finn_id[i]
    d <- tryCatch(scrape_listing_detail(fid, needs_details$url[i]), error = function(e) empty_detail())
    if (detail_is_empty(d)) {
      empty_run <- c(empty_run, fid)
      if (length(empty_run) >= MAX_CONSECUTIVE_FAILURES) {
        message("  ", length(empty_run), " tomme svar på rad — avbryter.")
        break
      }
    } else {
      tryCatch({
        fields <- names(empty_detail())
        dbExecute(con, paste0(
          "UPDATE listings SET ",
          paste0(fields, " = COALESCE(", fields, ", ?)", collapse = ", "),
          " WHERE finn_id = ?"),
          params = c(unname(d[fields]), list(fid)))
        mark_checked(c(empty_run, fid))
        n_filled <- n_filled + 1L
      }, error = function(e) message("    Kunne ikke oppdatere ", fid, " — ",
                                     conditionMessage(e)))
      empty_run <- character(0)
    }
    Sys.sleep(DETAIL_SLEEP)
  }
  message("  Ferdig: ", n_filled, " annonser oppdatert.")
}

# ── Salgsstatus ───────────────────────────────────────────────────────────────
# The dashboard's best-value table must only offer listings you can actually
# buy. Two sources feed the status column:
#   1. Free: everything that appeared on a search page just now is for sale.
#   2. Paid (one request each): verify listings we have not checked recently.
# 'sold' and 'gone' are terminal — those are never re-checked again, which also
# stops us re-fetching delisted ads on every run forever.
status_now <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S")

if (length(seen_ids) > 0) {
  # Chunked to stay well under SQLite's bound-parameter limit.
  for (chunk in split(seen_ids, ceiling(seq_along(seen_ids) / 400L))) {
    tryCatch(dbExecute(con, paste0(
      "UPDATE listings SET status = 'active', status_checked_at = ? WHERE finn_id IN (",
      paste(rep("?", length(chunk)), collapse = ","), ")"),
      params = c(list(status_now), as.list(chunk))
    ), error = function(e) message("  Kunne ikke markere søketreff som aktive: ",
                                   conditionMessage(e)))
  }
  message("\nMarkerte ", length(seen_ids), " annonser fra søkeresultatene som aktive.")
}

# A changed asking price is worth knowing about when you are buying.
# price_first remembers what the home was first listed for.
update_price <- function(fid, price) {
  if (is.na(price)) return(invisible())
  tryCatch(dbExecute(con, "
    UPDATE listings SET price_first = COALESCE(price_first, price), price = ?
     WHERE finn_id = ? AND price IS NOT NULL AND price <> ?",
    params = list(price, fid, price)),
    error = function(e) message("    Kunne ikke lagre pris for ", fid, " — ",
                                conditionMessage(e)))
}

# The search cards carry price and type for free, for known ads as well.
if (length(cards) > 0) {
  cards <- bind_rows(cards)
  for (i in seq_len(nrow(cards))) {
    k <- cards[i, ]
    update_price(k$finn_id, k$price)
    dbExecute(con, "
      UPDATE listings SET price = COALESCE(price, ?), size_sqm = COALESCE(size_sqm, ?),
             property_type = COALESCE(property_type, ?), bedrooms = COALESCE(bedrooms, ?)
       WHERE finn_id = ?",
      params = list(k$price, k$size_card, k$property_type, k$bedrooms, k$finn_id))
  }
}

# Bounded per run so a CI job stays inside its time budget; raise it with
# FINN_STATUS_BATCH for a one-off local sweep of the whole backlog.
STATUS_BATCH <- suppressWarnings(as.integer(Sys.getenv("FINN_STATUS_BATCH", "500")))
if (is.na(STATUS_BATCH)) STATUS_BATCH <- 500L
STATUS_RECHECK_DAYS <- 12L  # just under the two weeks between runs
# FINN_STATUS_FORCE=1 re-checks everything that is not already sold/gone,
# ignoring the recency rule. For one-off sweeps after the check itself changes
# (e.g. when Inaktiv detection was added and every 'active' needed revisiting).
STATUS_FORCE <- Sys.getenv("FINN_STATUS_FORCE") %in% c("1", "true", "TRUE")

stale_clause <- if (STATUS_FORCE) {
  "1"
} else {
  paste0("status_checked_at IS NULL",
         " OR julianday('now') - julianday(status_checked_at) > ", STATUS_RECHECK_DAYS)
}

needs_status <- dbGetQuery(con, paste0(
  "SELECT finn_id, url FROM listings
    WHERE status IS NULL
       OR (status NOT IN ('sold', 'gone') AND (", stale_clause, "))
       -- a house that was missing from the search just now has probably been sold
       OR (status = 'active' AND ", HOUSE_SQL, " AND status_checked_at < '", status_now, "')
    ORDER BY COALESCE(", HOUSE_SQL, ", 0) DESC, (status IS NOT NULL), status_checked_at
    LIMIT ", STATUS_BATCH
))

# Sold ads are never checked again, so a few per run are read once more for the
# dates in their log, until all have been.
needs_status <- rbind(needs_status, dbGetQuery(con, "
  SELECT finn_id, url FROM listings
   WHERE status = 'sold' AND url NOT LIKE '%/project%'
     AND finn_id NOT IN (SELECT finn_id FROM ad_history)
   ORDER BY scraped_at DESC LIMIT 100"))

if (nrow(needs_status) > 0) {
  message("\nSjekker salgsstatus for ", nrow(needs_status), " annonser...")
  st_counts <- c(active = 0L, sold = 0L, inactive = 0L, gone = 0L, ukjent = 0L)
  consecutive_failures <- 0L
  n_areas <- 0L

  for (i in seq_len(nrow(needs_status))) {
    fid <- needs_status$finn_id[i]
    res <- check_listing_status(fid, needs_status$url[i])
    st  <- res$status

    # The area rides along on the same request, so store it whenever we got one
    # — even when the status itself came back unknown.
    if (!is.na(res$area)) {
      tryCatch({
        dbExecute(con, "UPDATE listings SET area = ? WHERE finn_id = ?",
                  params = list(res$area, fid))
        n_areas <- n_areas + 1L
      }, error = function(e) message("    Kunne ikke lagre område for ", fid,
                                     " — ", conditionMessage(e)))
    }

    if (identical(st, "active")) update_price(fid, res$price)

    if (is.na(st)) {
      # Unknown: leave the stored status alone rather than guessing.
      st_counts[["ukjent"]] <- st_counts[["ukjent"]] + 1L
      consecutive_failures  <- consecutive_failures + 1L
      if (consecutive_failures >= MAX_CONSECUTIVE_FAILURES) {
        message("  ", consecutive_failures, " ubesvarte statussjekker på rad — avbryter",
                " etter ", i, " av ", nrow(needs_status), ".")
        scrape_degraded <- TRUE
        break
      }
      Sys.sleep(DETAIL_SLEEP)
      next
    }

    consecutive_failures <- 0L
    st_counts[[st]] <- st_counts[[st]] + 1L
    tryCatch(dbExecute(con,
      "UPDATE listings SET status = ?, status_checked_at = ? WHERE finn_id = ?",
      params = list(st, status_now, fid)
    ), error = function(e) {
      message("    Kunne ikke lagre status for ", fid, " — ", conditionMessage(e))
    })

    if (i %% 50 == 0) message("  [", i, "/", nrow(needs_status), "] sjekket...")
    Sys.sleep(DETAIL_SLEEP)
  }

  message("  Statussjekk ferdig: ", st_counts[["active"]], " aktive, ",
          st_counts[["sold"]], " solgt, ", st_counts[["inactive"]], " inaktive, ",
          st_counts[["gone"]], " borte, ", st_counts[["ukjent"]], " ukjent.")
  message("  Områder hentet: ", n_areas)
}

# ── Registered sale prices ────────────────────────────────────────────────────
# For houses in the price range and flats of 40–70 m². At most SOLD_BATCH pages per
# run. Houses for sale are looked up once, for what the seller paid. Sold homes
# are looked up from six weeks after the sale and then monthly until it is there.
SOLD_BATCH <- suppressWarnings(as.integer(Sys.getenv("FINN_SOLD_BATCH", "100")))
if (is.na(SOLD_BATCH)) SOLD_BATCH <- 100L

wanted <- dbGetQuery(con, paste0("
  SELECT l.finn_id, l.url, h.asking, l.status
    FROM listings l JOIN ad_history h USING (finn_id) LEFT JOIN sales_checked c USING (finn_id)
   WHERE l.url NOT LIKE '%/project%'
     AND ((l.status = 'active' AND ", HOUSE_SQL, " AND c.finn_id IS NULL)
       OR (l.status = 'sold' AND (", HOUSE_SQL, "
             OR (l.property_type = 'Leilighet' AND l.size_sqm BETWEEN 40 AND 70))
           AND julianday('now') - julianday(h.sold_at) BETWEEN 45 AND ", REGISTERED_WITHIN, "
           AND (c.finn_id IS NULL OR (c.exact = 1 AND julianday('now') - julianday(c.checked_at) > 28))
           AND NOT EXISTS (SELECT 1 FROM registered_sales r
                            WHERE r.finn_id = l.finn_id AND r.registered_on >= h.sold_at)))
   ORDER BY COALESCE(", HOUSE_SQL, ", 0) DESC, l.status, h.sold_at DESC LIMIT ", SOLD_BATCH))

pages <- 0L; failures <- 0L; n_sales <- 0L
for (i in seq_len(nrow(wanted))) {
  fid <- wanted$finn_id[i]
  # Sold ads are not read again, so an asking price we lack takes a page of its own
  need_ad <- wanted$status[i] == "sold" && is.na(wanted$asking[i])
  if (pages + 1L + need_ad > SOLD_BATCH) break
  if (need_ad) { check_listing_status(fid, wanted$url[i]); pages <- pages + 1L; Sys.sleep(DETAIL_SLEEP) }
  found <- tryCatch(read_registered_sales(fetch_html(
    paste0("https://www.finn.no/realestate/ownershiphistory.html?finnkode=", fid))), error = function(e) NULL)
  pages <- pages + 1L
  if (is.null(found)) {
    failures <- failures + 1L
    if (failures >= MAX_CONSECUTIVE_FAILURES) { message("  Salgspriser: ingen svar — avbryter."); break }
  } else {
    failures <- 0L; n_sales <- n_sales + 1L
    save_registered_sales(con, fid, found)
  }
  Sys.sleep(DETAIL_SLEEP)
}
message("Tinglyste salg hentet for ", n_sales, " boliger (", pages, " sider).")

total_active <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM listings WHERE status = 'active'")$n
message("Annonser som fortsatt er til salgs: ", total_active, " av ",
        dbGetQuery(con, "SELECT COUNT(*) AS n FROM listings")$n)

# ── Export CSV snapshot so the Quarto page can render even before classify.R ──
log_prices(con)
n_exported <- export_snapshot(con)

if (scrape_degraded) {
  message("\nStatus: DELVIS — noe av skrapingen mislyktes, men alt vi fikk er lagret.")
  cat("::warning::Skrapingen var delvis - ", n_exported,
      " annonser lagret. Analysen fortsetter med det vi har.\n", sep = "")
} else {
  message("\nStatus: OK — ", n_exported, " annonser lagret.")
}

dbDisconnect(con)
