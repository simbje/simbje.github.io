#!/usr/bin/env Rscript
# =============================================================================
# classify.R
# Labels new listings with a category and an interior standard (one Claude call
# per 20 listings, both labels at once), geocodes addresses, exports the CSV.
# Run by GitHub Actions after scraper.R, or manually:
#   Rscript finn-housing/classify.R
#
# What keeps this cheap:
#   * one call returns both labels (there used to be two passes over the data)
#   * Haiku 5.5, thinking off, one short reason instead of two long ones
#   * new-build project ads are labelled by rule; parking and ads that are
#     already sold or removed are never sent
# =============================================================================

library(httr2)
library(jsonlite)
library(DBI)
library(RSQLite)
library(stringr)

local({
  f <- sub("--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  source(file.path(if (length(f)) dirname(normalizePath(f[1])) else getwd(), "common.R"),
         local = globalenv())
})

MODEL       <- Sys.getenv("FINN_MODEL", "claude-haiku-5-5")
API_BATCH   <- 20L
DESC_CHARS  <- 700L
# USD per million tokens for MODEL; only used for the cost line in the log.
PRICE_IN <- 0.10; PRICE_OUT <- 0.50
MAX_CONSECUTIVE_BATCH_FAILURES <- 5L

ANTHROPIC_API_KEY <- Sys.getenv("ANTHROPIC_API_KEY")
HAVE_API_KEY <- nzchar(ANTHROPIC_API_KEY)

VALID_CATS <- c("Luxury", "Family home", "Starter / budget", "Investment",
                "Student / young professional", "New development",
                "Renovation", "Central urban", "Suburban",
                "Waterfront / premium location")
VALID_STANDARDS <- c("Luxury finish", "High standard", "Good standard",
                     "Average / dated", "Renovation project")

SYSTEM_PROMPT <- '
You are a Norwegian real estate expert labelling Oslo housing listings. Give each listing one category and one interior standard.

CATEGORY - pick the most distinctive one that fits:
- Luxury: high-end property with premium finishes, or a prestigious address (Frogner, Aker Brygge, Tjuvholmen). Usually over 10M NOK for a flat. A high price alone does not make an ordinary family house Luxury.
- Family home: 3+ rooms and suited to families, often a house or a large flat with outdoor space or garage.
- Starter / budget: small or affordable, under 3.5M NOK, 1-2 rooms.
- Investment: strong rental potential, separate rental unit, or multi-unit setup.
- Student / young professional: 1-2 rooms, central, good public transport, 2-5M NOK.
- New development: built 2018 or later, or sold as nybygg / prosjekt.
- Renovation: explicitly needs work ("oppussingsobjekt", "moderniseringsbehov", "selges som den er").
- Central urban: mid-range flat in a central district (St. Hanshaugen, Grünerløkka, Majorstuen, Bislett, Sentrum).
- Suburban: ordinary home in an outer district (Nordstrand, Østensjø, Røa, Holmlia, Bøler, Groruddalen, Ullern, Vestre Aker) that no other category describes better.
- Waterfront / premium location: on or near water, or an exceptional natural setting or view.
New development and Renovation win over location categories when the evidence is clear. Luxury and Waterfront win over Central urban and Suburban.

STANDARD - judge from the text first, then year built:
- Luxury finish: premium materials throughout, designer kitchen, described as eksklusiv or luksus.
- High standard: fully renovated in about the last 10 years ("nyrenovert", "totalrenovert"), or built after 2015.
- Good standard: well maintained and functional, no immediate renovation needed.
- Average / dated: liveable, but older kitchen, bathroom or surfaces. Typical for pre-1975 homes with no mention of renovation.
- Renovation project: the text clearly says it needs significant work. Never from age alone.

confidence is "low" when the listing has no description and the title says little.
reason is at most 12 words, in Norwegian, naming the deciding facts.
Return one result per listing, with id equal to the listing number.
'

RESULT_SCHEMA <- list(
  type = "object",
  properties = list(results = list(
    type = "array",
    items = list(
      type = "object",
      properties = list(
        id         = list(type = "integer"),
        category   = list(type = "string", enum = as.list(VALID_CATS)),
        standard   = list(type = "string", enum = as.list(VALID_STANDARDS)),
        confidence = list(type = "string", enum = list("high", "medium", "low")),
        reason     = list(type = "string")
      ),
      required = list("id", "category", "standard", "confidence", "reason"),
      additionalProperties = FALSE
    )
  )),
  required = list("results"),
  additionalProperties = FALSE
)

usage_in <- 0; usage_out <- 0

build_request <- function(listing_text, n) {
  list(
    model         = MODEL,
    max_tokens    = 150L * n + 500L,
    thinking      = list(type = "disabled"),
    system        = trimws(SYSTEM_PROMPT),
    output_config = list(
      effort = "low",
      format = list(type = "json_schema", schema = RESULT_SCHEMA)
    ),
    messages = list(list(role = "user", content = listing_text))
  )
}

# Returns the list of result objects. Any error is the caller's to handle: the
# rows simply stay unlabelled and are picked up again on the next run.
call_claude <- function(listing_text, n) {
  body <- with_retry(function() {
    request("https://api.anthropic.com/v1/messages") |>
      req_headers(
        "x-api-key"         = ANTHROPIC_API_KEY,
        "anthropic-version" = "2023-06-01",
        .redact = "x-api-key"
      ) |>
      req_body_json(build_request(listing_text, n)) |>
      req_timeout(120) |>
      req_error(body = function(resp)
        tryCatch(resp_body_json(resp)$error$message, error = function(e) NULL)) |>
      req_perform() |>
      resp_body_json()
  }, base_wait = 3)

  usage_in  <<- usage_in  + body$usage$input_tokens
  usage_out <<- usage_out + body$usage$output_tokens
  parse_response(body)
}

parse_response <- function(body) {
  if (!identical(body$stop_reason, "end_turn"))
    stop("ubrukelig svar, stop_reason = ", body$stop_reason)
  txt <- Filter(function(b) identical(b$type, "text"), body$content)
  fromJSON(txt[[length(txt)]]$text, simplifyVector = FALSE)$results
}

listing_prompt <- function(row, id) {
  fact <- function(label, value, suffix = "")
    if (is.na(value) || !nzchar(as.character(value))) NULL else paste0(label, ": ", value, suffix)
  num <- function(x) format(x, big.mark = " ", scientific = FALSE, trim = TRUE)
  has_psqm <- !is.na(row$price) && !is.na(row$size_sqm) && row$size_sqm > 0
  paste(c(
    paste0("### Listing ", id),
    fact("Title", row$title),
    if (!is.na(row$price)) paste0("Price: ", num(row$price), " NOK"),
    if (has_psqm) paste0("Price/m²: ", num(round(row$price / row$size_sqm)), " NOK"),
    fact("Size", row$size_sqm, " m²"),
    fact("Rooms", row$rooms),
    fact("Address", row$address),
    fact("Area", row$area),
    fact("Type", row$property_type),
    fact("Year built", row$year_built),
    fact("Description", str_trunc(str_squish(row$description), DESC_CHARS))
  ), collapse = "\n")
}

save_label <- function(finn_id, category, standard, confidence, reason, described) {
  now <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S")
  dbExecute(con, "
    UPDATE listings
       SET category = ?, category_confidence = ?, category_reasoning = ?, classified_at = ?,
           standard = ?, standard_confidence = ?, standard_reasoning = NULL,
           standard_classified_at = ?, described = ?
     WHERE finn_id = ?",
    params = list(category, confidence, reason, now,
                  standard, confidence, now, as.integer(described), finn_id))
}

# ── Connect ───────────────────────────────────────────────────────────────────
if (!file.exists(DB_PATH)) {
  cat("::warning::Ingen database funnet - scraper.R har ikke produsert data enna.\n")
  quit(save = "no", status = 0)
}
con <- dbConnect(SQLite(), DB_PATH)
migrate_db(con)

# Whatever is already in the DB must reach the dashboard even if a later step
# blows up.
options(error = function() {
  cat("::warning::Klassifiseringen stoppet uventet - lagrer det vi har og fortsetter.\n")
  try(export_snapshot(con), silent = TRUE)
  try(dbDisconnect(con), silent = TRUE)
  quit(save = "no", status = 0)
})

# ── 1. Labels that need no AI ─────────────────────────────────────────────────
# /project/ and /projectsingle/ ads are new builds by definition.
n_rule <- dbExecute(con, "
  UPDATE listings
     SET category = 'New development', category_confidence = 'high',
         category_reasoning = 'Nybyggprosjekt på finn.no',
         standard = COALESCE(standard, 'High standard'),
         standard_confidence = COALESCE(standard_confidence, 'medium'),
         classified_at = strftime('%Y-%m-%dT%H:%M:%S', 'now'),
         standard_classified_at = COALESCE(standard_classified_at,
                                           strftime('%Y-%m-%dT%H:%M:%S', 'now'))
   WHERE category IS NULL AND url LIKE '%/realestate/project%'")
message("Klassifisert med regel (nybyggprosjekt): ", n_rule)

# ── 2. Everything else that is for sale and lacks a label ─────────────────────
# The last condition gives a listing one second look when we have obtained its
# real ad text after it was first labelled from the title alone.
todo <- dbGetQuery(con, "
  SELECT finn_id, title, price, size_sqm, rooms, address, area,
         property_type, year_built, description
    FROM listings
   WHERE COALESCE(property_type, '') <> 'Garasje/Parkering'
     AND url NOT LIKE '%/realestate/project%'
     AND COALESCE(status, 'active') = 'active'
     AND (category IS NULL OR standard IS NULL
          OR (description IS NOT NULL AND COALESCE(described, 0) = 0))
   ORDER BY scraped_at DESC")
message("Annonser å klassifisere med AI: ", nrow(todo))

if (!HAVE_API_KEY) {
  cat("::warning::ANTHROPIC_API_KEY mangler - hopper over klassifisering, men eksporterer dataene.\n")
} else if (nrow(todo) > 0) {
  failures <- 0L
  for (idx in split(seq_len(nrow(todo)), ceiling(seq_len(nrow(todo)) / API_BATCH))) {
    batch <- todo[idx, ]
    message("  Batch [", min(idx), "–", max(idx), " / ", nrow(todo), "]")
    text <- paste(vapply(seq_len(nrow(batch)),
                         function(i) listing_prompt(batch[i, ], i), character(1)),
                  collapse = "\n\n")

    results <- tryCatch(call_claude(text, nrow(batch)), error = function(e) {
      message("    Batch mislyktes: ", conditionMessage(e)); NULL
    })
    if (is.null(results)) {
      failures <- failures + 1L
      if (failures >= MAX_CONSECUTIVE_BATCH_FAILURES) {
        cat("::warning::Claude-API-en svarte ikke - klassifiseringen ble avbrutt, resten fortsetter.\n")
        break
      }
      next
    }
    failures <- 0L

    # Matched on id, not position: a skipped listing must not shift the labels
    # of every listing after it.
    for (item in results) {
      i <- item$id
      if (length(i) != 1L || !i %in% seq_len(nrow(batch)) ||
          !isTRUE(item$category %in% VALID_CATS) ||
          !isTRUE(item$standard %in% VALID_STANDARDS)) next
      tryCatch(
        save_label(batch$finn_id[i], item$category, item$standard,
                   db_val(item$confidence), db_val(item$reason),
                   !is.na(batch$description[i])),
        error = function(e) message("    Kunne ikke lagre ", batch$finn_id[i], " — ",
                                    conditionMessage(e)))
    }
  }
  message(sprintf("Tokenbruk (%s): %.0f inn, %.0f ut — ca. $%.3f",
                  MODEL, usage_in, usage_out,
                  (usage_in * PRICE_IN + usage_out * PRICE_OUT) / 1e6))
}

# ── 3. Coordinates ────────────────────────────────────────────────────────────
# Kartverket's address register is free, needs no key and is authoritative for
# Norwegian addresses. Up to three tries per listing, so an address that can
# never be found no longer blocks the ones behind it in the queue.
GEOCODE_BATCH <- as.integer(Sys.getenv("FINN_GEOCODE_BATCH", "500"))

# "Oscars gate 37A (H0202, A7), Oslo" → "Oscars gate 37A"
clean_address <- function(x) {
  # The street name directly before the last house number; ads for projects put
  # free text in front of it, separated by a dash.
  part <- str_split(str_remove(x, ",?\\s*Oslo\\s*$"), "\\s+[-–|]\\s+")[[1]]
  part <- str_remove(part, "^\\s*(.*\\bi|Visningssenter)\\s+(?=\\p{Lu})")
  hit  <- str_match(part, "^\\s*(\\p{Lu}[\\p{L}.'’ -]*?\\s\\d+(?:\\s?[A-Za-z]\\b)?)")[, 2]
  hit  <- hit[!is.na(hit) &
              !str_detect(hit, "^(Salgstrinn|Leilighet|Leil|Andel|Hus|Trinn|Bygg|Kr|Anr|Snr)\\b")]
  if (length(hit) == 0) NA_character_ else str_squish(hit[length(hit)])
}

# Returns c(lat, lon), or NULL when the address is unknown.
# A network failure is an error, so it is not counted as a failed attempt.
geocode <- function(address) {
  hits <- request("https://ws.geonorge.no/adresser/v1/sok") |>
    req_url_query(sok = address, kommunenummer = "0301", treffPerSide = 1) |>
    req_timeout(15) |>
    req_perform() |>
    resp_body_json()
  if (length(hits$adresser) == 0) return(NULL)
  p <- hits$adresser[[1]]$representasjonspunkt
  c(p$lat, p$lon)
}

queue <- dbGetQuery(con, paste0("
  SELECT finn_id, address FROM listings
   WHERE lat IS NULL AND address IS NOT NULL AND COALESCE(geocode_attempts, 0) < 3
   ORDER BY ", HOUSE_SQL, " DESC, COALESCE(status, '') = 'active' DESC, scraped_at DESC
   LIMIT ", GEOCODE_BATCH))

if (nrow(queue) > 0) {
  message("Geokoder ", nrow(queue), " adresser via Kartverket...")
  found <- 0L; net_errors <- 0L
  for (i in seq_len(nrow(queue))) {
    addr <- clean_address(queue$address[i])
    pos <- if (is.na(addr)) NULL else tryCatch(geocode(addr), error = function(e) e)
    if (inherits(pos, "error")) {
      net_errors <- net_errors + 1L
      if (net_errors >= 5L) {
        cat("::warning::Kartverket svarte ikke - geokodingen ble avbrutt.\n")
        message("  Siste feil: ", conditionMessage(pos))
        break
      }
      next
    }
    net_errors <- 0L
    if (is.null(pos)) pos <- c(NA_real_, NA_real_) else found <- found + 1L
    dbExecute(con, "UPDATE listings SET lat = ?, lon = ?,
                      geocode_attempts = COALESCE(geocode_attempts, 0) + 1
                     WHERE finn_id = ?",
              params = list(pos[1], pos[2], queue$finn_id[i]))
    Sys.sleep(0.1)
  }
  message("  Fant koordinater for ", found, " av ", nrow(queue), ".")
}

export_snapshot(con)
dbDisconnect(con)
