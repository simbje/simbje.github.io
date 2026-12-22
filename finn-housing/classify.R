#!/usr/bin/env Rscript
# =============================================================================
# classify.R
# Labels new listings with a category and an interior standard (both at once, 20
# listings per request), geocodes addresses, exports the CSV.
# Run by GitHub Actions after scraper.R, or manually:
#   Rscript finn-housing/classify.R
#
# What keeps this cheap:
#   * requests go through the Message Batches API, at half the normal token price.
#     Most batches finish within an hour. One that does not is remembered in the
#     ai_pending table and collected by the next run, never paid for twice.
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
LISTINGS_PER_REQUEST <- 20L
DESC_CHARS  <- 700L
# USD per million tokens for MODEL at the batch rate (half the normal price);
# only used for the cost line in the log.
PRICE_IN <- 0.05; PRICE_OUT <- 0.25
# How long to wait for a batch before leaving it to the next run.
BATCH_WAIT_MIN  <- as.numeric(Sys.getenv("FINN_BATCH_WAIT_MIN", "120"))
BATCH_POLL_SECS <- as.numeric(Sys.getenv("FINN_BATCH_POLL_SECS", "30"))
API_URL <- Sys.getenv("ANTHROPIC_BASE_URL", "https://api.anthropic.com")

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

batches_api <- function(...) {
  request(API_URL) |>
    req_url_path_append("v1", "messages", "batches", ...) |>
    req_headers(
      "x-api-key"         = ANTHROPIC_API_KEY,
      "anthropic-version" = "2023-06-01",
      .redact = "x-api-key"
    ) |>
    req_timeout(120) |>
    # Only answers that mean "not accepted, try later". A timeout is not retried:
    # the batch may have been created, and a second one would be paid for too.
    req_retry(max_tries = 4, is_transient = function(resp)
      resp_status(resp) %in% c(429, 503, 529)) |>
    req_error(body = function(resp)
      tryCatch(resp_body_json(resp)$error$message, error = function(e) NULL))
}

# Sends all rows as one batch and records which listing is where in it.
submit_batch <- function(todo) {
  groups <- split(seq_len(nrow(todo)), ceiling(seq_len(nrow(todo)) / LISTINGS_PER_REQUEST))
  ids <- paste0("r", seq_along(groups))
  requests <- lapply(seq_along(groups), function(g) {
    rows <- todo[groups[[g]], ]
    text <- paste(vapply(seq_len(nrow(rows)),
                         function(i) listing_prompt(rows[i, ], i), character(1)),
                  collapse = "\n\n")
    list(custom_id = ids[g], params = build_request(text, nrow(rows)))
  })
  batch <- batches_api() |>
    req_body_json(list(requests = requests)) |>
    req_perform() |>
    resp_body_json()
  dbAppendTable(con, "ai_pending", data.frame(
    batch_id     = batch$id,
    custom_id    = rep(ids, lengths(groups)),
    pos          = unlist(lapply(groups, seq_along), use.names = FALSE),
    finn_id      = todo$finn_id,
    described    = as.integer(!is.na(todo$description)),
    submitted_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S")
  ))
  message("Sendte ", nrow(todo), " annonser i ", length(requests),
          " forespørsler (batch ", batch$id, ").")
}

# Saves the labels of every finished batch. Listings that got no usable answer
# simply stay unlabelled and are sent again by the next run.
collect_batches <- function() {
  for (id in dbGetQuery(con, "SELECT DISTINCT batch_id FROM ai_pending")$batch_id) {
    tryCatch(collect_batch(id),
      # Unknown to the API, or older than the 29 days results are kept
      httr2_http_404 = function(e) {
        message("  Batch ", id, " finnes ikke lenger - annonsene sendes på nytt.")
        forget_batch(id)
      },
      error = function(e) message("  Kunne ikke hente batch ", id, ": ", conditionMessage(e)))
  }
}

forget_batch <- function(id)
  dbExecute(con, "DELETE FROM ai_pending WHERE batch_id = ?", params = list(id))

pending_batches <- function()
  dbGetQuery(con, "SELECT COUNT(DISTINCT batch_id) FROM ai_pending")[[1]]

collect_batch <- function(id) {
  status <- batches_api(id) |> req_perform() |> resp_body_json()
  if (!identical(status$processing_status, "ended")) return(invisible())

  # One JSON object per line, in any order
  lines <- batches_api(id, "results") |> req_perform() |> resp_body_string("UTF-8")
  lines <- Filter(nzchar, strsplit(lines, "\n", fixed = TRUE)[[1]])
  sent  <- dbGetQuery(con, "SELECT * FROM ai_pending WHERE batch_id = ?", params = list(id))
  saved <- 0L

  for (line in lines) {
    tryCatch({
      res <- fromJSON(line, simplifyVector = FALSE)
      if (!identical(res$result$type, "succeeded"))
        stop(res$result$type, " ", res$result$error$error$message)
      body <- res$result$message
      usage_in  <<- usage_in  + body$usage$input_tokens
      usage_out <<- usage_out + body$usage$output_tokens
      # Matched on id, not position: a skipped listing must not shift the labels
      # of every listing after it.
      for (item in parse_response(body)) {
        row <- sent[sent$custom_id == res$custom_id & sent$pos %in% item$id, ]
        if (nrow(row) != 1L ||
            !isTRUE(item$category %in% VALID_CATS) ||
            !isTRUE(item$standard %in% VALID_STANDARDS)) next
        save_label(row$finn_id, item$category, item$standard,
                   db_val(item$confidence), db_val(item$reason), row$described)
        saved <- saved + 1L
      }
    }, error = function(e) message("  Forespørsel mislyktes: ", conditionMessage(e)))
  }
  forget_batch(id)
  message("Batch ", id, ": ", saved, " av ", nrow(sent), " annonser klassifisert.")
  if (saved == 0L)
    cat("::warning::AI-klassifiseringen ga ingen brukbare svar - se loggen over.\n")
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
if (HAVE_API_KEY) collect_batches()   # left over from an earlier run

# The condition on description gives a listing one second look when we have
# obtained its real ad text after it was first labelled from the title alone.
todo <- dbGetQuery(con, "
  SELECT finn_id, title, price, size_sqm, rooms, address, area,
         property_type, year_built, description
    FROM listings
   WHERE COALESCE(property_type, '') <> 'Garasje/Parkering'
     AND url NOT LIKE '%/realestate/project%'
     AND COALESCE(status, 'active') = 'active'
     AND (category IS NULL OR standard IS NULL
          OR (description IS NOT NULL AND COALESCE(described, 0) = 0))
     AND finn_id NOT IN (SELECT finn_id FROM ai_pending)
   ORDER BY scraped_at DESC")
message("Annonser å klassifisere med AI: ", nrow(todo))

if (!HAVE_API_KEY) {
  cat("::warning::ANTHROPIC_API_KEY mangler - hopper over klassifisering, men eksporterer dataene.\n")
} else if (nrow(todo) > 0) {
  tryCatch(submit_batch(todo), error = function(e) {
    cat("::warning::Claude-API-en tok ikke imot annonsene - de sendes ved neste kjøring.\n")
    message("  ", conditionMessage(e))
  })
}
wait_until <- Sys.time() + BATCH_WAIT_MIN * 60

# ── 3. Coordinates (while the batch is being processed) ────────────────────────────────────────────────────────────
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

# ── 4. Collect the labels ─────────────────────────────────────────────────────
if (HAVE_API_KEY && pending_batches() > 0) {
  message("Venter på AI-svarene (inntil ", BATCH_WAIT_MIN, " minutter)...")
  repeat {
    collect_batches()
    if (pending_batches() == 0 || Sys.time() >= wait_until) break
    Sys.sleep(BATCH_POLL_SECS)
  }
  if (pending_batches() > 0)
    cat("::warning::AI-svarene er ikke klare ennå - de hentes ved neste kjøring.\n")
}
if (usage_in > 0)
  message(sprintf("Tokenbruk (%s): %.0f inn, %.0f ut — ca. $%.3f",
                  MODEL, usage_in, usage_out,
                  (usage_in * PRICE_IN + usage_out * PRICE_OUT) / 1e6))

export_snapshot(con)
dbDisconnect(con)
