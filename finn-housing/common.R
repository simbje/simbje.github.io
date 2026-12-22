# =============================================================================
# common.R — shared by scraper.R and classify.R
# Schema + migrations, the CSV contract the dashboard reads, retry helper.
# =============================================================================

.args <- commandArgs(trailingOnly = FALSE)
.file <- sub("--file=", "", .args[grep("^--file=", .args)])
HOUSING_DIR <- if (length(.file) > 0) dirname(normalizePath(.file[1])) else normalizePath(getwd())

DB_PATH  <- file.path(HOUSING_DIR, "data", "finn_housing.db")
CSV_PATH <- file.path(HOUSING_DIR, "data", "listings_export.csv")

# ── The house search: rekkehus / enebolig / tomannsbolig, 7.5–12 M NOK ────────
# index.qmd has the same limits for its house section; change both together.
HOUSE_TYPES     <- c("Enebolig", "Rekkehus", "Tomannsbolig")
HOUSE_PRICE_MIN <- 7500000L
HOUSE_PRICE_MAX <- 12000000L
HOUSE_SQL <- paste0(
  "(property_type IN ('", paste(HOUSE_TYPES, collapse = "','"), "')",
  " AND price BETWEEN ", HOUSE_PRICE_MIN, " AND ", HOUSE_PRICE_MAX, ")"
)

EXPORT_COLS <- c(
  "finn_id", "title", "price", "size_sqm", "rooms", "address", "neighborhood",
  "property_type", "year_built", "broker", "url", "scraped_at", "lat", "lon",
  "category", "category_confidence", "category_reasoning", "classified_at",
  "standard", "standard_confidence", "standard_reasoning", "standard_classified_at",
  "floor", "has_balcony", "status", "status_checked_at", "area",
  "bedrooms", "plot_sqm", "size_internal", "price_first"
)

# Force a value into something SQLite can bind: exactly length 1, never NULL.
db_val <- function(x) if (length(x) != 1L) NA else x

with_retry <- function(fn, max_attempts = 3L, base_wait = 2) {
  last_error <- NULL
  for (attempt in seq_len(max_attempts)) {
    result <- tryCatch(
      list(value = fn(), error = NULL),
      error = function(e) list(value = NULL, error = e)
    )
    if (is.null(result$error)) return(result$value)
    last_error <- result$error
    if (attempt < max_attempts) {
      wait <- base_wait * 2^(attempt - 1L)
      message("  Forsøk ", attempt, " mislyktes: ", conditionMessage(last_error),
              " — prøver igjen om ", wait, "s...")
      Sys.sleep(wait)
    }
  }
  stop(last_error)
}

# TRUE for text that is not an ad description at all. finn.no's photo counter
# ("1/30") and loan teaser ("Pris på lån: ...") used to be stored as such.
is_junk_description <- function(x) {
  is.na(x) | nchar(trimws(x)) < 60 | grepl("^\\s*\\d+\\s*/\\s*\\d+\\s*$", x)
}

# ── Schema + migrations ───────────────────────────────────────────────────────
migrate_db <- function(con) {
  dbExecute(con, "CREATE TABLE IF NOT EXISTS listings (finn_id TEXT PRIMARY KEY)")
  columns <- c(
    title = "TEXT", price = "INTEGER", size_sqm = "REAL", rooms = "INTEGER",
    address = "TEXT", neighborhood = "TEXT", property_type = "TEXT",
    year_built = "INTEGER", description = "TEXT", url = "TEXT", scraped_at = "TEXT",
    lat = "REAL", lon = "REAL",
    category = "TEXT", category_confidence = "TEXT", category_reasoning = "TEXT",
    classified_at = "TEXT", broker = "TEXT",
    standard = "TEXT", standard_confidence = "TEXT", standard_reasoning = "TEXT",
    standard_classified_at = "TEXT",
    floor = "INTEGER", has_balcony = "INTEGER",
    # active = for sale, sold = Solgt badge, inactive = unpublished,
    # gone = removed (404), NULL = never checked
    status = "TEXT", status_checked_at = "TEXT",
    # finn.no breadcrumb area, e.g. "Røa" or "Grünerløkka - Sofienberg"
    area = "TEXT",
    bedrooms = "INTEGER", plot_sqm = "REAL",
    # BRA-i. size_sqm is total BRA for (nearly) every stored row, so it stays
    # that way: mixing the two would skew every price/m² comparison.
    size_internal = "REAL",
    price_first = "INTEGER",        # asking price before the first change
    described = "INTEGER",          # 1 = the AI labels were made from real ad text
    details_checked_at = "TEXT",
    geocode_attempts = "INTEGER"
  )
  have <- dbListFields(con, "listings")
  for (nm in setdiff(names(columns), have))
    dbExecute(con, paste("ALTER TABLE listings ADD COLUMN", nm, columns[[nm]]))

  # Listings sent to the Message Batches API whose labels are not collected yet
  dbExecute(con, "CREATE TABLE IF NOT EXISTS ai_pending (
    batch_id TEXT, custom_id TEXT, pos INTEGER, finn_id TEXT,
    described INTEGER, submitted_at TEXT)")

  # One-time data repair, guarded by user_version so it never runs twice.
  if (dbGetQuery(con, "PRAGMA user_version")[[1]] < 1) {
    rows <- dbGetQuery(con, "SELECT finn_id, description FROM listings WHERE description IS NOT NULL")
    junk <- rows$finn_id[is_junk_description(rows$description)]
    dbWithTransaction(con, {
      if (length(junk) > 0)
        dbExecute(con, "UPDATE listings SET description = NULL WHERE finn_id = ?",
                  params = list(junk))
      # The old parser looked for "ja" in a field that holds square metres, so
      # it stored 0 for every listing, balcony or not.
      dbExecute(con, "UPDATE listings SET has_balcony = NULL")
      # New-build ads were looked up at the wrong URL, got a 404 and were filed as
      # gone. NULL puts them back in the queue for a proper check.
      dbExecute(con, "UPDATE listings SET status = NULL
                       WHERE status = 'gone' AND url LIKE '%/realestate/project%'")
      dbExecute(con, "PRAGMA user_version = 1")
    })
    message("Databasereparasjon: fjernet ", length(junk),
            " falske beskrivelser og nullstilte balkongfeltet.")
  }
  invisible(NULL)
}

export_snapshot <- function(con) {
  snap <- dbGetQuery(con, paste0("SELECT ", paste(EXPORT_COLS, collapse = ", "),
                                 " FROM listings ORDER BY scraped_at DESC, finn_id"))
  write.csv(snap, CSV_PATH, row.names = FALSE, fileEncoding = "UTF-8")
  message("CSV skrevet: ", nrow(snap), " annonser, ",
          sum(!is.na(snap$category)), " klassifisert.")
  invisible(nrow(snap))
}
