# =============================================================================
# ad_history.R — how long a home has been for sale, and what happened meanwhile
#
# Every finn.no ad page carries its own log: when it was published, every time
# it was taken down (PAUSE) and put back (PLAY), and when it was marked as sold.
# It also carries the land-registry numbers, which identify the home itself. That
# is what links a new ad, perhaps with another broker, to the old one.
# Sourced by scraper.R; costs no extra page loads.
# =============================================================================

create_history_tables <- function(con) {
  dbExecute(con, "CREATE TABLE IF NOT EXISTS ad_history (
    finn_id TEXT PRIMARY KEY,
    unit_key TEXT,        -- identifies the home; NULL when the ad does not say which flat
    published_at TEXT,    -- first time the ad was live
    sold_at TEXT,         -- NULL unless marked as sold
    off_since TEXT,       -- NULL while live
    periods TEXT,         -- JSON [[from, to], ...] of the days it was live
    checked_at TEXT)")
  # Asking price without fees and shared debt: what a sale price compares with
  for (nm in setdiff(c("asking", "debt"), dbListFields(con, "ad_history")))
    dbExecute(con, paste("ALTER TABLE ad_history ADD COLUMN", nm, "INTEGER"))
  # One row each time an asking price differs from the one before
  dbExecute(con, "CREATE TABLE IF NOT EXISTS price_log (
    finn_id TEXT, seen_at TEXT, price INTEGER, PRIMARY KEY (finn_id, seen_at))")
}

# The page data is a flat array in which objects point at other entries by
# number: {"_12": 40} means "the key is entry 12, the value is entry 40".
decode_page_data <- function(doc) {
  js  <- rvest::html_text(rvest::html_elements(doc, "script"))
  js  <- js[grepl("streamController.enqueue(", js, fixed = TRUE) & grepl("broadcasted", js, fixed = TRUE)]
  if (length(js) == 0) return(NULL)
  arg <- sub("(?s)^.*?streamController\\.enqueue\\((\".*\")\\).*$", "\\1", js[1], perl = TRUE)
  txt <- jsonlite::fromJSON(paste0("[", arg, "]"))[1]
  jsonlite::fromJSON(strsplit(txt, "\n", fixed = TRUE)[[1]][1], simplifyVector = FALSE)
}

page_value <- function(a, i, depth = 0L) {
  if (i < 0 || depth > 6L) return(NULL)
  v <- a[[i + 1L]]
  if (!is.list(v)) return(v)
  if (!is.null(names(v))) {
    out <- lapply(v, function(x) page_value(a, x, depth + 1L))
    names(out) <- vapply(names(v), function(k) as.character(a[[as.integer(substring(k, 2)) + 1L]]), "")
    return(out)
  }
  lapply(v, function(x) if (is.numeric(x)) page_value(a, x, depth + 1L) else x)
}

# First object on the page that has all the given keys
page_object <- function(a, keys) {
  pos <- vapply(keys, function(k) {
    i <- which(vapply(a, identical, logical(1), k))
    if (length(i)) paste0("_", i[1] - 1L) else NA_character_
  }, "")
  if (anyNA(pos)) return(NULL)
  for (i in seq_along(a))
    if (is.list(a[[i]]) && all(pos %in% names(a[[i]]))) return(page_value(a, i - 1L))
  NULL
}

# Turns the PLAY/PAUSE log into periods. Brokers often take an ad down for a
# few minutes to edit it, so gaps under MIN_GAP_DAYS do not count.
MIN_GAP_DAYS <- 7
live_periods <- function(mode, day) {
  o <- order(day); mode <- mode[o]; day <- day[o]
  from <- character(0); to <- character(0); live <- FALSE
  for (i in seq_along(mode)) {
    if (mode[i] == "PLAY" && !live) {
      gap <- if (length(to)) as.numeric(as.Date(substr(day[i], 1, 10)) - as.Date(substr(to[length(to)], 1, 10))) else Inf
      if (gap < MIN_GAP_DAYS) to[length(to)] <- NA else { from <- c(from, day[i]); to <- c(to, NA) }
      live <- TRUE
    } else if (mode[i] == "PAUSE" && live) {
      to[length(to)] <- day[i]; live <- FALSE
    }
  }
  current_attempt(data.frame(from = substr(from, 1, 10), to = substr(to, 1, 10)))
}

# More than a year off the market is a new attempt to sell, not a slow sale
MAX_BREAK_DAYS <- 365
current_attempt <- function(p) {
  if (nrow(p) < 2) return(p)
  gap <- as.numeric(as.Date(p$from[-1]) - as.Date(p$to[-nrow(p)]))
  p[max(1L, which(gap > MAX_BREAK_DAYS) + 1L):nrow(p), , drop = FALSE]
}

# NULL when the page has no such data
read_ad_history <- function(doc) {
  a <- decode_page_data(doc)
  if (is.null(a)) return(NULL)
  meta <- page_object(a, c("history", "disposed", "mode"))
  if (is.null(meta) || length(meta$history) == 0) return(NULL)
  p <- live_periods(vapply(meta$history, function(h) h$mode, ""),
                    vapply(meta$history, function(h) h$broadcasted, ""))
  if (nrow(p) == 0) return(NULL)
  sold <- isTRUE(meta$disposed$value)
  last <- p$to[nrow(p)]
  sold_at <- if (sold) min(c(substr(meta$disposed$occurred, 1, 10), last), na.rm = TRUE) else NA_character_

  cad <- page_object(a, c("landNumber", "titleNumber"))
  num <- function(k) if (is.null(cad[[k]])) "" else as.character(cad[[k]])
  # In a block, plot numbers alone are shared by every flat: without a section
  # or share number we cannot know which one it is. Houses are told apart by
  # the caller, on size.
  unit <- if (is.null(cad)) NA_character_ else
    paste(num("landNumber"), num("titleNumber"), num("leaseholdNumber"),
          num("sectionNumber"), num("partOwnershipNumber"), sep = "/")

  price  <- page_object(a, c("suggestion", "total", "currency"))
  amount <- function(x) if (is.numeric(x) && length(x) == 1) as.integer(x) else NA_integer_

  list(asking = amount(price$suggestion),
       debt = if (is.null(price)) NA_integer_ else max(0L, amount(price$collectiveDebt), na.rm = TRUE),
       unit_key = unit, published_at = p$from[1], sold_at = sold_at,
       off_since = last,
       periods = as.character(jsonlite::toJSON(as.matrix(p), na = "null")))
}

# Never lets a change in finn.no's page format stop the scraper
remember_history <- function(con, finn_id, doc) {
  tryCatch({
    h <- read_ad_history(doc)
    # A row even when there was nothing to read, so it is not asked for forever
    if (is.null(h)) h <- list(asking = NA, debt = NA, unit_key = NA, published_at = NA, sold_at = NA, off_since = NA, periods = NA)
    dbExecute(con, "INSERT INTO ad_history
        (finn_id, unit_key, published_at, sold_at, off_since, periods, asking, debt, checked_at)
      VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)
      ON CONFLICT(finn_id) DO UPDATE SET
        unit_key = COALESCE(excluded.unit_key, unit_key),
        published_at = COALESCE(excluded.published_at, published_at),
        sold_at = excluded.sold_at, off_since = excluded.off_since,
        periods = COALESCE(excluded.periods, periods),
        asking = COALESCE(excluded.asking, asking), debt = COALESCE(excluded.debt, debt), checked_at = excluded.checked_at",
      params = unname(c(list(finn_id), h[c("unit_key", "published_at", "sold_at", "off_since", "periods", "asking", "debt")],
                        list(format(Sys.time(), "%Y-%m-%dT%H:%M:%S")))))
    !is.na(h$published_at)
  }, error = function(e) {
    message("    Kunne ikke lese historikken for ", finn_id, " — ", conditionMessage(e)); FALSE
  })
}

log_prices <- function(con) {
  # Start of the log: what we first saw, for homes whose price had already changed
  dbExecute(con, "INSERT OR IGNORE INTO price_log
    SELECT finn_id, scraped_at, COALESCE(price_first, price) FROM listings
     WHERE COALESCE(price_first, price) IS NOT NULL
       AND finn_id NOT IN (SELECT finn_id FROM price_log)")
  dbExecute(con, "INSERT OR IGNORE INTO price_log
    SELECT l.finn_id, COALESCE(l.status_checked_at, l.scraped_at), l.price
      FROM listings l
      JOIN (SELECT finn_id, price, MAX(seen_at) FROM price_log GROUP BY finn_id) p USING (finn_id)
     WHERE l.price IS NOT NULL AND l.price <> p.price")
}

# ── Which ads are the same home? ──────────────────────────────────────────────
# Same address and floor area are not enough: a block has many equal flats. The
# land-registry number has to match too, down to the section or share. A house
# often has neither, but then the plot, address and size settle it.
# An ad that comes after a sale, or after more than a year off the market, is a
# new attempt and starts a new home_id.

# d: finn_id, unit_key, address, size_sqm, property_type, published_at, sold_at, off_since
# Returns, per ad, the finn_id of the first ad in the same attempt to sell.
link_homes <- function(d, house_types) {
  key  <- strsplit(paste0(ifelse(is.na(d$unit_key), "////", d$unit_key), "/."), "/", fixed = TRUE)
  part <- function(i) vapply(key, `[`, "", i)
  whole  <- part(1) != "" & part(2) != ""
  exact  <- whole & (part(4) != "" | part(5) != "")
  usable <- (exact | (whole & d$property_type %in% house_types)) &
    !is.na(d$published_at) & !is.na(d$address) & !is.na(d$size_sqm)
  street <- gsub("[ .-]", "", sub(",.*$", "", tolower(d$address)))

  home <- d$finn_id
  for (rows in split(which(usable), paste(d$unit_key, street)[usable])) {
    rows <- rows[order(d$published_at[rows], d$finn_id[rows])]
    for (k in seq_along(rows)[-1]) for (j in rev(seq_len(k - 1L))) {
      new <- rows[k]; old <- rows[j]
      if (abs(d$size_sqm[new] / d$size_sqm[old] - 1) > 0.05) next
      ended <- d$off_since[old]
      sold_before <- !is.na(d$sold_at[old]) && d$sold_at[old] <= d$published_at[new]
      too_long <- !is.na(ended) &&
        as.numeric(as.Date(d$published_at[new]) - as.Date(ended)) > MAX_BREAK_DAYS
      if (!sold_before && !too_long) home[new] <- home[old]
      break
    }
  }
  home
}

# ── Registered sales ──────────────────────────────────────────────────────────
# finn.no lists the registered sales of each home on a page of its own. A sale
# turns up there some weeks or months after the ad was marked as sold.
create_sales_tables <- function(con) {
  dbExecute(con, "CREATE TABLE IF NOT EXISTS registered_sales (
    finn_id TEXT, registered_on TEXT, price INTEGER,
    PRIMARY KEY (finn_id, registered_on, price))")
  # exact = 0 when the list may cover other flats in the same housing co-op
  dbExecute(con, "CREATE TABLE IF NOT EXISTS sales_checked (
    finn_id TEXT PRIMARY KEY, checked_at TEXT, exact INTEGER)")
}

read_registered_sales <- function(doc) {
  text  <- gsub("[[:space:]\u00a0]+", " ", rvest::html_text(doc))
  owned <- sub("^.*Eieform ?: ?([A-Za-z]+).*$", "\\1", text)
  if (owned == text) return(NULL)   # not the page we expected
  rows  <- rvest::html_elements(doc, "tbody tr")
  cells <- lapply(rows, function(r) rvest::html_text(rvest::html_elements(r, "td")))
  cells <- Filter(function(x) length(x) == 2 && grepl("^\\d{2}\\.\\d{2}\\.\\d{4}$", trimws(x[1])), cells)
  day   <- vapply(cells, function(x) format(as.Date(trimws(x[1]), "%d.%m.%Y")), "")
  price <- vapply(cells, function(x) as.numeric(gsub("[^0-9]", "", x[2])), 0)
  list(exact = as.integer(grepl("^Selveier", owned) || grepl("Andelsnummer ?: ?[0-9]", text)),
       sales = data.frame(registered_on = day, price = price)[!is.na(price) & price > 0, ])
}

save_registered_sales <- function(con, finn_id, found) {
  for (i in seq_len(nrow(found$sales)))
    dbExecute(con, "INSERT OR IGNORE INTO registered_sales VALUES (?, ?, ?)",
              params = list(finn_id, found$sales$registered_on[i], found$sales$price[i]))
  dbExecute(con, "INSERT OR REPLACE INTO sales_checked VALUES (?, ?, ?)",
            params = list(finn_id, format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), found$exact))
}

# Per ad: the sale that ended it, and what the seller once paid. Left empty when
# it is not clear that a registered sale is this one.
REGISTERED_WITHIN <- 300
sale_prices <- function(con, d) {
  s <- dbGetQuery(con, "SELECT r.* FROM registered_sales r JOIN sales_checked c USING (finn_id)
                         WHERE c.exact = 1 ORDER BY registered_on")
  s <- split(s, s$finn_id)
  out <- lapply(seq_along(d$finn_id), function(i) {
    x <- s[[d$finn_id[i]]]
    res <- list(sold_price = NA_real_, bought_price = NA_real_, bought_on = NA_character_)
    if (is.null(x) || is.na(d$published_at[i])) return(res)
    before <- x[x$registered_on < d$published_at[i], ]
    if (nrow(before) > 0) res[c("bought_price", "bought_on")] <- before[nrow(before), c("price", "registered_on")]
    if (!is.na(d$sold_at[i]) && !is.na(d$asking[i])) {
      wait <- as.numeric(as.Date(x$registered_on) - as.Date(d$sold_at[i]))
      hit  <- unique(x$price[wait >= 0 & wait <= REGISTERED_WITHIN])
      # Far off the asking price means a part share, or shared debt counted in
      if (length(hit) == 1 && hit > 0.7 * d$asking[i] && hit < 1.5 * d$asking[i]) res$sold_price <- hit
    }
    res
  })
  data.frame(sold_price = vapply(out, `[[`, 0, "sold_price"), bought_price = vapply(out, function(o) as.numeric(o$bought_price), 0),
             bought_on = vapply(out, `[[`, "", "bought_on"))
}
