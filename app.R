# Item Pricing & Lead Time Lookup -- R Shiny + SQLite
# Run with: shiny::runApp("item-pricing")
# Packages: shiny, DBI, RSQLite, readxl, httr2, jsonlite, openssl   (optional: writexl -> .xlsx template download)
# Sign-in: Microsoft Entra ID via auth.R + entra.env (Sys.setenv(AUTH_DISABLED = "true") skips it locally)

library(shiny)
library(DBI)
library(RSQLite)
source("auth.R", local = TRUE)   # Microsoft Entra ID sign-in (settings in entra.env)
source("splash.R", local = TRUE) # animated start-up splash (logo files in www/splash/; SPLASH=off turns it off)

options(shiny.maxRequestSize = 25 * 1024^2)

DB_PATH   <- Sys.getenv("ITEMS_DB", "items.sqlite")
ATT_DIR   <- Sys.getenv("ITEMS_ATTACH_DIR", "attachments")   # uploaded datasheets / quotes
HAVE_WRITEXL <- requireNamespace("writexl", quietly = TRUE)

`%||%` <- function(a, b) if (is.null(a)) b else a

# ---------------------------------------------------------------- database --
# One row per (part number, vendor): the same part quoted by two distributors
# shows up as two rows so prices can be compared.

SCHEMA_SQL <- "
CREATE TABLE IF NOT EXISTS items (
  id                INTEGER PRIMARY KEY AUTOINCREMENT,
  part_number       TEXT NOT NULL,
  name              TEXT NOT NULL,
  manufacturer      TEXT,
  vendor            TEXT NOT NULL DEFAULT '',
  unit_price        REAL NOT NULL,
  list_price        REAL,
  cost_price        REAL,
  lead_min_wk       INTEGER,
  lead_max_wk       INTEGER,
  in_stock          INTEGER NOT NULL DEFAULT 0,
  stock_units       INTEGER,
  availability      TEXT,
  moq               INTEGER,
  vendor_part       TEXT,
  price_valid_until TEXT,
  quote_ref         TEXT,
  updated_at        TEXT,
  notes             TEXT,
  mfr_part          TEXT,
  category          TEXT,
  description       TEXT,
  currency          TEXT NOT NULL DEFAULT 'USD',
  stock_status      TEXT,
  status            TEXT NOT NULL DEFAULT 'active',
  preferred         INTEGER NOT NULL DEFAULT 0,
  UNIQUE(part_number, vendor)
)"

# Columns added after the first versions of the app (added to older databases on start-up).
EXTRA_COLS <- c(
  mfr_part     = "TEXT",
  category     = "TEXT",
  description  = "TEXT",
  currency     = "TEXT NOT NULL DEFAULT 'USD'",
  stock_status = "TEXT",
  status       = "TEXT NOT NULL DEFAULT 'active'",
  preferred    = "INTEGER NOT NULL DEFAULT 0")

# Child tables: quantity-break pricing, price / lead-time history, attachments.
AUX_SQL <- c(
  "CREATE TABLE IF NOT EXISTS qty_breaks (
     id         INTEGER PRIMARY KEY AUTOINCREMENT,
     item_id    INTEGER NOT NULL,
     min_qty    INTEGER NOT NULL,
     max_qty    INTEGER,
     unit_price REAL NOT NULL)",
  "CREATE TABLE IF NOT EXISTS price_history (
     id         INTEGER PRIMARY KEY AUTOINCREMENT,
     item_id    INTEGER NOT NULL,
     changed_at TEXT,
     sell_price REAL,
     cost_price REAL,
     lead_label TEXT,
     source     TEXT)",
  "CREATE TABLE IF NOT EXISTS attachments (
     id          INTEGER PRIMARY KEY AUTOINCREMENT,
     item_id     INTEGER NOT NULL,
     filename    TEXT NOT NULL,
     stored_path TEXT NOT NULL,
     size_bytes  REAL,
     added_at    TEXT)",
  "CREATE INDEX IF NOT EXISTS idx_breaks_item ON qty_breaks(item_id)",
  "CREATE INDEX IF NOT EXISTS idx_hist_item ON price_history(item_id)",
  "CREATE INDEX IF NOT EXISTS idx_att_item ON attachments(item_id)")

# One history row per existing item the first time the history table is created.
BACKFILL_SQL <- "
INSERT INTO price_history (item_id, changed_at, sell_price, cost_price, lead_label, source)
SELECT id, COALESCE(updated_at, date('now')), unit_price, cost_price,
       CASE WHEN in_stock = 1 THEN 'In stock'
            WHEN lead_min_wk IS NOT NULL AND lead_max_wk IS NOT NULL THEN
              CASE WHEN lead_min_wk = lead_max_wk THEN lead_min_wk || ' wk'
                   ELSE lead_min_wk || '-' || lead_max_wk || ' wk' END
            ELSE COALESCE(availability, '-') END,
       'Existing record'
FROM items"

with_db <- function(fn) {
  con <- dbConnect(SQLite(), DB_PATH)
  on.exit(dbDisconnect(con))
  fn(con)
}

# Upgrade a database created by the first version of the app (part_number UNIQUE only).
migrate_db <- function(con) {
  sql <- dbGetQuery(con, "SELECT sql FROM sqlite_master WHERE type='table' AND name='items'")$sql
  if (length(sql) && !grepl("UNIQUE(part_number, vendor)", sql, fixed = TRUE)) {
    dbWithTransaction(con, {
      dbExecute(con, "DROP INDEX IF EXISTS idx_items_part")
      dbExecute(con, "ALTER TABLE items RENAME TO items_old")
      dbExecute(con, SCHEMA_SQL)
      keep <- intersect(dbListFields(con, "items_old"), dbListFields(con, "items"))
      sel <- ifelse(keep == "vendor", "COALESCE(vendor,'')", keep)
      dbExecute(con, sprintf("INSERT INTO items (%s) SELECT %s FROM items_old",
                             paste(keep, collapse = ","), paste(sel, collapse = ",")))
      dbExecute(con, "DROP TABLE items_old")
    })
  }
}

init_db <- function() {
  with_db(function(con) {
    if ("items" %in% dbListTables(con)) migrate_db(con)
    dbExecute(con, SCHEMA_SQL)
    have <- dbListFields(con, "items")
    for (col in setdiff(names(EXTRA_COLS), have))
      dbExecute(con, sprintf("ALTER TABLE items ADD COLUMN %s %s", col, EXTRA_COLS[[col]]))
    dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_items_part ON items(part_number)")
    had_history <- "price_history" %in% dbListTables(con)
    for (s in AUX_SQL) dbExecute(con, s)
    if (!had_history) dbExecute(con, BACKFILL_SQL)
  })
}

# Search: every whitespace-separated term must match part #, vendor part #, name,
# manufacturer or vendor.
query_items <- function(q, lead = "all") {
  where <- character()
  params <- list()
  terms <- strsplit(trimws(q %||% ""), "\\s+")[[1]]
  terms <- terms[nzchar(terms)]
  for (t in terms) {
    esc <- gsub("([%_\\\\])", "\\\\\\1", t)
    p <- paste0("%", esc, "%")
    where <- c(where, paste0(
      "(part_number LIKE ? ESCAPE '\\' OR name LIKE ? ESCAPE '\\' OR ",
      "manufacturer LIKE ? ESCAPE '\\' OR vendor LIKE ? ESCAPE '\\' OR ",
      "vendor_part LIKE ? ESCAPE '\\' OR mfr_part LIKE ? ESCAPE '\\')"))
    params <- c(params, rep(list(p), 6))
  }
  where <- c(where, switch(lead,
                           instock = "in_stock = 1",
                           upto4   = "in_stock = 0 AND lead_max_wk <= 4",
                           over4   = "in_stock = 0 AND lead_max_wk > 4",
                           "1 = 1"))
  sql <- paste("SELECT * FROM items WHERE", paste(where, collapse = " AND "), "ORDER BY id")
  with_db(function(con) {
    # RSQLite errors ("Query does not require parameters") if params is supplied
    # to a query with no ? placeholders, e.g. an empty search box.
    if (length(params)) dbGetQuery(con, sql, params = unname(params)) else dbGetQuery(con, sql)
  })
}

UPSERT_COLS <- c("part_number", "name", "manufacturer", "vendor", "unit_price", "list_price",
                 "cost_price", "lead_min_wk", "lead_max_wk", "in_stock", "stock_units",
                 "availability", "moq", "vendor_part", "price_valid_until", "quote_ref",
                 "updated_at", "notes", "mfr_part", "category", "description", "currency",
                 "stock_status", "status")

# keep_price = TRUE (quote imports): the sell price follows the new list price only if it
# was still equal to the old list price, so a hand-edited sell price is never clobbered.
upsert_item <- function(con, r, keep_price = FALSE) {
  price_sql <- if (keep_price) {
    "CASE WHEN items.list_price IS NULL OR items.unit_price = items.list_price
          THEN excluded.unit_price ELSE items.unit_price END"
  } else "excluded.unit_price"
  sql <- sprintf("
    INSERT INTO items (%s) VALUES (%s)
    ON CONFLICT(part_number, vendor) DO UPDATE SET
      name = excluded.name,
      manufacturer = COALESCE(excluded.manufacturer, items.manufacturer),
      unit_price = %s,
      list_price = COALESCE(excluded.list_price, items.list_price),
      cost_price = excluded.cost_price,
      lead_min_wk = excluded.lead_min_wk, lead_max_wk = excluded.lead_max_wk,
      in_stock = excluded.in_stock, stock_units = excluded.stock_units,
      availability = excluded.availability,
      moq = COALESCE(excluded.moq, items.moq),
      vendor_part = COALESCE(excluded.vendor_part, items.vendor_part),
      price_valid_until = excluded.price_valid_until,
      quote_ref = COALESCE(excluded.quote_ref, items.quote_ref),
      updated_at = excluded.updated_at,
      notes = COALESCE(excluded.notes, items.notes),
      mfr_part = COALESCE(excluded.mfr_part, items.mfr_part),
      category = COALESCE(excluded.category, items.category),
      description = COALESCE(excluded.description, items.description),
      currency = excluded.currency,
      stock_status = COALESCE(excluded.stock_status, items.stock_status),
      status = excluded.status",
                 paste(UPSERT_COLS, collapse = ","),
                 paste(rep("?", length(UPSERT_COLS)), collapse = ","),
                 price_sql)
  dbExecute(con, sql, params = unname(r[UPSERT_COLS]))
}

# ----------------------------------------------------------------- helpers --

num <- function(x) {
  if (length(x) == 0 || is.null(x)) return(NA_real_)
  suppressWarnings(as.numeric(gsub("[$,[:space:]]", "", as.character(x))))
}
blank <- function(x) length(x) == 0 || is.null(x) || is.na(x) || !nzchar(trimws(as.character(x)))
chr <- function(x) if (blank(x)) NA_character_ else trimws(as.character(x))

# "In stock", "2", "3-4", "3-4 wk", "3 to 4 weeks"  -> list(min,max,stock); NULL if blank; NA if unreadable
parse_lead <- function(x) {
  if (blank(x)) return(NULL)
  x <- tolower(trimws(as.character(x)))
  if (grepl("^in[ -]?stock$", x)) return(list(min = 0L, max = 0L, stock = 1L))
  m <- regmatches(x, regexec(
    "^(\\d+)\\s*(?:-|\u2013|to)?\\s*(\\d+)?\\s*(?:wk|wks|week|weeks)?$", x, perl = TRUE))[[1]]
  if (length(m) == 0) return(NA)
  lo <- as.integer(m[2])
  hi <- if (nzchar(m[3])) as.integer(m[3]) else lo
  list(min = min(lo, hi), max = max(lo, hi), stock = 0L)
}
lead_invalid <- function(ld) !is.null(ld) && length(ld) == 1 && is.na(ld)

as_iso <- function(x) {
  if (blank(x)) return(NA_character_)
  d <- tryCatch(as.Date(x), error = function(e) NA)
  if (is.na(d)) "INVALID" else as.character(d)
}

# Validate one row (Add item form, CSV or quote import) -> list(rec=) or list(err=)
build_rec <- function(part, name, mfr = NA, vendor = NA, price, cost = NA, lead = NA,
                      units = NA, moq = NA, valid = NA, notes = NA,
                      lprice = NA, avail = NA, vpart = NA, qref = NA,
                      category = NA, desc = NA, currency = "USD", sstatus = NA,
                      mfrpart = NA, status = "active") {
  if (blank(part)) return(list(err = "Part number is required."))
  if (blank(name)) return(list(err = "Item name is required."))
  p <- num(price)
  if (is.na(p) || p < 0) return(list(err = "Unit price must be a number."))
  c0 <- num(cost)
  if (!blank(cost) && (is.na(c0) || c0 < 0)) return(list(err = "Cost price must be a number."))
  lp <- num(lprice)
  if (!blank(lprice) && (is.na(lp) || lp < 0)) return(list(err = "List price must be a number."))
  ld <- parse_lead(lead)
  if (lead_invalid(ld))
    return(list(err = "Lead time must look like 'In stock', '2' or '3-4' (weeks)."))
  vd <- as_iso(valid)
  if (identical(vd, "INVALID")) return(list(err = "Price valid until is not a valid date."))
  list(rec = list(
    part_number = trimws(part), name = trimws(name),
    manufacturer = chr(mfr), vendor = if (blank(vendor)) "" else trimws(vendor),
    unit_price = p,
    list_price = if (is.na(lp)) NA_real_ else lp,
    cost_price = if (is.na(c0)) NA_real_ else c0,
    lead_min_wk = if (is.null(ld)) NA_integer_ else ld$min,
    lead_max_wk = if (is.null(ld)) NA_integer_ else ld$max,
    in_stock    = if (is.null(ld)) 0L else ld$stock,
    stock_units = if (is.na(num(units))) NA_integer_ else as.integer(num(units)),
    availability = chr(avail),
    moq         = if (is.na(num(moq))) NA_integer_ else as.integer(num(moq)),
    vendor_part = chr(vpart),
    price_valid_until = vd, quote_ref = chr(qref),
    updated_at = as.character(Sys.Date()), notes = chr(notes),
    mfr_part = chr(mfrpart), category = chr(category), description = chr(desc),
    currency = if (blank(currency)) "USD" else toupper(trimws(currency)),
    stock_status = chr(sstatus), status = status))
}

CUR_SYM <- c(USD = "$", EUR = "\u20ac", GBP = "\u00a3", CAD = "CA$", TWD = "NT$", JPY = "\u00a5")
cur_of <- function(cur) if (blank(cur)) "USD" else as.character(cur)
fmt_money <- function(x, cur = "USD") {
  cur <- cur_of(cur)
  sym <- if (cur %in% names(CUR_SYM)) CUR_SYM[[cur]] else paste0(cur, " ")
  ifelse(is.na(x), "\u2014", paste0(sym, formatC(x, format = "f", digits = 2, big.mark = ",")))
}
fmt_date <- function(x, year = FALSE) {
  d <- suppressWarnings(as.Date(x))
  out <- format(d, if (year) "%b %d, %Y" else "%b %d")
  out <- sub("^(\\w+) 0", "\\1 ", out)
  ifelse(is.na(out), "\u2014", out)
}
short_avail <- function(a) {
  if (grepl("drop\\s*ship", a, ignore.case = TRUE)) "Drop ship"
  else if (nchar(a) > 14) paste0(substr(a, 1, 13), "\u2026") else a
}
lead_label <- function(lo, hi, stock, dash = "-", avail = NA) {
  if (isTRUE(stock == 1)) return("In stock")
  if (!is.na(lo) && !is.na(hi)) return(if (lo == hi) paste0(lo, " wk") else paste0(lo, dash, hi, " wk"))
  if (!blank(avail)) return(short_avail(avail))
  "\u2014"
}
lead_class <- function(hi, stock) {
  if (isTRUE(stock == 1)) "stock" else if (is.na(hi)) "short" else if (hi <= 4) "short" else "long"
}
margin_pct <- function(price, cost) {
  if (is.na(cost) || is.na(price) || price == 0) return(NA_real_)
  round((price - cost) / price * 100, 1)
}

# ------------------------------------------------------- vendor quote import --
# Columns are found by header NAME (not position), so layouts that differ slightly
# between vendors / quote versions still import. Add a synonym here if a vendor
# words a header differently.

norm_hdr <- function(x) gsub("[^a-z0-9]", "", tolower(as.character(x)))

HDR_RULES <- list(
  mfg_part     = "^(mfg|mfr|manufacturer)(part|pn)(no|number)?$|^mpn$",
  vendor_part  = "^(part|partno|partnumber|item|itemno|itemnumber)$",
  sku          = "^sku(no|number)?$",
  manufacturer = "^(vendorname|manufacturer|manufacturername|brand|mfg|mfr)$",
  description  = "^(item|product)?description$",
  list_price   = "^(list|listprice|msrp|msrpprice)$",
  cost         = "^(resellerprice|yourprice|netprice|customerprice|dealerprice|unitprice|unitcost|cost|price)$",
  avail        = "^(availability|avail|stock|instock|inventory|qtyavailable|availableqty|leadtime|eta)$",
  rebate       = "^rebate$",
  comment      = "^(external)?comments?$|^notes?$",
  spa          = "^(sparef|sparefno|dealreg|dealregistration)$"
)

find_header <- function(m) {
  for (i in seq_len(min(nrow(m), 80))) {
    h <- norm_hdr(m[i, ])
    hit <- vapply(HDR_RULES, function(p) any(grepl(p, h)), logical(1))
    has_part  <- hit[["mfg_part"]] || hit[["vendor_part"]] || hit[["sku"]]
    has_price <- hit[["cost"]] || hit[["list_price"]]
    if (has_part && has_price) return(i)
  }
  NA_integer_
}

parse_date_any <- function(x) {
  if (length(x) == 0 || is.na(x)) return(as.Date(NA))
  tryCatch(
    if (grepl("/", x)) as.Date(x, tryFormats = c("%m/%d/%Y", "%m/%d/%y")) else as.Date(x),
    error = function(e) as.Date(NA))
}

first_capture <- function(cells, pattern) {
  for (s in cells) {
    m <- regmatches(s, regexec(pattern, s, perl = TRUE))[[1]]
    if (length(m) > 1) return(m[2])
  }
  NA_character_
}

DISTRIBUTORS <- c("TD Synnex" = "td\\s*synnex", "Ingram Micro" = "ingram\\s*micro",
                  "ScanSource" = "scansource", "Arrow" = "arrow\\s*electronics")

# Availability cell: "42" -> 42 units in stock; "Vendor Drop Ship" -> text only; "3-4 weeks" -> lead time
parse_avail <- function(x) {
  if (blank(x)) return(list(text = NA_character_, lead = NA_character_, units = NA))
  s <- trimws(as.character(x))
  if (grepl("^[0-9][0-9,]*(\\.0+)?$", s)) {
    n <- as.integer(num(s))
    return(if (n > 0) list(text = paste0("In stock (", format(n, big.mark = ","), ")"), lead = "in stock", units = n)
           else list(text = "Out of stock", lead = NA_character_, units = 0L))
  }
  ld <- parse_lead(s)
  if (!is.null(ld) && !lead_invalid(ld)) return(list(text = s, lead = s, units = NA))
  list(text = s, lead = NA_character_, units = NA)
}

norm_mfr <- function(x) {
  if (blank(x)) return(NA_character_)
  x <- trimws(x)
  if (identical(x, toupper(x))) tools::toTitleCase(tolower(x)) else x
}

# Short display name from a long quote description (full text is kept in notes)
derive_name <- function(desc, mfr_raw, part, vpart = NA) {
  if (blank(desc)) return(part)
  
  d <- trimws(gsub("\\s+", " ", desc))
  
  # Remove the part number if it appears at the beginning of the description
  if (!blank(part)) {
    d <- sub(
      paste0("^", gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", trimws(part)),
             "\\s*[-–:]?\\s*"),
      "",
      d,
      ignore.case = TRUE
    )
  }
  
  # Remove the manufacturer if it appears at the beginning
  if (!blank(mfr_raw) &&
      startsWith(tolower(d), tolower(trimws(mfr_raw)))) {
    d <- trimws(substring(d, nchar(trimws(mfr_raw)) + 1))
  }

  d <- sub("^[-,: ]+", "", d)

  # A leading part-number-like token that is (part of) the part number or vendor part #,
  # e.g. part "PAN-PA-1420" and description "PA-1420, 10/100/1000 ..." -> drop "PA-1420,"
  # Works on letters/digits only (ignores dashes, spaces, case), so it is not specific to one vendor:
  # "PWR-CORD-US, Power cord ..." for part "PAN-PWR-CORD-US" -> drop "PWR-CORD-US,"
  squash <- function(s) gsub("[^a-z0-9]", "", tolower(s))
  known <- squash(c(part, vpart))
  known <- known[!is.na(known) & nzchar(known)]
  repeats_part <- function(chunk) {
    k <- squash(chunk)
    nchar(k) >= 4 && any(vapply(known, function(p) grepl(k, p, fixed = TRUE), logical(1)))
  }
  # (a) code followed by a comma, semicolon or " - ":  "PA-1420, 10/100/1000 ..."
  m <- regmatches(d, regexec("^([^,;]{1,40}?)\\s*(?:[,;]|\\s[-–]\\s)\\s*(.+)$", d, perl = TRUE))[[1]]
  if (length(m) == 3 && repeats_part(m[2])) {
    d <- trimws(m[3])
  } else {
    # (b) code followed only by a space, and it looks like a code (has a digit, dash or slash)
    m <- regmatches(d, regexec("^([^[:space:]]+)\\s+(.+)$", d, perl = TRUE))[[1]]
    if (length(m) == 3 && grepl("[0-9/_-]", m[2]) && repeats_part(m[2]))
      d <- trimws(m[3])
  }

  d <- sub("^[-,: ]+", "", d)
  
  if (!nzchar(d)) return(part)
  
  if (nchar(d) > 90) {
    cut <- substr(d, 1, 90)
    pos <- max(unlist(gregexpr(", ", cut, fixed = TRUE)))
    d <- if (pos > 30) substr(cut, 1, pos - 1) else cut
  }
  d
}

# Internal notes from the free-text columns of an import (the description has its own field).
compose_notes <- function(comment = NA, rebate = NA, spa = NA) {
  parts <- c(
    if (!blank(comment)) as.character(comment),
    if (!blank(rebate)) paste0("Rebate: ", gsub("[\r\n]+", " ", rebate)),
    if (!blank(spa)) paste0("SPA ref: ", spa))
  if (length(parts)) paste(parts, collapse = "\n") else NA_character_
}


# ------------------------------------------------------------ db accessors --

DEFAULT_VENDORS <- c("Direct", "Ingram Micro", "TD Synnex", "ScanSource", "Arrow")
DEFAULT_CATEGORIES <- c(
  "Networking › Switches", "Networking › Routers", "Networking › Firewalls",
  "Networking › Optics & transceivers", "Networking › Cabling",
  "Compute › Servers", "Compute › GPUs & accelerators", "Storage",
  "Power › UPS", "Power › PDUs", "Cooling", "Racks & enclosures",
  "Security & surveillance", "Other")
STOCK_STATUSES <- c("Available at vendor", "In stock", "Build to order", "Drop ship",
                    "Backordered", "Out of stock", "Discontinued")

get_item <- function(id) {
  with_db(function(con) {
    r <- dbGetQuery(con, "SELECT * FROM items WHERE id = ?", params = list(id))
    if (nrow(r)) r[1, ] else NULL
  })
}
get_breaks <- function(id) {
  with_db(function(con) dbGetQuery(con,
    "SELECT min_qty, max_qty, unit_price FROM qty_breaks WHERE item_id = ? ORDER BY min_qty",
    params = list(id)))
}
get_history <- function(id) {
  with_db(function(con) dbGetQuery(con,
    "SELECT changed_at, sell_price, cost_price, lead_label, source FROM price_history
     WHERE item_id = ? ORDER BY changed_at DESC, id DESC", params = list(id)))
}
get_atts <- function(id) {
  with_db(function(con) dbGetQuery(con,
    "SELECT filename, stored_path, size_bytes FROM attachments WHERE item_id = ? ORDER BY id",
    params = list(id)))
}
get_siblings <- function(part) {
  with_db(function(con) dbGetQuery(con, "SELECT * FROM items WHERE part_number = ?",
                                   params = list(part)))
}
get_vendors <- function() {
  v <- with_db(function(con) dbGetQuery(con, "SELECT DISTINCT vendor FROM items WHERE vendor <> ''")$vendor)
  sort(unique(c(DEFAULT_VENDORS, v)))
}
get_categories <- function() {
  v <- with_db(function(con) dbGetQuery(con,
    "SELECT DISTINCT category FROM items WHERE category IS NOT NULL AND category <> ''")$category)
  sort(unique(c(DEFAULT_CATEGORIES, v)))
}
get_existing <- function() {
  e <- with_db(function(con) dbGetQuery(con,
    "SELECT id, part_number, vendor, unit_price, list_price, cost_price, lead_min_wk, lead_max_wk, in_stock
     FROM items"))
  e$key <- paste(e$part_number, e$vendor, sep = "\r")
  e
}

eqn <- function(a, b) (is.na(a) && is.na(b)) || (!is.na(a) && !is.na(b) && abs(a - b) < 1e-9)

# Append a price / lead-time history row when something changed since the last one.
record_history <- function(con, id, source, keep = TRUE) {
  it <- dbGetQuery(con, "SELECT unit_price, cost_price, lead_min_wk, lead_max_wk, in_stock, availability
                         FROM items WHERE id = ?", params = list(id))
  if (!nrow(it)) return(invisible())
  lbl <- lead_label(it$lead_min_wk, it$lead_max_wk, it$in_stock, avail = it$availability)
  if (!keep) dbExecute(con, "DELETE FROM price_history WHERE item_id = ?", params = list(id))
  last <- dbGetQuery(con, "SELECT sell_price, cost_price, lead_label FROM price_history
                           WHERE item_id = ? ORDER BY id DESC LIMIT 1", params = list(id))
  same <- nrow(last) == 1 && eqn(last$sell_price, it$unit_price) && eqn(last$cost_price, it$cost_price) &&
    identical(as.character(last$lead_label), lbl)
  if (!same)
    dbExecute(con, "INSERT INTO price_history (item_id, changed_at, sell_price, cost_price, lead_label, source)
                    VALUES (?, ?, ?, ?, ?, ?)",
              params = list(id, as.character(Sys.Date()), it$unit_price, it$cost_price, lbl, source))
  invisible()
}

# Insert/update one validated record (id = NULL -> upsert on part # + vendor; id given -> edit that row).
save_item <- function(con, r, id = NULL, keep_price = FALSE, source = "Manual entry", keep_history = TRUE) {
  if (is.null(id)) {
    upsert_item(con, r, keep_price)
    id <- dbGetQuery(con, "SELECT id FROM items WHERE part_number = ? AND vendor = ?",
                     params = list(r$part_number, r$vendor))$id[1]
  } else {
    sets <- paste0(UPSERT_COLS, " = ?", collapse = ", ")
    dbExecute(con, sprintf("UPDATE items SET %s WHERE id = ?", sets),
              params = c(unname(r[UPSERT_COLS]), list(id)))
  }
  record_history(con, id, source, keep_history)
  id
}

set_breaks <- function(con, id, d) {
  dbExecute(con, "DELETE FROM qty_breaks WHERE item_id = ?", params = list(id))
  for (i in seq_len(nrow(d)))
    dbExecute(con, "INSERT INTO qty_breaks (item_id, min_qty, max_qty, unit_price) VALUES (?, ?, ?, ?)",
              params = list(id, as.integer(d$min[i]),
                            if (is.na(d$max[i])) NA_integer_ else as.integer(d$max[i]),
                            d$price[i]))
}

# files: data.frame(name, size, datapath) as given by fileInput
store_attachments <- function(id, files) {
  if (is.null(files) || !nrow(files)) return(invisible(0L))
  dir.create(ATT_DIR, showWarnings = FALSE, recursive = TRUE)
  with_db(function(con) {
    for (i in seq_len(nrow(files))) {
      safe <- gsub("[^A-Za-z0-9._-]", "_", files$name[i])
      stored <- sprintf("%d_%s", as.integer(id), safe)
      if (file.copy(files$datapath[i], file.path(ATT_DIR, stored), overwrite = TRUE)) {
        dbExecute(con, "DELETE FROM attachments WHERE item_id = ? AND stored_path = ?",
                  params = list(id, stored))
        dbExecute(con, "INSERT INTO attachments (item_id, filename, stored_path, size_bytes, added_at)
                        VALUES (?, ?, ?, ?, ?)",
                  params = list(id, files$name[i], stored, as.numeric(files$size[i]),
                                as.character(Sys.Date())))
      }
    }
  })
  invisible(nrow(files))
}

fmt_size <- function(b) {
  if (is.na(b)) return("")
  if (b >= 1024^2) sprintf("%.1f MB", b / 1024^2) else sprintf("%.0f KB", max(b / 1024, 1))
}

# ------------------------------------------------------- display helpers --

# "3-4 weeks", "1 week", "In stock"
lead_long <- function(x) {
  if (isTRUE(x$in_stock == 1)) return("In stock")
  lo <- x$lead_min_wk; hi <- x$lead_max_wk
  if (!is.na(lo) && !is.na(hi)) {
    rng <- if (lo == hi) as.character(lo) else paste0(lo, "–", hi)
    return(paste(rng, if (hi == 1) "week" else "weeks"))
  }
  lead_label(lo, hi, x$in_stock, dash = "–", avail = x$availability)
}
units_text <- function(x) {
  if (!is.na(x$stock_units) && x$stock_units > 0) {
    paste(format(x$stock_units, big.mark = ","), if (x$stock_units == 1) "unit at vendor" else "units at vendor")
  } else if (!blank(x$availability)) {
    x$availability
  } else if (!blank(x$stock_status)) {
    x$stock_status
  } else "None at vendor"
}
stock_cell <- function(x) {
  if (!is.na(x$stock_units) && x$stock_units > 0) {
    paste(format(x$stock_units, big.mark = ","), if (x$stock_units == 1) "unit" else "units")
  } else if (!blank(x$stock_status)) {
    x$stock_status
  } else if (!blank(x$availability)) {
    x$availability
  } else "—"
}
quote_text <- function(x) {
  paste(x$part_number, x$name, if (blank(x$manufacturer)) "" else x$manufacturer,
        if (blank(x$vendor)) "" else x$vendor, fmt_money(x$unit_price, x$currency),
        lead_label(x$lead_min_wk, x$lead_max_wk, x$in_stock, avail = x$availability),
        paste("MOQ", ifelse(is.na(x$moq), "-", x$moq)), sep = " | ")
}
price_is_current <- function(x) blank(x$price_valid_until) || as.Date(x$price_valid_until) >= Sys.Date()

# ------------------------------------------------------ spreadsheet import --
# Any .xlsx / .xls / .csv price list: the header row is located (vendor quote exports have
# a preamble above it and a "Total" row below), columns are matched to fields by header
# NAME, and the person can change the mapping before importing.

MAP_FIELDS <- c(
  part_number = "Part number", name = "Item name", manufacturer = "Manufacturer",
  vendor = "Vendor", unit_price = "Sell price", list_price = "List price",
  cost_price = "Cost price", lead_time = "Lead time", avail = "Availability",
  stock_units = "Qty available", moq = "MOQ", price_valid_until = "Price valid until",
  category = "Category", description = "Description", vendor_part = "Vendor part #",
  notes = "Notes", rebate = "Rebate", spa = "SPA / deal ref")
MAP_REQUIRED <- c("part_number", "unit_price")

# Add a synonym here if a vendor words a header differently.
RX <- list(
  mfg_part     = "^(mfg|mfr|manufacturer)(part|pn)(no|number|num)?$|^mpn$",
  part_generic = "^(part|partno|partnum|partnumber|itemno|itemnumber|sku|skuno|skunumber|partid|productcode|productnumber)$",
  vendor_part  = "^(vendorpart|vendorpartno|vendorpartnumber|supplierpart|supplierpartnumber|distributorpart)$",
  name         = "^(name|itemname|productname|title|itemtitle)$",
  description  = "^(description|itemdescription|productdescription|desc|longdescription)$",
  manufacturer = "^(manufacturer|manufacturername|mfr|mfg|brand|make|oem|vendorname)$",
  vendor       = "^(vendor|supplier|distributor|source|reseller)$",
  cost         = "^(cost|costprice|resellerprice|yourprice|netprice|customerprice|dealerprice|unitcost|buyprice|purchaseprice)$",
  sell         = "^(sellprice|sell|unitprice|saleprice|sellingprice|price)$",
  list         = "^(listprice|list|msrp|msrpprice|retail|retailprice|srp)$",
  valid        = "^(validto|validuntil|validthrough|pricevaliduntil|pricevalid|expiry|expires|expiration|expirationdate|quoteexpiry|quoteexpires)$",
  lead         = "^(leadtime|leadtimeweeks|leadtimewks|leadtimewk|etawks|etaweeks|eta|lead|weeks|leadweeks)$",
  avail        = "^(availability|avail|availabilitystatus|stock|instock|inventory)$",
  qty          = "^(availqty|qtyavailable|availableqty|qty|quantity|qtyonhand|onhand|stockunits|unitsatvendor|stockqty)$",
  moq          = "^(moq|minorderqty|minimumorderqty|minqty|minorderquantity)$",
  category     = "^(category|productcategory|class)$",
  notes        = "^(notes?|comments?|externalcomments?|remarks|internalnotes)$",
  rebate       = "^rebate$",
  spa          = "^(sparef|sparefno|spa|dealreg|dealregistration)$")

auto_map <- function(hdr) {
  h <- norm_hdr(hdr)
  used <- rep(FALSE, length(h))
  map <- stats::setNames(as.list(rep("", length(MAP_FIELDS))), names(MAP_FIELDS))
  pick <- function(rx, reuse = FALSE) {
    w <- which(grepl(rx, h) & (reuse | !used))
    if (length(w)) w[1] else NA_integer_
  }
  put <- function(field, i, mark = TRUE) {
    if (!is.na(i)) {
      map[[field]] <<- hdr[i]
      if (mark) used[i] <<- TRUE
    }
    invisible(i)
  }
  # part number: the manufacturer part # if the sheet has one, else Part # / SKU
  mfg <- pick(RX$mfg_part)
  if (!is.na(mfg)) {
    put("part_number", mfg)
    vp <- pick(RX$vendor_part)
    if (is.na(vp)) vp <- pick(RX$part_generic)
    put("vendor_part", vp)
  } else {
    put("part_number", pick(RX$part_generic))
    put("vendor_part", pick(RX$vendor_part))
  }
  put("manufacturer", pick(RX$manufacturer))
  put("vendor", pick(RX$vendor))
  cs <- pick(RX$cost)
  put("cost_price", cs)
  sl <- pick(RX$sell)
  ls <- pick(RX$list)
  if (!is.na(sl)) {
    put("unit_price", sl)
    put("list_price", ls)
  } else {
    # no sell-price column: a list/MSRP column is the sell price, else fall back to cost
    put("unit_price", if (!is.na(ls)) ls else cs, mark = FALSE)
    put("list_price", ls)
  }
  put("price_valid_until", pick(RX$valid))
  put("lead_time", pick(RX$lead))
  put("avail", pick(RX$avail))
  put("stock_units", pick(RX$qty))
  put("moq", pick(RX$moq))
  put("category", pick(RX$category))
  put("notes", pick(RX$notes))
  put("rebate", pick(RX$rebate))
  put("spa", pick(RX$spa))
  dsc <- pick(RX$description, reuse = TRUE)
  nm <- pick(RX$name)
  put("name", if (!is.na(nm)) nm else dsc, mark = !is.na(nm))
  put("description", dsc)
  map
}

FILE_DISTRIBUTORS <- c("TD Synnex" = "synnex", "Ingram Micro" = "ingram",
                       "ScanSource" = "scansource", "Arrow" = "arrow")
detect_distributor <- function(txt, rx = DISTRIBUTORS) {
  for (nm in names(rx)) if (grepl(rx[[nm]], txt, ignore.case = TRUE)) return(nm)
  ""
}

# Quote number / expiry from the rows above the table header.
quote_meta <- function(m, hr) {
  pre <- if (hr > 1) m[seq_len(hr - 1), , drop = FALSE] else m[0, , drop = FALSE]
  cells <- as.character(stats::na.omit(as.vector(pre)))
  quote_no <- first_capture(cells, "(?i)quote\\s*#\\s*:?\\s*([A-Za-z0-9-]+)")
  exp_txt <- first_capture(cells, paste0(
    "(?i)(?:expir\\w*|valid\\s*(?:until|through|thru|to)?)[^0-9]{0,25}",
    "(\\d{1,2}/\\d{1,2}/\\d{2,4}|\\d{4}-\\d{2}-\\d{2})"))
  list(quote_no = quote_no, expiry = parse_date_any(exp_txt))
}

# "46356" (Excel serial), "11/30/2026", "2026-11-30" -> "2026-11-30"; unreadable text is returned
# unchanged so validation reports it.
norm_date <- function(x) {
  if (blank(x)) return(NA_character_)
  s <- trimws(as.character(x))
  if (grepl("^[0-9]{5}(\\.[0-9]+)?$", s))
    return(as.character(as.Date(floor(as.numeric(s)), origin = "1899-12-30")))
  d <- parse_date_any(s)
  if (is.na(d)) s else as.character(d)
}

# Default "price valid until": quote expiry, else the earliest SPA / rebate expiry on the lines.
default_expiry <- function(df, map, meta) {
  if (!is.na(meta$expiry))
    return(list(date = meta$expiry,
                note = sprintf("Quote expiry found in the file (%s).", format(meta$expiry, "%b %d, %Y"))))
  rcol <- map[["rebate"]]
  if (!is.null(rcol) && nzchar(rcol) && rcol %in% names(df)) {
    rb <- as.character(stats::na.omit(df[[rcol]]))
    ds <- lapply(rb, function(s) parse_date_any(first_capture(s, "(?i)expir\\w*\\s+(\\d{1,2}/\\d{1,2}/\\d{2,4})")))
    ds <- if (length(ds)) do.call(c, ds) else as.Date(character())
    if (any(!is.na(ds)))
      return(list(date = min(ds, na.rm = TRUE),
                  note = "No quote expiry in this file — using the earliest SPA/rebate expiry on the lines. Change it if price validity differs."))
  }
  list(date = as.Date(NA),
       note = if (nzchar(map[["price_valid_until"]])) "Used for rows whose own date is blank."
              else "Optional — applies to every row that has no date of its own.")
}

read_price_file <- function(path, fname) {
  ext <- tolower(tools::file_ext(fname))
  meta <- list(quote_no = NA_character_, expiry = as.Date(NA), distributor = "")
  fname_dist <- detect_distributor(fname, FILE_DISTRIBUTORS)
  sheet <- NA_character_
  hr <- 1L

  if (ext == "csv") {
    df <- tryCatch(
      read.csv(path, colClasses = "character", check.names = FALSE, stringsAsFactors = FALSE,
               fileEncoding = "UTF-8-BOM"),
      error = function(e) tryCatch(
        read.csv(path, colClasses = "character", check.names = FALSE, stringsAsFactors = FALSE),
        error = function(e2) NULL))
    if (is.null(df)) return(list(error = "Could not read that file as CSV."))
    if (!nrow(df)) return(list(error = "That CSV has no data rows."))
    hdr <- trimws(names(df))
    hdr[!nzchar(hdr)] <- paste0("Column ", which(!nzchar(hdr)))
    names(df) <- make.unique(hdr)
    blankrow <- apply(df, 1, function(r) all(is.na(r) | !nzchar(trimws(r))))
    rownum <- which(!blankrow) + 1L
    df <- df[!blankrow, , drop = FALSE]
    if (!nrow(df)) return(list(error = "That CSV has no data rows."))
    meta$distributor <- fname_dist
  } else {
    if (!requireNamespace("readxl", quietly = TRUE))
      return(list(error = "The 'readxl' package is needed to read Excel files: install.packages('readxl')"))
    sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) character())
    if (!length(sheets)) return(list(error = "Could not open that file as an Excel workbook."))
    read_sheet <- function(s) tryCatch(
      as.matrix(suppressMessages(readxl::read_excel(path, sheet = s, col_names = FALSE, col_types = "text"))),
      error = function(e) NULL)
    found <- NULL
    for (s in sheets) {
      m <- read_sheet(s)
      if (is.null(m) || nrow(m) < 2) next
      h <- find_header(m)
      if (!is.na(h)) { found <- list(m = m, hr = h, sheet = s); break }
    }
    if (is.null(found)) for (s in sheets) {
      m <- read_sheet(s)
      if (!is.null(m) && nrow(m) >= 2) { found <- list(m = m, hr = 1L, sheet = s); break }
    }
    if (is.null(found)) return(list(error = "Couldn't find any data rows in that workbook."))
    m <- found$m; hr <- found$hr; sheet <- found$sheet
    hdr_raw <- as.character(m[hr, ])
    hdr_blank <- is.na(hdr_raw) | !nzchar(trimws(hdr_raw))
    hdr <- ifelse(hdr_blank, paste0("Column ", seq_along(hdr_raw)), trimws(hdr_raw))
    body <- integer()
    if (hr < nrow(m)) for (r in (hr + 1):nrow(m)) {
      first <- m[r, 1]
      if (!is.na(first) && grepl("^\\s*total", first, ignore.case = TRUE)) break
      if (all(is.na(m[r, ]) | !nzchar(trimws(m[r, ])))) next
      body <- c(body, r)
    }
    if (!length(body)) return(list(error = "Found the header row but no item lines under it."))
    col_has <- vapply(seq_len(ncol(m)), function(j) any(!is.na(m[body, j]) & nzchar(trimws(m[body, j]))), logical(1))
    cols <- which(!hdr_blank | col_has)
    df <- as.data.frame(m[body, cols, drop = FALSE], stringsAsFactors = FALSE)
    names(df) <- make.unique(hdr[cols])
    rownum <- body
    qm <- quote_meta(m, hr)
    meta$quote_no <- qm$quote_no
    meta$expiry <- qm$expiry
    all_txt <- paste(stats::na.omit(as.vector(m)), collapse = " ")
    meta$distributor <- if (nzchar(fname_dist)) fname_dist else detect_distributor(all_txt)
  }

  auto <- auto_map(names(df))
  list(error = NULL, df = df, rownum = rownum, sheet = sheet, hr = hr, meta = meta, auto = auto,
       expiry = default_expiry(df, auto, meta),
       is_quote = hr > 1 || !is.na(meta$quote_no) || !is.na(meta$expiry))
}

# Validate every row of an imported sheet against the chosen mapping and the current database.
# opts: vendor (override, "" = none), valid (ISO date or NA), lead ("" = none), skip0 (logical)
stage_rows <- function(p, map, opts, existing) {
  df <- p$df
  n <- nrow(df)
  cols <- lapply(names(MAP_FIELDS), function(f) {
    cn <- map[[f]]
    if (is.null(cn) || !nzchar(cn) || !(cn %in% names(df))) NULL else df[[cn]]
  })
  names(cols) <- names(MAP_FIELDS)
  gv <- function(field, i) {
    v <- cols[[field]]
    if (is.null(v)) return(NA_character_)
    x <- v[i]
    if (is.na(x) || !nzchar(trimws(x))) NA_character_ else trimws(x)
  }
  same_name_desc <- nzchar(map$name) && identical(map$name, map$description)
  keep_price <- isTRUE(p$is_quote)
  ref <- if (keep_price) {
    trimws(paste(if (nzchar(p$meta$distributor)) p$meta$distributor else "Vendor", "quote",
                 if (!is.na(p$meta$quote_no)) p$meta$quote_no else ""))
  } else NA_character_

  status <- character(n); issue <- character(n); part_v <- character(n)
  price_v <- rep(NA_real_, n); lead_v <- character(n); lead_missing <- logical(n)
  is_new <- logical(n); keep_row <- rep(TRUE, n)
  recs <- vector("list", n)
  seen <- new.env(hash = TRUE, parent = emptyenv())
  skipped0 <- 0L

  for (i in seq_len(n)) {
    part <- gv("part_number", i)
    sellv <- num(gv("unit_price", i)); listv <- num(gv("list_price", i)); costv <- num(gv("cost_price", i))
    prices <- c(sellv, listv, costv)
    if (isTRUE(opts$skip0) && all(is.na(prices) | prices == 0)) {
      keep_row[i] <- FALSE
      skipped0 <- skipped0 + 1L
      next
    }
    price <- if (!is.na(sellv) && sellv > 0) sellv else if (!is.na(listv) && listv > 0) listv else costv
    mfr_raw <- gv("manufacturer", i)
    mfr <- norm_mfr(mfr_raw)
    row_vendor <- gv("vendor", i)
    vend <- if (nzchar(opts$vendor)) opts$vendor else if (!is.na(row_vendor)) row_vendor else if (is.na(mfr)) "" else mfr
    desc <- gv("description", i)
    nm <- if (same_name_desc) derive_name(desc, mfr_raw, part, gv("vendor_part", i)) else {
      x <- gv("name", i)
      if (is.na(x)) part else x
    }
    leadv <- gv("lead_time", i)
    av <- parse_avail(gv("avail", i))
    qty <- num(gv("stock_units", i))
    lead <- if (!is.na(leadv)) leadv else if (!is.na(av$lead)) av$lead else if (nzchar(opts$lead)) opts$lead else NA_character_
    units <- if (!is.na(qty)) qty else av$units
    vraw <- norm_date(gv("price_valid_until", i))
    valid <- if (!is.na(vraw)) vraw else opts$valid

    part_v[i] <- if (is.na(part)) "" else part
    price_v[i] <- price
    lead_v[i] <- if (is.na(lead)) "Missing" else lead
    lead_missing[i] <- is.na(lead)

    b <- build_rec(part = part, name = nm, mfr = mfr, vendor = vend, price = price, cost = costv,
                   lead = lead, units = units, moq = gv("moq", i), valid = valid,
                   notes = compose_notes(gv("notes", i), gv("rebate", i), gv("spa", i)),
                   lprice = listv, avail = av$text, vpart = gv("vendor_part", i), qref = ref,
                   category = gv("category", i), desc = desc)
    if (!is.null(b$err)) {
      status[i] <- "Error"; issue[i] <- b$err
      next
    }
    r <- b$rec
    key <- paste(r$part_number, r$vendor, sep = "\r")
    if (!is.null(seen[[key]])) {
      status[i] <- "Error"
      issue[i] <- sprintf("Duplicate of row %d (same part # and vendor).", seen[[key]])
      next
    }
    seen[[key]] <- p$rownum[i]

    warns <- character()
    idx <- match(key, existing$key)
    is_new[i] <- is.na(idx)
    if (!is.na(idx)) {
      old <- existing[idx, ]
      follow <- is.na(old$list_price) || isTRUE(old$unit_price == old$list_price)
      eff <- if (!keep_price || follow) r$unit_price else old$unit_price
      if (!is.na(old$unit_price) && old$unit_price > 0 && abs(eff - old$unit_price) / old$unit_price >= 0.10)
        warns <- c(warns, sprintf("Price %s %.1f%% vs current %s",
                                  if (eff > old$unit_price) "up" else "down",
                                  abs(eff - old$unit_price) / old$unit_price * 100,
                                  fmt_money(old$unit_price, r$currency)))
      old_hi <- if (isTRUE(old$in_stock == 1)) 0 else old$lead_max_wk
      new_hi <- if (isTRUE(r$in_stock == 1)) 0 else r$lead_max_wk
      if (!is.na(old_hi) && !is.na(new_hi) && new_hi - old_hi >= 2)
        warns <- c(warns, paste0("Lead time up from ",
                                 lead_label(old$lead_min_wk, old$lead_max_wk, old$in_stock, dash = "–")))
    }
    if (!is.na(r$cost_price) && r$unit_price < r$cost_price)
      warns <- c(warns, paste0("Sell price below cost (", fmt_money(r$cost_price, r$currency), ")"))
    if (!is.na(r$price_valid_until) && as.Date(r$price_valid_until) < Sys.Date())
      warns <- c(warns, "Price valid until date has already passed")
    if (is.na(r$lead_min_wk) && r$in_stock == 0 && blank(r$availability))
      warns <- c(warns, "No lead time given")
    lead_v[i] <- lead_label(r$lead_min_wk, r$lead_max_wk, r$in_stock, avail = r$availability)
    lead_missing[i] <- is.na(r$lead_min_wk) && r$in_stock == 0 && blank(r$availability)
    if (lead_missing[i]) lead_v[i] <- "Missing"
    status[i] <- if (length(warns)) "Warning" else "Ready"
    issue[i] <- paste(warns, collapse = "; ")
    recs[i] <- list(r)
  }

  idx <- which(keep_row)
  list(
    tbl = data.frame(row = p$rownum[idx], status = status[idx], part = part_v[idx], price = price_v[idx],
                     lead = lead_v[idx], lead_missing = lead_missing[idx], issue = issue[idx],
                     stringsAsFactors = FALSE),
    recs = recs[idx], is_new = is_new[idx], skipped0 = skipped0)
}

# ---------------------------------------------------------------------- UI --

icon_layers <- HTML('<svg width="20" height="20" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><polygon points="12 2 2 7 12 12 22 7 12 2"/><polyline points="2 17 12 22 22 17"/><polyline points="2 12 12 17 22 12"/></svg>')
icon_search <- HTML('<svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><circle cx="11" cy="11" r="7"/><line x1="21" y1="21" x2="16.65" y2="16.65"/></svg>')

css_base <- "
*{box-sizing:border-box}
body{margin:0;background:#f3f4f6;color:#111827;font-family:'Inter','Segoe UI',-apple-system,'DejaVu Sans',Arial,sans-serif;font-size:14px}
.container-fluid{padding:0!important}
.topbar{background:#111c2b;height:58px;display:flex;align-items:center;padding:0 80px;gap:8px}
.brand{display:flex;align-items:center;gap:10px;color:#fff;font-weight:700;font-size:16px;margin-right:12px}
.navlink{color:#c9d1dc;font-size:14px;padding:9px 16px;border-radius:6px;cursor:pointer;text-decoration:none!important;display:inline-block}
.navlink:hover{color:#fff}
.navlink.active{background:#27364a;color:#fff}
.page{max-width:1440px;margin:0 auto;padding:30px 80px 48px}
h1.title{font-size:28px;font-weight:800;margin:0 0 6px;letter-spacing:-.3px}
.sub{color:#4b5563;font-size:15px;margin:0 0 22px}
.lbl{font-weight:700;font-size:13px;margin-bottom:7px;display:block}
.search-wrap{position:relative;max-width:710px}
.search-wrap svg{position:absolute;left:16px;top:50%;transform:translateY(-50%);color:#4b5563;pointer-events:none}
.search-wrap .form-group{margin:0}
.search-wrap input.form-control{height:48px;padding:0 16px 0 44px;font-size:16px;border:1px solid #cfd5dd;border-radius:6px;box-shadow:none;background:#fff;width:100%}
.search-wrap input.form-control:focus{border-color:#1d4ed8;box-shadow:0 0 0 3px rgba(29,78,216,.15)}
.filters{display:flex;align-items:center;gap:10px;margin:22px 0 14px}
.filters .flabel{color:#4b5563;font-size:13px;margin-right:2px}
.pill{border:1px solid #cfd5dd;background:#fff;color:#111827;border-radius:999px;height:40px;padding:0 20px;font-size:14px;cursor:pointer}
.pill:hover{border-color:#9aa4b2}
.pill.active{background:#111c2b;border-color:#111c2b;color:#fff;font-weight:600}
.count{margin-left:auto;color:#4b5563;font-size:13px}
.layout{display:grid;grid-template-columns:minmax(0,1fr) 318px;gap:24px;align-items:start}
.card{background:#fff;border:1px solid #d9dee5;border-radius:8px}
.tablecard{overflow:hidden}
table.items{width:100%;border-collapse:collapse;table-layout:fixed}
table.items th{font-size:11.5px;letter-spacing:.7px;text-transform:uppercase;color:#374151;font-weight:700;text-align:left;padding:14px 8px;background:#f9fafb;border-bottom:1px solid #d9dee5;white-space:nowrap}
table.items th:first-child,table.items td:first-child{padding-left:18px}
table.items td{padding:10px 8px;height:60.5px;border-bottom:1px solid #e5e7eb;vertical-align:middle;line-height:1.25}
table.items tbody tr:last-child td{border-bottom:none}
table.items tbody tr{cursor:pointer}
table.items tbody tr:hover{background:#f5f8fe}
table.items tbody tr.sel{background:#e3ecfb}
.right{text-align:right!important}
.c-item{white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
.c-part{overflow:hidden;text-overflow:ellipsis}
.plink{font-family:ui-monospace,'SFMono-Regular',Menlo,Consolas,'DejaVu Sans Mono',monospace;font-size:12px;font-weight:700;color:#1d4ed8;text-decoration:underline;word-break:break-all}
.mono{font-family:ui-monospace,'SFMono-Regular',Menlo,Consolas,'DejaVu Sans Mono',monospace}
.c-price{font-family:ui-monospace,Menlo,Consolas,'DejaVu Sans Mono',monospace;font-size:13px;text-align:right}
.c-upd{color:#374151}
.badge-l{display:inline-block;border-radius:6px;padding:3px 9px;font-size:12px;font-weight:700;white-space:nowrap}
.badge-l.stock{background:#dbe7fd;color:#1d4ed8}
.badge-l.short{background:#e8eaee;color:#374151}
.badge-l.long{background:#fde8cd;color:#b45309}
.empty{padding:48px 20px;text-align:center;color:#6b7280}
.panel{padding:22px 22px 24px}
.panel .pn{font-family:ui-monospace,Menlo,Consolas,'DejaVu Sans Mono',monospace;font-size:12px;color:#374151;margin-bottom:6px;word-break:break-all}
.panel h2{font-size:20px;font-weight:800;line-height:1.2;margin:0 0 6px;letter-spacing:-.2px}
.panel .mfr{color:#4b5563;font-size:13px}
.tiles{display:grid;grid-template-columns:1fr 1fr;gap:12px;margin:18px 0 20px}
.tile{background:#f3f4f6;border:1px solid #e5e7eb;border-radius:8px;padding:14px 14px 12px}
.tile .tl{font-size:11.5px;letter-spacing:.7px;text-transform:uppercase;color:#374151;font-weight:700;margin-bottom:6px}
.tile .tv{font-size:23px;font-weight:800;line-height:1.15}
.tile .tv.mono{font-size:22px}
.tile .ts{font-size:12px;color:#4b5563;margin-top:5px}
.kv{display:flex;justify-content:space-between;gap:12px;padding:5px 0;font-size:13.5px}
.kv span:first-child{color:#374151}
.kv span:last-child{font-weight:500;text-align:right}
.kv .expired{color:#b91c1c;font-weight:600}
.btnrow{display:flex;gap:10px;margin-top:18px}
.bx{border-radius:6px;height:40px;padding:0 14px;font-size:14px;font-weight:700;cursor:pointer;border:1px solid #cfd5dd;background:#fff;color:#111827}
.bx:hover{background:#f3f4f6}
.bx.primary{background:#1d4ed8;border-color:#1d4ed8;color:#fff}
.bx.primary:hover{background:#1e40af}
.formcard{padding:26px;max-width:860px}
.fgrid{display:grid;grid-template-columns:1fr 1fr;gap:4px 20px}
.fgrid .full{grid-column:1 / -1}
.formcard label{font-weight:700;font-size:13px}
.formcard .form-control{border-radius:6px;box-shadow:none;border-color:#cfd5dd;height:38px}
.formcard textarea.form-control{height:auto}
h3.sect{font-size:17px;font-weight:800;margin:0 0 8px}
.hint{color:#6b7280;font-size:12px;margin:-6px 0 12px}
.msg{margin:14px 0;color:#374151}
.msg.err{color:#b91c1c}
.msg.warn{color:#92400e}
.prevwrap{overflow-x:auto;margin:10px 0 16px}
table.prev{width:100%;border-collapse:collapse;font-size:13px}
table.prev th{text-align:left;font-size:11.5px;text-transform:uppercase;letter-spacing:.6px;color:#374151;padding:8px;border-bottom:1px solid #d9dee5;white-space:nowrap}
table.prev td{padding:8px;border-bottom:1px solid #eef0f3;vertical-align:top}
table.prev td.n{text-align:right;font-family:ui-monospace,Menlo,Consolas,'DejaVu Sans Mono',monospace;white-space:nowrap}
.modal-content{border-radius:10px}
.modal-title{font-weight:800}
table.detail{width:100%}
table.detail td{padding:7px 0;border-bottom:1px solid #eef0f3;vertical-align:top}
table.detail td:first-child{color:#4b5563;width:40%}
table.detail td.pre{white-space:pre-wrap}
@media(max-width:1000px){.layout{grid-template-columns:1fr}.page,.topbar{padding-left:20px;padding-right:20px}.fgrid{grid-template-columns:1fr}}
"

svg_icon <- function(body, size = 16) {
  HTML(sprintf('<svg width="%d" height="%d" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round">%s</svg>',
               as.integer(size), as.integer(size), body))
}
icon_file <- svg_icon('<path d="M14 2H6a2 2 0 0 0-2 2v16a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V8z"/><polyline points="14 2 14 8 20 8"/>', 18)
icon_upload <- svg_icon('<path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"/><polyline points="17 8 12 3 7 8"/><line x1="12" y1="3" x2="12" y2="15"/>', 22)
icon_download <- svg_icon('<path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"/><polyline points="7 10 12 15 17 10"/><line x1="12" y1="15" x2="12" y2="3"/>', 15)
icon_edit <- svg_icon('<path d="M12 20h9"/><path d="M16.5 3.5a2.1 2.1 0 0 1 3 3L7 19l-4 1 1-4z"/>', 14)
icon_check <- svg_icon('<polyline points="20 6 9 17 4 12"/>', 14)

css_extra <- "
a.bx,label.bx{display:inline-flex;align-items:center;gap:8px;text-decoration:none!important;color:#111827;line-height:1;margin:0}
a.bx.primary,label.bx.primary{color:#fff}
.bx.disabled,.bx:disabled{opacity:.5;cursor:not-allowed}
.bx.linkish{border-color:transparent;background:transparent;color:#374151;font-weight:600}
.badge-s{display:inline-block;border-radius:6px;padding:3px 9px;font-size:12px;font-weight:700;white-space:nowrap}
.badge-s.ok{background:#dcfce7;color:#166534}
.badge-s.bad{background:#fee2e2;color:#991b1b}
.badge-s.draft{background:#e8eaee;color:#374151}
.dtag{display:inline-block;margin-left:6px;border-radius:4px;padding:1px 6px;font-size:10.5px;font-weight:700;background:#e8eaee;color:#374151;text-transform:uppercase;letter-spacing:.4px}
.muted{color:#6b7280}
.crumbs{font-size:13px;color:#4b5563;margin-bottom:8px}
.crumblink{color:#1d4ed8;text-decoration:underline;cursor:pointer}
.dhead{display:flex;justify-content:space-between;align-items:flex-end;gap:20px;margin-bottom:18px}
.dhead .pn{font-family:ui-monospace,Menlo,Consolas,'DejaVu Sans Mono',monospace;font-size:12px;color:#374151;margin-bottom:4px}
.dhead h1.title{margin:0 0 8px}
.dmeta{display:flex;align-items:center;gap:8px;color:#4b5563;font-size:13px}
.dact{display:flex;gap:10px}
.tiles4{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:16px;margin-bottom:20px}
.tiles4 .tile{background:#fff;border:1px solid #d9dee5;padding:16px 18px}
.tiles4 .tile .tv{font-size:26px}
.dcol{display:flex;flex-direction:column;gap:20px;min-width:0}
.chead{display:flex;justify-content:space-between;align-items:center;padding:16px 18px 12px;font-weight:800;font-size:15px}
.chead .hint2{font-weight:400;font-size:12px;color:#6b7280}
table.dt{width:100%;border-collapse:collapse}
table.dt th{font-size:11.5px;letter-spacing:.7px;text-transform:uppercase;color:#374151;font-weight:700;text-align:left;padding:10px 18px;background:#f9fafb;border-top:1px solid #e5e7eb;border-bottom:1px solid #e5e7eb;white-space:nowrap}
table.dt td{padding:12px 18px;border-top:1px solid #eef0f3;font-size:13.5px;vertical-align:middle}
table.dt tbody tr:first-child td{border-top:none}
table.dt tr.sel td{background:#e3ecfb}
table.dt tr.click{cursor:pointer}
table.dt tr.click:hover td{background:#f5f8fe}
table.dt td.n{text-align:right;font-family:ui-monospace,Menlo,Consolas,'DejaVu Sans Mono',monospace;font-size:13px}
.pref{display:inline-block;background:#1d4ed8;color:#fff;border-radius:999px;padding:1px 8px;font-size:11px;font-weight:700;margin-left:8px}
.sidecard{padding:18px 20px}
.sidecard .ctitle{font-weight:800;font-size:15px;margin-bottom:10px;display:flex;justify-content:space-between;align-items:center}
.sidecard .kv{padding:4px 0}
.sidecard .desc{font-size:13.5px;color:#374151;white-space:pre-wrap}
.att{display:flex;align-items:center;gap:10px;border:1px solid #d9dee5;border-radius:6px;padding:10px 12px;margin-top:8px;color:#111827;text-decoration:none!important}
.att:hover{background:#f9fafb}
.att .attname{flex:1;font-size:13px;overflow:hidden;text-overflow:ellipsis;white-space:nowrap}
.atttag{font-size:11px;color:#6b7280}
.addlink{color:#1d4ed8;font-weight:700;font-size:13px;cursor:pointer;margin:0}
.addlayout{display:grid;grid-template-columns:minmax(0,760px) 300px;gap:24px;align-items:start}
fieldset.fsec{background:#fff;border:1px solid #d9dee5;border-radius:8px;padding:6px 20px 14px;margin:0 0 20px;min-width:0}
fieldset.fsec legend{font-size:14px;font-weight:800;width:auto;border:0;margin:0 0 6px;padding:0 6px}
.g2{display:grid;grid-template-columns:1fr 1fr;gap:0 16px}
.g4{display:grid;grid-template-columns:1.2fr 1fr 1fr .9fr;gap:0 16px}
.g4e{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:0 16px}
.fsec .form-group{margin-bottom:12px}
.fsec label.control-label{font-weight:700;font-size:12.5px;margin-bottom:5px}
.fsec .form-control,.fsec .selectize-input{border-radius:6px;box-shadow:none;border-color:#cfd5dd;min-height:38px}
.fsec .form-control{height:38px}
.fsec textarea.form-control{height:auto}
.fsec .selectize-input{padding:8px 12px}
#f_cost,#f_price{text-align:right;font-family:ui-monospace,Menlo,Consolas,'DejaVu Sans Mono',monospace}
.marginbox{background:#f3f4f6;border:1px solid #e5e7eb;border-radius:6px;height:38px;display:flex;align-items:center;padding:0 12px;font-family:ui-monospace,Menlo,Consolas,'DejaVu Sans Mono',monospace;font-size:13px;color:#374151}
.prefbox{padding-top:24px}
.prefbox .checkbox{margin:0}
.prefbox label{font-weight:600;font-size:12.5px}
.qbwrap{border:1px solid #e5e7eb;border-radius:8px;overflow:hidden;margin-bottom:10px}
.qbhead,.qbrow{display:grid;grid-template-columns:1fr 1fr 1.3fr 28px;gap:10px;align-items:center}
.qbhead{background:#f9fafb;padding:8px 12px;font-size:11px;letter-spacing:.6px;text-transform:uppercase;font-weight:700;color:#374151}
.qbrow{padding:8px 12px;border-top:1px solid #eef0f3}
.qbrow .form-group{margin:0}
.qbrow .form-group:nth-child(3) input{text-align:right;font-family:ui-monospace,Menlo,Consolas,'DejaVu Sans Mono',monospace}
.qbempty{padding:12px;border-top:1px solid #eef0f3;font-size:12.5px;color:#6b7280}
.qbx{border:0;background:none;font-size:20px;line-height:1;color:#6b7280;cursor:pointer}
.qbx:hover{color:#b91c1c}
.addbreak{border:1px solid #cfd5dd;background:#fff;color:#1d4ed8;font-weight:700;font-size:13px;border-radius:6px;height:34px;padding:0 12px;cursor:pointer}
.dropzone{display:block;border:1.5px dashed #b6bfcb;border-radius:8px;background:#fafbfc;text-align:center;padding:26px 20px;cursor:pointer;margin:0 0 14px;font-weight:400;color:#374151}
.dropzone.over{border-color:#1d4ed8;background:#eef3fd}
.dropzone .dz-title{font-weight:700;font-size:13.5px;margin-top:6px;color:#111827}
.dropzone .dz-sub{font-size:12px;color:#6b7280;margin-top:3px}
.dropzone.big{padding:64px 20px;background:#fff;border-radius:10px}
.dropzone.big .dz-title{font-size:16px}
.pend{display:flex;align-items:center;gap:10px;font-size:13px;margin:0 0 6px}
.pend .pname{flex:1;overflow:hidden;text-overflow:ellipsis;white-space:nowrap}
.pend a{color:#6b7280;cursor:pointer;text-decoration:none}
.formactions{display:flex;justify-content:flex-end;align-items:center;gap:10px;margin-top:4px}
.formactions .cancel{border:0;background:none;font-weight:700;font-size:14px;color:#374151;cursor:pointer;padding:0 10px}
.pvcard{padding:16px 18px}
.pvcard .pvtitle{font-size:11px;letter-spacing:.7px;text-transform:uppercase;font-weight:700;color:#374151;margin-bottom:10px}
.pvcard .pn{font-family:ui-monospace,Menlo,Consolas,'DejaVu Sans Mono',monospace;font-size:11.5px;color:#374151;margin-bottom:4px}
.pvcard .pvname{font-size:16px;font-weight:800;line-height:1.2;margin-bottom:3px}
.pvcard .mfr{color:#4b5563;font-size:12.5px;min-height:18px}
.pvtiles{display:grid;grid-template-columns:1fr 1fr;gap:10px;margin-top:12px}
.ptile{background:#f3f4f6;border:1px solid #e5e7eb;border-radius:8px;padding:9px 11px}
.ptile span{display:block;font-size:11px;color:#4b5563;margin-bottom:3px}
.ptile strong{font-size:14px;font-family:ui-monospace,Menlo,Consolas,'DejaVu Sans Mono',monospace}
.dupcard{background:#fff4e5;border:1px solid #f6d7a8;border-radius:8px;padding:14px 16px;margin-top:16px;font-size:12.5px;color:#7a4a05;line-height:1.45}
.dupcard b{display:block;margin-bottom:4px;color:#92400e}
.dupcard a{color:#92400e;text-decoration:underline;cursor:pointer}
.bulkhead{display:flex;justify-content:space-between;align-items:flex-start;gap:20px}
.stepper{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:14px;margin:0 0 20px}
.step{display:flex;align-items:center;gap:12px;background:#fff;border:1px solid #d9dee5;border-radius:10px;padding:12px 16px}
.step.active{border-color:#1d4ed8;background:#eef3fd;box-shadow:0 0 0 1px #1d4ed8 inset}
.step .sc{width:26px;height:26px;border-radius:50%;display:flex;align-items:center;justify-content:center;font-size:12px;font-weight:700;background:#fff;border:1.5px solid #b6bfcb;color:#4b5563;flex:none}
.step.done .sc{background:#111c2b;border-color:#111c2b;color:#fff}
.step.active .sc{background:#1d4ed8;border-color:#1d4ed8;color:#fff}
.step .st{font-weight:700;font-size:13.5px}
.step .ss{font-size:12px;color:#4b5563}
.filecard{display:flex;align-items:center;gap:14px;padding:14px 18px;margin-bottom:20px}
.filecard .fileico{color:#1d4ed8;display:flex}
.filecard .fname{font-weight:700}
.filecard .fsub{font-size:12px;color:#4b5563}
.filecard .bx{margin-left:auto}
.mapcard{padding:18px 20px;margin-bottom:20px}
.maphead{display:flex;justify-content:space-between;align-items:center;margin-bottom:12px;font-weight:800;font-size:15px}
.maphead a{font-size:13px;color:#1d4ed8;font-weight:700;cursor:pointer;text-decoration:none}
.mapgrid{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:10px 28px}
.mapcell{display:flex;align-items:center;gap:10px;font-size:12.5px;min-width:0}
.mapcell .mfrom{color:#4b5563;font-family:ui-monospace,Menlo,Consolas,'DejaVu Sans Mono',monospace;overflow:hidden;text-overflow:ellipsis;white-space:nowrap;max-width:45%}
.mapcell .marrow{color:#9aa4b2}
.mapcell .mto{font-weight:700}
.mapeditor{border-top:1px solid #e5e7eb;margin-top:16px;padding-top:16px}
.mapeditor .form-group{margin-bottom:10px}
.mapeditor label.control-label{font-weight:700;font-size:12.5px}
.mapeditor .g3{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:0 20px}
.mapeditor h4{font-size:13px;font-weight:800;margin:14px 0 8px}
.prevcard .phead{display:flex;justify-content:space-between;align-items:center;padding:16px 18px}
.prevcard .ptitle{font-weight:800;font-size:15px}
.pills2{display:flex;gap:8px}
.pill.sm{height:30px;padding:0 14px;font-size:12.5px}
.prevcard .pfoot{padding:12px 18px;font-size:12.5px;color:#4b5563;border-top:1px solid #e5e7eb}
.prevcard .pfoot a{color:#1d4ed8;cursor:pointer;font-weight:700}
.chip{display:inline-block;border-radius:999px;padding:3px 11px;font-size:11.5px;font-weight:700}
.chip.err{background:#7f1d1d;color:#fff}
.chip.warn{background:#fde8cd;color:#b45309}
.chip.ok{background:#dbe7fd;color:#1d4ed8}
.red{color:#b91c1c;font-weight:700}
.sumcard{padding:20px}
.sumcard .ctitle{font-weight:800;font-size:15px;margin-bottom:12px}
.sumbar{display:flex;justify-content:space-between;border-radius:6px;padding:10px 12px;font-size:13px;margin-bottom:8px}
.sumbar.ready{background:#dbe7fd;color:#1e3a8a}
.sumbar.warn{background:#fde8cd;color:#92400e}
.sumbar.err{background:#7f1d1d;color:#fff}
.sumbar b{font-weight:800}
.sumcard .kv{padding:4px 0}
.sumcard .checkbox{margin:12px 0 4px}
.sumcard .checkbox label{font-size:13px}
.sumcard .bx{width:100%;justify-content:center;margin-top:10px}
table.items tbody tr.draftrow td{color:#6b7280}
"

app_js <- "
Shiny.addCustomMessageHandler('copy', function(txt){
  if (navigator.clipboard && window.isSecureContext) { navigator.clipboard.writeText(txt); }
  else { var t=document.createElement('textarea'); t.value=txt; document.body.appendChild(t);
         t.select(); document.execCommand('copy'); document.body.removeChild(t); }
});
// Picking the same file twice in a row should still fire a change event.
document.addEventListener('click', function(e){
  if (e.target && e.target.type === 'file') { e.target.value = ''; }
}, true);
// Drag & drop onto a .dropzone label hands the files to its (hidden) file input.
function dzOf(e){ return (e.target && e.target.closest) ? e.target.closest('.dropzone') : null; }
['dragenter','dragover'].forEach(function(ev){
  document.addEventListener(ev, function(e){ var z = dzOf(e); if (z) { e.preventDefault(); z.classList.add('over'); } });
});
document.addEventListener('dragleave', function(e){ var z = dzOf(e); if (z) { z.classList.remove('over'); } });
document.addEventListener('drop', function(e){
  var z = dzOf(e); if (!z) return;
  e.preventDefault(); z.classList.remove('over');
  var inp = document.getElementById(z.getAttribute('data-for'));
  if (inp && e.dataTransfer && e.dataTransfer.files && e.dataTransfer.files.length) {
    inp.files = e.dataTransfer.files;
    inp.dispatchEvent(new Event('change', {bubbles: true}));
  }
});
"

css <- paste0(css_base, css_extra)

MAX_ROWS <- 200   # most rows the search table draws at once

tmpl_label <- if (HAVE_WRITEXL) "Download template (.xlsx)" else "Download template (.csv)"

# ================================================================ NetSuite --
# NetSuite -> SQLite sync. The app never calls NetSuite itself: a scheduled run of
# netsuite_sync.R (or ns_sync() in the console) writes NetSuite items into items.sqlite as
# rows with vendor "NetSuite", and the server refreshes when a sync changes data.
# Console: source("app.R"); ns_selftest(); ns_probe(c("952-000002")); ns_sync(dry_run = TRUE); ns_sync()
# Secrets live in .Renviron next to this file (never in code).

if (file.exists(".Renviron")) readRenviron(".Renviron")
suppressPackageStartupMessages({ library(httr2); library(jsonlite); library(openssl) })

# ------------------------------------------------------------------ config --
# All secrets come from .Renviron (see .Renviron.example), never from code.
ns_cfg <- function() {
  need <- c(account = "NS_ACCOUNT_ID", url = "NS_RESTLET_URL", script = "NS_SCRIPT_ID",
            deploy = "NS_DEPLOY_ID", ckey = "NS_CONSUMER_KEY", csecret = "NS_CONSUMER_SECRET",
            tkey = "NS_TOKEN_ID", tsecret = "NS_TOKEN_SECRET")
  cfg <- lapply(need, Sys.getenv)
  miss <- need[!nzchar(unlist(cfg))]
  if (length(miss)) stop("Missing in .Renviron: ", paste(miss, collapse = ", "), call. = FALSE)
  cfg$url       <- sub("\\?.*$", "", cfg$url)            # query string is added separately
  cfg$body_hash <- !identical(tolower(Sys.getenv("NS_BODY_HASH", "true")), "false")
  cfg$batch     <- max(1L, as.integer(Sys.getenv("NS_BATCH_SIZE", "50")))
  cfg$mode      <- tolower(Sys.getenv("NS_ITEM_MODE", "list"))   # "list" or "all"
  cfg$vendor    <- Sys.getenv("NS_VENDOR_LABEL", "NetSuite")
  cfg$lead_unit <- tolower(Sys.getenv("NS_LEAD_UNIT", "days"))   # NetSuite lead time is in days
  cfg$items_file <- Sys.getenv("NS_ITEM_LIST_FILE", "netsuite_items.txt")
  cfg
}

# --------------------------------------------------------- OAuth 1.0 (TBA) --
# RFC 3986 percent-encoding (only A-Z a-z 0-9 - . _ ~ stay as they are).
pct <- function(x) vapply(as.character(x), function(s) {
  b <- charToRaw(enc2utf8(s)); i <- as.integer(b)
  keep <- (i >= 48 & i <= 57) | (i >= 65 & i <= 90) | (i >= 97 & i <= 122) | i %in% c(45L, 46L, 95L, 126L)
  ch <- character(length(b))
  ch[keep] <- rawToChar(b[keep], multiple = TRUE)
  ch[!keep] <- sprintf("%%%02X", i[!keep])
  paste0(ch, collapse = "")
}, "", USE.NAMES = FALSE)

# Builds the Authorization header. A new nonce + timestamp is made for every request,
# which is why a header copied out of Postman stops working.
ns_auth_header <- function(cfg, method, url, query = list(), body = NULL,
                           nonce = NULL, timestamp = NULL) {
  oauth <- c(
    oauth_consumer_key     = cfg$ckey,
    oauth_token            = cfg$tkey,
    oauth_signature_method = "HMAC-SHA256",
    oauth_timestamp        = timestamp %||% as.character(as.integer(Sys.time())),
    oauth_nonce            = nonce %||% paste(sample(c(letters, LETTERS, 0:9), 24, TRUE), collapse = ""),
    oauth_version          = "1.0")
  # Postman collection has "includeBodyHash" on: hash of the exact JSON body that is sent
  if (isTRUE(cfg$body_hash) && !is.null(body))
    oauth["oauth_body_hash"] <- base64_encode(unclass(sha256(charToRaw(enc2utf8(body)))))
  params <- c(oauth, unlist(query))
  k <- pct(names(params)); v <- pct(params)
  o <- order(k, v, method = "radix")                    # byte order, as OAuth requires
  base <- paste(toupper(method), pct(url),
                pct(paste0(k[o], "=", v[o], collapse = "&")), sep = "&")
  key <- paste0(pct(cfg$csecret), "&", pct(cfg$tsecret))
  sig <- base64_encode(unclass(sha256(charToRaw(base), key = key)))
  hdr <- c(oauth, oauth_signature = sig)
  paste0('OAuth realm="', cfg$account, '",',
         paste0(names(hdr), '="', pct(hdr), '"', collapse = ","))
}

# Offline check against signatures computed with Python's oauthlib for the same inputs.
ns_selftest <- function() {
  cfg <- list(account = "11315770_SB1", ckey = "ck-123", csecret = "cs/secret+1",
              tkey = "tk-456", tsecret = "ts=secret&2", body_hash = TRUE)
  url <- "https://11315770-sb1.restlets.api.netsuite.com/app/site/hosting/restlet.nl"
  q <- list(script = "1847", deploy = "1")
  body <- '{"itemNumbers":["USW-48-POE","952-000002"]}'
  sig_of <- function(h) URLdecode(sub('.*oauth_signature="([^"]+)".*', "\\1", h))
  a <- sig_of(ns_auth_header(cfg, "POST", url, q, body, "abcDEF123", "1761836400"))
  cfg$body_hash <- FALSE
  b <- sig_of(ns_auth_header(cfg, "POST", url, q, body, "abcDEF123", "1761836400"))
  ok <- c(with_body_hash    = a == "VRTwb5sgGqR0ixJikl2/qw642oBeOq3Zkioma6PGO40=",
          without_body_hash = b == "HSV6ObowclxdUv8dXodihGCW9K9IvgVxtvJTpr+iiGc=")
  print(ok)
  if (all(ok)) message("Signing works. Next: ns_probe(c('USW-48-POE','952-000002'))")
  invisible(all(ok))
}

# ------------------------------------------------------------- API call --
# POST {"itemNumbers": [...]} to the RESTlet. Returns the parsed JSON.
ns_call <- function(item_numbers, cfg = ns_cfg(), tries = 3, page = NULL) {
  req_body <- list(itemNumbers = as.character(item_numbers))
  if (!is.null(page)) req_body$page <- unbox(as.integer(page))
  body <- as.character(toJSON(req_body))
  q <- list(script = cfg$script, deploy = cfg$deploy)
  for (t in seq_len(tries)) {
    # a fresh header each try: NetSuite rejects a nonce it has already seen
    resp <- request(cfg$url) |>
      req_url_query(!!!q) |>
      req_headers(Authorization = ns_auth_header(cfg, "POST", cfg$url, q, body),
                  Accept = "application/json") |>
      req_body_raw(body, type = "application/json") |>
      req_timeout(120) |>
      req_error(is_error = function(r) FALSE) |>
      req_perform()
    st <- resp_status(resp)
    if (st %in% c(429, 500, 502, 503, 504) && t < tries) { Sys.sleep(10 * t); next }
    txt <- if (resp_has_body(resp)) resp_body_string(resp) else ""
    if (st >= 400) {
      hint <- if (st == 401) " (check the token/consumer secrets, the account ID/realm and that the token's role can run this RESTlet)" else ""
      stop(sprintf("NetSuite returned HTTP %d%s: %s", st, hint, substr(txt, 1, 400)), call. = FALSE)
    }
    out <- if (nzchar(txt)) fromJSON(txt, simplifyVector = FALSE) else list()
    # RESTlets sometimes return the JSON as a string
    if (is.character(out) && length(out) == 1 && grepl("^\\s*[\\[{]", out))
      out <- fromJSON(out, simplifyVector = FALSE)
    return(out)
  }
}

# ------------------------------------------------------- reply -> records --
# Finds the list of item records whatever shape the RESTlet answers in.
ns_records <- function(x) {
  if (!is.list(x) || !length(x)) return(list())
  if (!is.null(names(x))) {
    err <- x[["error"]]
    # every requested item missing -> RESTlet answers success:false / ITEM_NOT_FOUND: no records, not a failure
    if (is.list(err) && identical(err[["code"]], "ITEM_NOT_FOUND")) return(list())
    if (!is.null(err) && !isFALSE(err))
      stop("NetSuite error: ", if (is.list(err)) paste(unlist(err), collapse = " - ") else err, call. = FALSE)
    for (k in c("items", "data", "results", "records", "result"))
      if (is.list(x[[k]])) return(ns_records(x[[k]]))
    if (all(vapply(x, function(v) is.list(v) && !is.null(names(v)), logical(1))))
      return(unname(Map(function(r, k) { r[["_key"]] <- k; r }, x, names(x))))  # {"PART-1": {...}, ...}
    return(list(x))                                                             # one record
  }
  Filter(function(r) is.list(r) && !is.null(names(r)), x)                       # [ {...}, {...} ]
}

ns_scalar <- function(v) {
  if (is.null(v) || length(v) == 0) return(NA_character_)
  if (is.list(v)) {   # NetSuite list fields look like {"value": "12", "text": "Ubiquiti"}
    for (k in c("text", "refName", "name", "value", "id"))
      if (!is.null(v[[k]]) && !is.list(v[[k]]) && length(v[[k]])) return(as.character(v[[k]])[1])
    return(NA_character_)
  }
  as.character(v)[1]
}

# One record -> flat named character vector, nested keys joined with "_".
ns_flat <- function(r) {
  out <- character()
  walk <- function(x, prefix) {
    nm <- names(x); if (is.null(nm)) nm <- as.character(seq_along(x))
    for (i in seq_along(x)) {
      v <- x[[i]]; key <- if (nzchar(prefix)) paste0(prefix, "_", nm[i]) else nm[i]
      is_ref <- is.list(v) && any(c("text", "refName", "value") %in% names(v))
      if (is.list(v) && length(v) && !is_ref) walk(v, key) else out[[key]] <<- ns_scalar(v)
    }
  }
  walk(r, "")
  out
}

# NetSuite field name -> app field. Names are compared lower-case with punctuation removed,
# exact matches first (in this order), then names that END with the word (nested fields,
# only for words of 6+ letters).
# If the probe shows a field under another name, add it to the right line.
NS_FIELDS <- list(
  # ByteBridge RESTlet 1847 returns the part number as "itemName" (with price + currency only)
  part_number  = c("itemnumber", "itemname", "itemid", "partnumber", "item", "sku", "key"),
  name         = c("displayname", "itemname", "name", "salesdescription", "purchasedescription"),
  description  = c("description", "salesdescription", "purchasedescription", "storedescription", "detaileddescription"),
  manufacturer = c("manufacturer", "manufacturername", "brand", "mfr", "mfg"),
  mfr_part     = c("mpn", "manufacturerpartnumber", "mfrpartnumber", "mfgpartnumber"),
  vendor_part  = c("vendorpartnumber", "vendorcode", "vendoritemnumber", "vendorsku"),
  unit_price   = c("baseprice", "price", "salesprice", "unitprice", "sellprice", "onlineprice"),
  list_price   = c("listprice", "msrp"),
  cost_price   = c("cost", "purchaseprice", "lastpurchaseprice", "averagecost", "standardcost", "vendorcost", "unitcost"),
  qty          = c("quantityavailable", "qtyavailable", "availablequantity", "available", "quantityonhand", "qtyonhand", "onhand"),
  lead         = c("leadtime", "leadtimedays", "purchaseleadtime", "leadtimeweeks"),
  pref_vendor  = c("preferredvendor", "vendorname", "vendor"),
  currency     = c("currency", "currencycode", "currencysymbol"),
  category     = c("category", "class", "itemcategory"),
  moq          = c("minimumquantity", "moq", "minimumorderquantity", "minqty"),
  internal_id  = c("internalid", "id"))

ns_pick <- function(flat, field) {
  if (!length(flat)) return(NA_character_)
  keys <- norm_hdr(names(flat)); val <- unname(flat)
  ok <- !is.na(val) & nzchar(trimws(val))
  for (p in NS_FIELDS[[field]]) { w <- which(keys == p & ok); if (length(w)) return(trimws(val[w[1]])) }
  # suffix match only for specific names, so "name" can't pick up "vendorname"
  for (p in NS_FIELDS[[field]][nchar(NS_FIELDS[[field]]) >= 6]) {
    w <- which(endsWith(keys, p) & ok); if (length(w)) return(trimws(val[w[1]]))
  }
  NA_character_
}

# One NetSuite record -> list(rec=) ready for save_item(), or list(err=, part=)
ns_to_rec <- function(r, cfg) {
  f <- ns_flat(r)
  g <- function(x) ns_pick(f, x)
  part <- g("part_number")
  sell <- num(g("unit_price")); lst <- num(g("list_price")); cost <- num(g("cost_price"))
  price <- if (!is.na(sell)) sell else if (!is.na(lst)) lst else cost
  if (is.na(price)) return(list(err = "No price in the NetSuite reply", part = part))
  # a $0 invoice price (bundled / free items) would show up as the "cheapest" vendor
  if (price <= 0) return(list(err = "NetSuite invoice price is 0", part = part))
  qty <- num(g("qty"))
  # lead time: text like "1-2 weeks" is used as is; a bare number is converted from NS_LEAD_UNIT;
  # anything else ("Drop ship") is kept as availability text
  ld_txt <- g("lead"); avail <- NA
  if (!is.na(ld_txt) && grepl("^[0-9.]+$", ld_txt)) {
    ld <- num(ld_txt)
    wk <- if (cfg$lead_unit == "weeks") ceiling(ld) else ceiling(ld / 7)
    ld_txt <- as.character(max(wk, 0))
  } else if (!is.na(ld_txt)) {
    pl <- parse_lead(ld_txt)
    if (is.null(pl) || lead_invalid(pl)) { avail <- ld_txt; ld_txt <- NA }
  }
  lead <- if (!is.na(qty) && qty > 0) "in stock" else ld_txt
  pv <- g("pref_vendor"); iid <- g("internal_id")
  cur <- toupper(g("currency"))
  cur <- if (!is.na(cur) && grepl("^[A-Z]{3}$", cur)) cur else "USD"
  # cost in a different currency than the price would give a wrong margin: leave it out
  ccur <- toupper(unname(f[norm_hdr(names(f)) == "costcurrency"][1]))
  if (!is.na(cost) && length(ccur) && !is.na(ccur) && nzchar(ccur) && ccur != cur) cost <- NA
  nm <- g("name"); if (is.na(nm)) nm <- part
  b <- build_rec(part = part, name = nm, mfr = g("manufacturer"), vendor = cfg$vendor,
                 price = price, cost = cost, lead = lead, units = qty, moq = g("moq"), avail = avail,
                 lprice = lst, vpart = g("vendor_part"), mfrpart = g("mfr_part"),
                 qref = if (is.na(iid)) "NetSuite" else paste("NetSuite item", iid),
                 notes = if (is.na(pv)) NA else paste("Preferred vendor in NetSuite:", pv),
                 category = g("category"), desc = g("description"), currency = cur,
                 sstatus = if (!is.na(qty) && qty > 0) "In stock" else NA)
  if (!is.null(b$err)) return(list(err = b$err, part = part))
  b
}

# --------------------------------------------------------------- probe --
# Shows exactly what NetSuite sends back and how each record would be mapped. Writes nothing.
ns_probe <- function(item_numbers = c("USW-48-POE", "952-000002")) {
  cfg <- ns_cfg()
  out <- ns_call(item_numbers, cfg)
  cat("---- Raw reply ----\n"); cat(toJSON(out, auto_unbox = TRUE, pretty = TRUE), "\n")
  recs <- ns_records(out)
  cat(sprintf("\n---- %d record(s) found ----\n", length(recs)))
  for (r in recs) {
    f <- ns_flat(r)
    m <- vapply(names(NS_FIELDS), function(x) ns_pick(f, x), "")
    print(data.frame(app_field = names(m), from_netsuite = unname(m)), row.names = FALSE)
    x <- ns_to_rec(r, cfg)
    cat(if (!is.null(x$err)) paste("  -> would SKIP:", x$err) else "  -> OK, would import", "\n\n")
  }
  invisible(out)
}

# ---------------------------------------------------------------- sync --
NS_LOG_SQL <- "
CREATE TABLE IF NOT EXISTS sync_log (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  source TEXT, started_at TEXT, finished_at TEXT, status TEXT,
  requested INTEGER, returned INTEGER, new_items INTEGER, changed INTEGER,
  unchanged INTEGER, skipped INTEGER, message TEXT)"

# "all" mode: request every page of the catalog (pages start at 0).
ns_fetch_all <- function(cfg, verbose = TRUE) {
  recs <- list(); pg <- 0L
  repeat {
    out <- ns_call(character(), cfg, page = pg)
    got <- if (is.null(out$page)) pg else as.integer(out$page)
    if (got != pg) stop("NetSuite ignored the page number (asked for ", pg, ", got ", got, ").", call. = FALSE)
    recs <- c(recs, ns_records(out))
    if (verbose) message(sprintf("  page %d of %s: %d items so far", pg + 1, out$totalPages %||% "?", length(recs)))
    if (!isTRUE(out$hasMore)) break
    pg <- pg + 1L
    if (!is.null(out$totalPages) && pg >= out$totalPages) break
  }
  recs
}

ns_item_numbers <- function(con, cfg) {
  extra <- if (file.exists(cfg$items_file)) trimws(readLines(cfg$items_file, warn = FALSE)) else character()
  extra <- extra[nzchar(extra) & !startsWith(extra, "#")]
  # every part number already in the app (quotes, manual entries) is looked up too
  db <- dbGetQuery(con, "SELECT DISTINCT part_number FROM items WHERE status <> 'draft'")$part_number
  unique(c(extra, db))
}

# The RESTlet sends only part number + price + currency. Take the item name, manufacturer,
# description, category and mfr part # from the newest quote/manual row for the same part.
ns_fill_from_quotes <- function(con, rec) {
  q <- dbGetQuery(con, "SELECT name, manufacturer, description, category, mfr_part FROM items
                        WHERE part_number = ? AND vendor <> ? ORDER BY updated_at DESC, id DESC LIMIT 1",
                  params = list(rec$part_number, rec$vendor))
  if (nrow(q)) {
    if (identical(rec$name, rec$part_number) && !blank(q$name)) rec$name <- q$name
    for (f in c("manufacturer", "description", "category", "mfr_part"))
      if (blank(rec[[f]]) && !blank(q[[f]])) rec[[f]] <- q[[f]]
  }
  # no quote names it: short name from NetSuite's description, as vendor quote imports do
  if (identical(rec$name, rec$part_number) && !blank(rec$description))
    rec$name <- derive_name(rec$description, rec$manufacturer, rec$part_number)
  rec
}

ns_differs <- function(old, r) {
  if (is.null(old) || !nrow(old)) return(TRUE)
  d <- function(a, b) {
    if (is.na(a) && is.na(b)) FALSE
    else if (is.na(a) || is.na(b)) TRUE
    else if (is.numeric(a) || is.numeric(b)) !eqn(as.numeric(a), as.numeric(b))
    else !identical(as.character(a), as.character(b))
  }
  always <- c("name", "unit_price", "cost_price", "lead_min_wk", "lead_max_wk", "in_stock",
              "stock_units", "currency", "status")
  if_sent <- c("list_price", "manufacturer", "description", "mfr_part", "vendor_part",
               "category", "moq", "notes", "quote_ref", "stock_status")  # kept when NetSuite sends nothing
  any(vapply(always, function(f) d(old[[f]][1], r[[f]]), logical(1))) ||
    any(vapply(if_sent, function(f) !is.na(r[[f]]) && d(old[[f]][1], r[[f]]), logical(1)))
}

# Pull everything from NetSuite and write the changes. Every run is logged in sync_log,
# including runs where nothing changed (updated_at / history only move when data changes).
ns_sync <- function(dry_run = FALSE, verbose = TRUE) {
  started <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  lg <- list(requested = 0L, returned = 0L, new_items = 0L, changed = 0L, unchanged = 0L,
             skipped = 0L, status = "ok", message = "")
  con <- dbConnect(SQLite(), DB_PATH)
  on.exit(dbDisconnect(con))
  dbExecute(con, "PRAGMA busy_timeout = 15000")
  # WAL lets the app keep reading while the sync writes (keep the database on a local disk)
  if (!identical(tolower(Sys.getenv("NS_WAL", "true")), "false"))
    invisible(dbGetQuery(con, "PRAGMA journal_mode = WAL"))
  dbExecute(con, NS_LOG_SQL)
  problems <- character()
  preview <- NULL

  tryCatch({
    cfg <- ns_cfg()
    nums <- if (cfg$mode == "all") character() else ns_item_numbers(con, cfg)
    if (cfg$mode != "all" && !length(nums))
      stop("No item numbers to look up: add some to ", cfg$items_file, " (one per line).", call. = FALSE)
    lg$requested <- length(nums)
    recs <- if (cfg$mode == "all") ns_fetch_all(cfg, verbose) else {
      r <- list()
      for (b in split(nums, ceiling(seq_along(nums) / cfg$batch))) r <- c(r, ns_records(ns_call(b, cfg)))
      r
    }
    lg$returned <- length(recs)

    todo <- list(); seen <- character()
    for (r in recs) {
      x <- ns_to_rec(r, cfg)
      if (!is.null(x$err)) {
        lg$skipped <- lg$skipped + 1L
        if (!is.na(x$part)) seen <- c(seen, x$part)   # returned (just skipped), so not "not returned"
        problems <- c(problems, sprintf("%s: %s", if (is.na(x$part)) "(no part #)" else x$part, x$err))
        next
      }
      rec <- x$rec
      if (rec$part_number %in% seen) next
      seen <- c(seen, rec$part_number)
      rec <- ns_fill_from_quotes(con, rec)
      old <- dbGetQuery(con, "SELECT * FROM items WHERE part_number = ? AND vendor = ?",
                        params = list(rec$part_number, rec$vendor))
      if (!nrow(old)) { lg$new_items <- lg$new_items + 1L; todo[[length(todo) + 1]] <- rec }
      else if (ns_differs(old, rec)) { lg$changed <- lg$changed + 1L; todo[[length(todo) + 1]] <- rec }
      else lg$unchanged <- lg$unchanged + 1L
    }
    preview <- if (length(todo)) do.call(rbind, lapply(todo, function(r)
      data.frame(part_number = r$part_number, name = r$name, sell = r$unit_price, cost = r$cost_price,
                 lead = lead_label(r$lead_min_wk, r$lead_max_wk, r$in_stock), stringsAsFactors = FALSE)))
    if (!dry_run && length(todo))
      dbWithTransaction(con, for (rec in todo) save_item(con, rec, source = "NetSuite"))
    if (length(nums)) {
      missing <- setdiff(nums, seen)
      if (length(missing)) problems <- c(problems, sprintf("%d item number(s) not returned by NetSuite", length(missing)))
    }
  }, error = function(e) { lg$status <<- "error"; lg$message <<- conditionMessage(e) })

  if (length(problems)) lg$message <- paste(c(lg$message[nzchar(lg$message)], head(problems, 20)), collapse = " | ")
  if (dry_run) lg$status <- paste(lg$status, "(dry run)")
  if (!dry_run)
    dbExecute(con, "INSERT INTO sync_log (source, started_at, finished_at, status, requested, returned,
                    new_items, changed, unchanged, skipped, message) VALUES (?,?,?,?,?,?,?,?,?,?,?)",
              params = list("NetSuite", started, format(Sys.time(), "%Y-%m-%d %H:%M:%S"), lg$status,
                            lg$requested, lg$returned, lg$new_items, lg$changed, lg$unchanged,
                            lg$skipped, lg$message))
  if (verbose) {
    cat(sprintf("[%s] NetSuite sync %s: %d requested, %d returned, %d new, %d changed, %d unchanged, %d skipped\n",
                started, lg$status, lg$requested, lg$returned, lg$new_items, lg$changed, lg$unchanged, lg$skipped))
    if (nzchar(lg$message)) cat("  ", lg$message, "\n")
    if (dry_run && !is.null(preview)) print(preview, row.names = FALSE)
  }
  invisible(c(lg, list(preview = preview)))
}

# Sync only when the last NetSuite run is older than `hours` (or there has never been one).
# Called when the app starts and every 15 min while it's open. Does nothing without credentials.
ns_sync_if_due <- function(hours = 24) {
  if (!nzchar(Sys.getenv("NS_TOKEN_SECRET"))) return(invisible(FALSE))
  last <- tryCatch(with_db(function(con) {
    if (!"sync_log" %in% dbListTables(con)) return(NA_character_)
    dbGetQuery(con, "SELECT MAX(started_at) AS t FROM sync_log WHERE source = 'NetSuite'")$t
  }), error = function(e) NA_character_)
  age <- if (is.na(last)) Inf else
    as.numeric(difftime(Sys.time(), as.POSIXct(last), units = "hours"))
  if (age < hours) return(invisible(FALSE))
  tryCatch(ns_sync(verbose = TRUE), error = function(e) message("NetSuite sync failed: ", conditionMessage(e)))
  invisible(TRUE)
}

# Last few sync runs, newest first.
ns_log <- function(n = 10) with_db(function(con) {
  if (!"sync_log" %in% dbListTables(con)) return(data.frame())
  dbGetQuery(con, "SELECT * FROM sync_log ORDER BY id DESC LIMIT ?", params = list(n))
})


# The page is built per signed-in user (auth.R decides who gets it)
user_avatar <- function(name, trade = NA, size = 28) {
  w <- strsplit(trimws(name %||% "?"), "\\s+")[[1]]
  div(class = "u-av", style = sprintf("width:%dpx;height:%dpx", size, size),
      toupper(paste(substr(head(w, 2), 1, 1), collapse = "")))
}
ui_for <- function(user, ticket) bootstrapPage(
  title = "Item Pricing",
  tags$head(tags$style(HTML(css)), tags$style(HTML(auth_css)), tags$script(HTML(app_js))),
  splash_ui(user),   # start-up splash (splash.R): a layer on top of the page that fades away once the app is ready
  auth_ticket_input(ticket),

  div(class = "topbar",
      div(class = "brand", icon_layers, "Item Pricing"),
      uiOutput("nav", inline = TRUE),
      auth_user_chip(user, user_avatar)),

  div(class = "page",
      tabsetPanel(id = "page", type = "hidden",

                  # ---------------------------------------------- 1. search & quick view
                  tabPanelBody("search",
                               h1(class = "title", "Find an item"),
                               p(class = "sub", "Search by part number, item name, manufacturer or vendor to see current pricing and lead time."),
                               tags$label(class = "lbl", `for` = "q", "Search items"),
                               div(class = "search-wrap", icon_search,
                                   textInput("q", NULL, value = "", width = "100%",
                                             placeholder = "e.g. NET-SW-48X, firewall, Supermicro")),
                               div(class = "filters",
                                   span(class = "flabel", "Lead time"),
                                   uiOutput("pills", inline = TRUE),
                                   div(class = "count", textOutput("count", inline = TRUE))),
                               div(class = "layout",
                                   div(class = "card tablecard", uiOutput("tbl")),
                                   uiOutput("panel"))
                  ),

                  # ---------------------------------------------------- 2. item detail
                  tabPanelBody("detail", uiOutput("detail")),

                  # ------------------------------------------------------ 3. add item
                  tabPanelBody("add",
                               uiOutput("add_head"),
                               div(class = "addlayout",
                                   div(class = "addmain",
                                       tags$fieldset(class = "fsec",
                                                     tags$legend("Basic information"),
                                                     div(class = "g2",
                                                         textInput("f_part", "Part number *", width = "100%"),
                                                         textInput("f_mfrpart", "Manufacturer part number", width = "100%",
                                                                   placeholder = "As printed on the vendor quote")),
                                                     textInput("f_name", "Item name *", width = "100%"),
                                                     div(class = "g2",
                                                         textInput("f_mfr", "Manufacturer *", width = "100%"),
                                                         selectizeInput("f_cat", "Category *", choices = c("", DEFAULT_CATEGORIES),
                                                                        selected = "", width = "100%",
                                                                        options = list(create = TRUE, placeholder = "Select or type a category",
                                                                                       onInitialize = I('function() { this.setValue(""); }')))),
                                                     textAreaInput("f_desc", "Description", rows = 3, width = "100%",
                                                                   placeholder = "Key specs, ports, power, rack units, included accessories")
                                       ),
                                       tags$fieldset(class = "fsec",
                                                     tags$legend("Pricing"),
                                                     div(class = "g4",
                                                         selectizeInput("f_vendor", "Vendor *", choices = c("", DEFAULT_VENDORS),
                                                                        selected = "", width = "100%",
                                                                        options = list(create = TRUE, placeholder = "Select or type a vendor",
                                                                                       onInitialize = I('function() { this.setValue(""); }'))),
                                                         numericInput("f_cost", "Cost price *", value = NA, min = 0, step = 0.01, width = "100%"),
                                                         numericInput("f_price", "Sell price *", value = NA, min = 0, step = 0.01, width = "100%"),
                                                         selectInput("f_currency", "Currency", choices = names(CUR_SYM), selected = "USD", width = "100%")),
                                                     div(class = "g4",
                                                         dateInput("f_valid", "Price valid until", value = NA, width = "100%"),
                                                         div(class = "form-group", tags$label(class = "control-label", "Margin"), uiOutput("f_margin")),
                                                         div(class = "prefbox", checkboxInput("f_pref", "Preferred vendor for this part", FALSE))),
                                                     div(class = "form-group",
                                                         tags$label(class = "control-label", "Quantity breaks"),
                                                         div(class = "qbwrap",
                                                             div(class = "qbhead", span("Min qty"), span("Max qty"), span("Unit sell price"), span()),
                                                             uiOutput("qb_rows")),
                                                         tags$button(type = "button", id = "qb_add", class = "action-button addbreak",
                                                                     "+ Add quantity break"))
                                       ),
                                       tags$fieldset(class = "fsec",
                                                     tags$legend("Lead time & availability"),
                                                     div(class = "g4e",
                                                         numericInput("f_lead_from", "Lead time from *", value = NA, min = 0, step = 1, width = "100%"),
                                                         numericInput("f_lead_to", "Lead time to *", value = NA, min = 0, step = 1, width = "100%"),
                                                         selectInput("f_lead_unit", "Unit", choices = c("Weeks", "Days", "Months"),
                                                                     selected = "Weeks", width = "100%"),
                                                         selectInput("f_sstatus", "Stock status", choices = STOCK_STATUSES,
                                                                     selected = "Available at vendor", width = "100%")),
                                                     div(class = "g4e",
                                                         numericInput("f_units", "Qty available", value = NA, min = 0, step = 1, width = "100%"),
                                                         numericInput("f_moq", "Minimum order qty", value = NA, min = 1, step = 1, width = "100%"))
                                       ),
                                       tags$fieldset(class = "fsec",
                                                     tags$legend("Attachments & notes"),
                                                     tags$label(class = "dropzone", `for` = "f_files", `data-for` = "f_files",
                                                                icon_upload,
                                                                div(class = "dz-title", "Drop datasheets or vendor quotes here"),
                                                                div(class = "dz-sub", "or click to browse · PDF, XLSX, PNG up to 20 MB")),
                                                     uiOutput("pend_list"),
                                                     textAreaInput("f_notes", "Internal notes", rows = 3, width = "100%",
                                                                   placeholder = "Deal registration, substitutes, vendor contact...")
                                       ),
                                       uiOutput("add_msg"),
                                       div(class = "formactions",
                                           tags$button(id = "add_cancel", class = "action-button cancel", "Cancel"),
                                           tags$button(id = "add_draft", class = "action-button bx", "Save as draft"),
                                           tags$button(id = "add_submit", class = "action-button bx primary", "Save item"))
                                   ),
                                   div(class = "addside",
                                       uiOutput("add_preview"),
                                       uiOutput("add_dup"))
                               )
                  ),

                  # -------------------------------------------------- 4. bulk upload
                  tabPanelBody("bulk",
                               div(class = "bulkhead",
                                   div(h1(class = "title", "Bulk upload"),
                                       p(class = "sub", "Import a vendor price list or your own spreadsheet. Existing part numbers are updated; new ones are added.")),
                                   tags$a(id = "tmpl", class = "shiny-download-link bx", href = "", target = "_blank",
                                          download = NA, icon_download, tmpl_label)),
                               uiOutput("stepper"),
                               uiOutput("bulk_body")
                  )
      )
  ),

  # File inputs live outside the tab panels (and stay hidden) so they keep their value;
  # the drop zones / "Replace file" / "+ Add" controls are labels that point at them.
  div(style = "display:none",
      fileInput("f_files", NULL, multiple = TRUE),
      fileInput("d_files", NULL, multiple = TRUE),
      fileInput("bulk_file", NULL, accept = c(".xlsx", ".xls", ".csv")))
)
ui <- auth_ui(ui_for)

# ------------------------------------------------------------------ server --

server <- function(input, output, session) {

  # Entra ID: the page is only served to signed-in staff; this stops anyone talking to the server directly
  user <- auth_session_user(session, isolate(input$auth_tok))
  if (is.null(user)) { session$close(); return(invisible(NULL)) }
  session$userData$user <- user

  ver         <- reactiveVal(0)       # bump after any write to refresh results
  lead        <- reactiveVal("all")
  sel         <- reactiveVal(NULL)
  page        <- reactiveVal("search")
  detail_id   <- reactiveVal(NULL)
  editing_id  <- reactiveVal(NULL)
  add_err     <- reactiveVal(NULL)
  qb          <- reactiveVal(data.frame(min = numeric(), max = numeric(), price = numeric()))
  pend        <- reactiveVal(NULL)    # files picked on the Add item form, saved with the item
  bulk_active <- reactiveVal(FALSE)
  prev_filter <- reactiveVal("auto")
  prev_limit  <- reactiveVal(10)

  # NetSuite sync runs outside the app (netsuite_sync.R). Once a minute, check whether a sync
  # run has written new data; if so, refresh results the same way a save does. No UI change.
  ns_tick <- reactivePoll(60000, session,
    checkFunc = function() tryCatch(with_db(function(con) {
      if (!"sync_log" %in% dbListTables(con)) return(0)
      dbGetQuery(con, "SELECT COALESCE(MAX(id), 0) AS id FROM sync_log
                       WHERE new_items > 0 OR changed > 0")$id
    }), error = function(e) 0),
    valueFunc = function() Sys.time())
  observeEvent(ns_tick(), ver(isolate(ver()) + 1), ignoreInit = TRUE)

  # The app no longer runs the NetSuite sync itself (a full sync blocks the app for minutes).
  # Run ns_sync() in the console or netsuite_sync.R on a schedule; ns_tick above picks up the new data.

  # ------------------------------------------------------------ navigation --
  nav_link <- function(id, label) {
    on <- page() == id || (id == "search" && page() == "detail")
    tags$a(class = paste("navlink", if (on) "active"),
           onclick = sprintf("Shiny.setInputValue('nav','%s',{priority:'event'})", id), label)
  }
  output$nav <- renderUI(tagList(
    nav_link("search", "Search"), nav_link("add", "Add item"), nav_link("bulk", "Bulk upload")))
  go <- function(id) { page(id); updateTabsetPanel(session, "page", selected = id) }
  open_item <- function(id) { detail_id(id); go("detail") }

  observeEvent(input$nav, {
    if (input$nav == "add" && !is.null(editing_id())) reset_form()
    go(input$nav)
  })
  observeEvent(input$open_item, open_item(input$open_item))

  # ------------------------------------------------- 1. search & quick view --
  observeEvent(input$lead_click, lead(input$lead_click))
  observeEvent(input$sel, sel(input$sel))
  q <- debounce(reactive(input$q), 150)

  results <- reactive({ ver(); query_items(q() %||% "", lead()) })

  current <- reactive({
    r <- results()
    if (nrow(r) == 0) return(NULL)
    id <- sel()
    if (is.null(id) || !(id %in% r$id)) r[1, ] else r[r$id == id, ][1, ]
  })

  output$pills <- renderUI({
    opts <- c(all = "All", instock = "In stock", upto4 = "Up to 4 weeks", over4 = "Over 4 weeks")
    tagList(lapply(names(opts), function(k) {
      tags$button(type = "button", class = paste("pill", if (lead() == k) "active"),
                  onclick = sprintf("Shiny.setInputValue('lead_click','%s',{priority:'event'})", k),
                  opts[[k]])
    }))
  })

  output$count <- renderText({
    n <- nrow(results()); paste(format(n, big.mark = ","), if (n == 1) "item" else "items")
  })

  output$tbl <- renderUI({
    r <- results(); cur <- current()
    if (nrow(r) == 0) return(div(class = "empty", "No items match your search."))
    # Thousands of NetSuite rows would make the browser hang: show the first MAX_ROWS only.
    total <- nrow(r)
    r <- head(r, MAX_ROWS)
    rows <- lapply(seq_len(nrow(r)), function(i) {
      x <- r[i, ]
      draft <- identical(x$status, "draft")
      is_sel <- !is.null(cur) && x$id == cur$id
      tags$tr(
        class = paste(c(if (is_sel) "sel", if (draft) "draftrow"), collapse = " "),
        onclick = sprintf("Shiny.setInputValue('sel',%d,{priority:'event'})", as.integer(x$id)),
        tags$td(class = "c-part",
                span(class = "plink", title = "Open full details",
                     onclick = sprintf("event.stopPropagation();Shiny.setInputValue('open_item',%d,{priority:'event'})",
                                       as.integer(x$id)),
                     x$part_number)),
        tags$td(class = "c-item", title = x$name, x$name, if (draft) span(class = "dtag", "Draft")),
        tags$td(if (blank(x$manufacturer)) "" else x$manufacturer),
        tags$td(x$vendor %||% ""),
        tags$td(class = "c-price", fmt_money(x$unit_price, x$currency)),
        tags$td(span(class = paste("badge-l", lead_class(x$lead_max_wk, x$in_stock)),
                     lead_label(x$lead_min_wk, x$lead_max_wk, x$in_stock, avail = x$availability))),
        tags$td(class = "c-upd", fmt_date(x$updated_at))
      )
    })
    tags$table(class = "items",
               tags$colgroup(lapply(c(150, 176, 112, 120, 88, 122, 86), function(w) tags$col(style = sprintf("width:%dpx", w)))),
               tags$thead(tags$tr(
                 tags$th("Part #"), tags$th("Item"), tags$th("Manufacturer"), tags$th("Vendor"),
                 tags$th(class = "right", "Unit price"), tags$th("Lead time"), tags$th("Updated"))),
               tags$tbody(rows),
               if (total > MAX_ROWS)
                 tags$tfoot(tags$tr(tags$td(colspan = 7, class = "muted",
                   style = "padding:14px 18px;cursor:default",
                   sprintf("Showing the first %s of %s items. Type in the search box to narrow it down.",
                           format(MAX_ROWS, big.mark = ","), format(total, big.mark = ","))))))
  })

  output$panel <- renderUI({
    x <- current()
    if (is.null(x)) return(div(class = "card panel", div(class = "empty", "Select a part to see details.")))
    cur <- cur_of(x$currency)
    m <- margin_pct(x$unit_price, x$cost_price)
    expired <- !is.na(x$price_valid_until) && as.Date(x$price_valid_until) < Sys.Date()
    div(class = "card panel",
        div(class = "pn", x$part_number),
        h2(x$name),
        div(class = "mfr", if (blank(x$manufacturer)) "" else x$manufacturer),
        div(class = "tiles",
            div(class = "tile", div(class = "tl", "Unit price"),
                div(class = "tv mono", fmt_money(x$unit_price, cur)),
                div(class = "ts", if (is.na(m)) "Margin —" else paste0("Margin ", sprintf("%.1f", m), "%"))),
            div(class = "tile", div(class = "tl", "Lead time"),
                div(class = "tv", lead_label(x$lead_min_wk, x$lead_max_wk, x$in_stock, dash = "–", avail = x$availability)),
                div(class = "ts", units_text(x)))),
        div(class = "kv", span("Vendor"), span(if (blank(x$vendor)) "—" else x$vendor)),
        div(class = "kv", span("Cost price"), span(class = "mono", fmt_money(x$cost_price, cur))),
        div(class = "kv", span("MOQ"), span(if (is.na(x$moq)) "—" else x$moq)),
        div(class = "kv", span("Price valid until"),
            span(class = if (expired) "expired", fmt_date(x$price_valid_until, year = TRUE))),
        div(class = "kv", span("Last updated"), span(fmt_date(x$updated_at))),
        div(class = "btnrow",
            tags$button(id = "btn_details", class = "action-button bx primary", "View full details"),
            tags$button(id = "btn_copy", class = "action-button bx", "Copy to quote")))
  })

  observeEvent(input$btn_details, {
    x <- current(); req(x)
    open_item(x$id)
  })

  observeEvent(input$btn_copy, {
    x <- current(); req(x)
    session$sendCustomMessage("copy", quote_text(x))
    showNotification(paste(x$part_number, "copied for quote"), type = "message", duration = 2.5)
  })

  # ------------------------------------------------------- 2. item detail --
  output$detail <- renderUI({
    ver()
    id <- detail_id()
    if (is.null(id))
      return(div(class = "card panel", div(class = "empty", "Pick an item on the Search page to see its full details.")))
    x <- get_item(id)
    if (is.null(x))
      return(div(class = "card panel", div(class = "empty", "That item no longer exists.")))
    cur <- cur_of(x$currency)
    br <- get_breaks(id)
    hist <- get_history(id)
    atts <- get_atts(id)
    sib <- get_siblings(x$part_number)
    sib <- sib[order(sib$cost_price, na.last = TRUE), , drop = FALSE]
    m <- margin_pct(x$unit_price, x$cost_price)
    draft <- identical(x$status, "draft")

    price_badge <- if (draft) {
      span(class = "badge-s draft", "Draft")
    } else if (price_is_current(x)) {
      span(class = "badge-s ok", "Price current")
    } else {
      span(class = "badge-s bad", "Price expired")
    }
    meta_txt <- paste(c(if (!blank(x$manufacturer)) x$manufacturer, if (!blank(x$category)) x$category),
                      collapse = " · ")

    # quantity pricing: the sell price covers quantity 1 up to the first break
    starts <- c(1, br$min_qty)
    prices <- c(x$unit_price, br$unit_price)
    ends <- c(if (nrow(br)) br$min_qty[1] - 1 else NA, br$max_qty)
    qrows <- lapply(seq_along(starts), function(i) {
      lbl <- if (is.na(ends[i])) paste0(starts[i], "+") else paste0(starts[i], " – ", ends[i])
      disc <- if (i == 1 || !(x$unit_price > 0)) "—" else sprintf("%.1f%%", (x$unit_price - prices[i]) / x$unit_price * 100)
      tags$tr(tags$td(lbl), tags$td(class = "n", fmt_money(prices[i], cur)), tags$td(class = "n", disc))
    })

    vrows <- lapply(seq_len(nrow(sib)), function(i) {
      s <- sib[i, ]
      is_cur <- s$id == x$id
      vname <- if (blank(s$vendor)) "(no vendor)" else s$vendor
      tags$tr(class = paste("click", if (is_cur) "sel"),
              onclick = sprintf("Shiny.setInputValue('open_item',%d,{priority:'event'})", as.integer(s$id)),
              tags$td(if (is_cur) tags$strong(vname) else vname,
                      if (isTRUE(s$preferred == 1)) span(class = "pref", "Preferred")),
              tags$td(class = "n", fmt_money(s$cost_price, cur_of(s$currency))),
              tags$td(span(class = paste("badge-l", lead_class(s$lead_max_wk, s$in_stock)),
                           lead_label(s$lead_min_wk, s$lead_max_wk, s$in_stock, avail = s$availability))),
              tags$td(stock_cell(s)),
              tags$td(fmt_date(s$price_valid_until, year = TRUE)))
    })

    hrows <- if (nrow(hist)) {
      lapply(seq_len(nrow(hist)), function(i) {
        h <- hist[i, ]
        tags$tr(tags$td(fmt_date(h$changed_at, year = TRUE)),
                tags$td(class = "n", fmt_money(h$sell_price, cur)),
                tags$td(class = "n", fmt_money(h$cost_price, cur)),
                tags$td(if (blank(h$lead_label)) "—" else h$lead_label),
                tags$td(if (blank(h$source)) "—" else h$source))
      })
    } else list(tags$tr(tags$td(colspan = 5, class = "muted", "No history yet.")))

    att_rows <- lapply(seq_len(nrow(atts)), function(i) {
      tags$a(class = "att", href = paste0("att/", utils::URLencode(atts$stored_path[i])), target = "_blank",
             icon_file, span(class = "attname", atts$filename[i]),
             span(class = "atttag", toupper(tools::file_ext(atts$filename[i]))))
    })

    tagList(
      div(class = "crumbs",
          tags$a(class = "crumblink", onclick = "Shiny.setInputValue('nav','search',{priority:'event'})", "Search"),
          " / ", span(class = "mono", x$part_number)),
      div(class = "dhead",
          div(div(class = "pn", x$part_number),
              h1(class = "title", x$name),
              div(class = "dmeta", meta_txt,
                  span(class = paste("badge-l", lead_class(x$lead_max_wk, x$in_stock)),
                       lead_label(x$lead_min_wk, x$lead_max_wk, x$in_stock, avail = x$availability)),
                  price_badge)),
          div(class = "dact",
              tags$button(id = "d_edit", class = "action-button bx", icon_edit, "Edit item"),
              tags$button(id = "d_copy", class = "action-button bx primary", "Copy to quote"))),
      div(class = "tiles4",
          div(class = "tile", div(class = "tl", "Sell price"),
              div(class = "tv mono", fmt_money(x$unit_price, cur)),
              div(class = "ts", paste0("per unit · ", cur))),
          div(class = "tile", div(class = "tl", "Cost price"),
              div(class = "tv mono", fmt_money(x$cost_price, cur)),
              div(class = "ts", if (blank(x$vendor)) "—" else paste("from", x$vendor))),
          div(class = "tile", div(class = "tl", "Margin"),
              div(class = "tv", if (is.na(m)) "—" else paste0(sprintf("%.1f", m), "%")),
              div(class = "ts", if (is.na(m)) "—" else paste(fmt_money(x$unit_price - x$cost_price, cur), "per unit"))),
          div(class = "tile", div(class = "tl", "Lead time"),
              div(class = "tv", lead_long(x)),
              div(class = "ts", units_text(x)))),
      div(class = "layout",
          div(class = "dcol",
              div(class = "card",
                  div(class = "chead", "Quantity pricing"),
                  tags$table(class = "dt",
                             tags$thead(tags$tr(tags$th("Quantity"), tags$th(class = "right", "Unit price"),
                                                tags$th(class = "right", "Discount"))),
                             tags$tbody(qrows))),
              div(class = "card",
                  div(class = "chead", "Vendor comparison", span(class = "hint2", "Sorted by cost")),
                  tags$table(class = "dt",
                             tags$thead(tags$tr(tags$th("Vendor"), tags$th(class = "right", "Cost"), tags$th("Lead time"),
                                                tags$th("Stock"), tags$th("Quote valid"))),
                             tags$tbody(vrows))),
              div(class = "card",
                  div(class = "chead", "Price & lead time history"),
                  tags$table(class = "dt",
                             tags$thead(tags$tr(tags$th("Date"), tags$th(class = "right", "Sell price"),
                                                tags$th(class = "right", "Cost"), tags$th("Lead time"), tags$th("Source"))),
                             tags$tbody(hrows)))),
          div(class = "dcol",
              div(class = "card sidecard",
                  div(class = "ctitle", "Item details"),
                  div(class = "kv", span("Category"), span(if (blank(x$category)) "—" else x$category)),
                  div(class = "kv", span("Unit of measure"), span("Each")),
                  div(class = "kv", span("MOQ"), span(if (is.na(x$moq)) "—" else x$moq)),
                  div(class = "kv", span("Ships from"),
                      span(if (identical(x$stock_status, "Drop ship")) "Drop ship" else "Vendor warehouse")),
                  div(class = "kv", span("Price valid until"), span(fmt_date(x$price_valid_until, year = TRUE))),
                  div(class = "kv", span("Last updated"), span(fmt_date(x$updated_at, year = TRUE)))),
              div(class = "card sidecard",
                  div(class = "ctitle", "Description"),
                  div(class = if (blank(x$description)) "desc muted" else "desc",
                      if (blank(x$description)) "No description yet." else x$description)),
              div(class = "card sidecard",
                  div(class = "ctitle", "Attachments",
                      tags$label(class = "addlink", `for` = "d_files", "+ Add")),
                  if (length(att_rows)) att_rows else div(class = "muted", "No attachments yet.")),
              div(class = "card sidecard",
                  div(class = "ctitle", "Internal notes"),
                  div(class = if (blank(x$notes)) "desc muted" else "desc",
                      if (blank(x$notes)) "No notes yet." else x$notes))))
    )
  })

  observeEvent(input$d_copy, {
    x <- get_item(detail_id()); req(x)
    session$sendCustomMessage("copy", quote_text(x))
    showNotification(paste(x$part_number, "copied for quote"), type = "message", duration = 2.5)
  })
  observeEvent(input$d_edit, {
    x <- get_item(detail_id()); req(x)
    load_for_edit(x)
    go("add")
  })
  observeEvent(input$d_files, {
    id <- detail_id(); req(id)
    f <- input$d_files
    store_attachments(id, data.frame(name = f$name, size = f$size, datapath = f$datapath,
                                     stringsAsFactors = FALSE))
    ver(ver() + 1)
    showNotification(sprintf("Added %d attachment%s", nrow(f), if (nrow(f) == 1) "" else "s"), type = "message")
  })

  # ---------------------------------------------------------- 3. add item --
  observe({
    ver()
    updateSelectizeInput(session, "f_vendor", choices = c("", get_vendors()),
                         selected = isolate(input$f_vendor) %||% "")
    updateSelectizeInput(session, "f_cat", choices = c("", get_categories()),
                         selected = isolate(input$f_cat) %||% "")
  })

  output$add_head <- renderUI({
    if (is.null(editing_id())) {
      tagList(h1(class = "title", "Add an item"),
              p(class = "sub", "Fields marked * are required. Have a vendor price list? ",
                tags$a(class = "crumblink", onclick = "Shiny.setInputValue('nav','bulk',{priority:'event'})",
                       "Use bulk upload"), "."))
    } else {
      tagList(h1(class = "title", "Edit item"),
              p(class = "sub", "Fields marked * are required. Changes to price or lead time are recorded in the item's history."))
    }
  })

  output$f_margin <- renderUI({
    p <- num(input$f_price); c0 <- num(input$f_cost)
    m <- margin_pct(p, c0)
    div(class = "marginbox",
        if (is.na(m)) "—" else paste0(sprintf("%.1f", m), "% · ", fmt_money(p - c0, input$f_currency)))
  })

  # lead time inputs -> list(str = text for build_rec, label = for display)
  form_lead <- reactive({
    ss <- input$f_sstatus %||% ""
    if (identical(ss, "In stock")) return(list(str = "in stock", label = "In stock"))
    lo <- num(input$f_lead_from); hi <- num(input$f_lead_to)
    if (is.na(lo) && is.na(hi)) return(list(str = NA_character_, label = "—", missing = TRUE))
    if (is.na(lo)) lo <- hi
    if (is.na(hi)) hi <- lo
    u <- input$f_lead_unit %||% "Weeks"
    conv <- function(v) round(switch(u, Days = ceiling(v / 7), Months = v * 4.345, v))
    lo <- conv(lo); hi <- conv(hi)
    if (lo < 0 || hi < 0)
      return(list(str = NA_character_, label = "—", err = "Lead time can't be negative."))
    a <- min(lo, hi); b <- max(lo, hi)
    list(str = if (a == b) as.character(a) else paste0(a, "-", b), label = lead_label(a, b, 0))
  })

  output$add_preview <- renderUI({
    cur <- cur_of(input$f_currency)
    part <- trimws(input$f_part %||% ""); nm <- trimws(input$f_name %||% "")
    mfr <- trimws(input$f_mfr %||% ""); vend <- trimws(input$f_vendor %||% "")
    sub <- paste(c(if (nzchar(mfr)) mfr, if (nzchar(vend)) vend), collapse = " · ")
    div(class = "card pvcard",
        div(class = "pvtitle", "How it will appear in search"),
        div(class = "pn", if (nzchar(part)) part else "PART-NUMBER"),
        div(class = "pvname", if (nzchar(nm)) nm else "Item name"),
        div(class = "mfr", sub),
        div(class = "pvtiles",
            div(class = "ptile", span("Unit price"), strong(fmt_money(num(input$f_price), cur))),
            div(class = "ptile", span("Lead time"), strong(form_lead()$label))))
  })

  output$add_dup <- renderUI({
    ver()
    part <- trimws(input$f_part %||% "")
    if (!nzchar(part)) return(NULL)
    d <- with_db(function(con) dbGetQuery(con, "SELECT id, vendor FROM items WHERE part_number = ?",
                                          params = list(part)))
    eid <- editing_id()
    if (!is.null(eid)) d <- d[d$id != eid, , drop = FALSE]
    if (!nrow(d)) return(NULL)
    vend <- trimws(input$f_vendor %||% "")
    same <- nzchar(vend) && vend %in% d$vendor
    target <- if (same) d$id[d$vendor == vend][1] else d$id[1]
    msg <- if (same) {
      sprintf("An item with part number %s from %s already exists. Saving will update it.", part, vend)
    } else {
      sprintf("An item with part number %s already exists. Saving will add %s as a vendor on that item.",
              part, if (nzchar(vend)) vend else "this vendor")
    }
    div(class = "dupcard", tags$b("Possible duplicate"), msg, " ",
        tags$a(onclick = sprintf("Shiny.setInputValue('open_item',%d,{priority:'event'})", as.integer(target)),
               "View existing item"))
  })

  # quantity breaks ---------------------------------------------------------
  fmtnum <- function(v, price = FALSE) {
    if (is.na(v)) return("")
    if (price) formatC(v, format = "f", digits = 2, big.mark = ",") else format(v, trim = TRUE, scientific = FALSE)
  }
  output$qb_rows <- renderUI({
    d <- qb()
    if (!nrow(d)) return(div(class = "qbempty", "No quantity breaks — the sell price applies at any quantity."))
    lapply(seq_len(nrow(d)), function(i) {
      div(class = "qbrow",
          textInput(paste0("qb_min_", i), NULL, value = fmtnum(d$min[i]), width = "100%", placeholder = "10"),
          textInput(paste0("qb_max_", i), NULL, value = fmtnum(d$max[i]), width = "100%", placeholder = "No limit"),
          textInput(paste0("qb_price_", i), NULL, value = fmtnum(d$price[i], TRUE), width = "100%", placeholder = "0.00"),
          tags$button(type = "button", class = "qbx", title = "Remove",
                      onclick = sprintf("Shiny.setInputValue('qb_rm',%d,{priority:'event'})", i), HTML("&times;")))
    })
  })
  capture_qb <- function() {
    d <- qb(); n <- nrow(d)
    if (!n) return(d)
    get <- function(prefix) vapply(seq_len(n), function(i) num(input[[paste0(prefix, i)]]), numeric(1))
    data.frame(min = get("qb_min_"), max = get("qb_max_"), price = get("qb_price_"), stringsAsFactors = FALSE)
  }
  observeEvent(input$qb_add, {
    d <- capture_qb()
    qb(rbind(d, data.frame(min = NA_real_, max = NA_real_, price = NA_real_)))
  })
  observeEvent(input$qb_rm, {
    d <- capture_qb()
    qb(d[-input$qb_rm, , drop = FALSE])
  })

  # attachments picked before the item exists -----------------------------------
  observeEvent(input$f_files, {
    f <- input$f_files
    new <- data.frame(name = f$name, size = f$size, datapath = f$datapath, stringsAsFactors = FALSE)
    cur <- pend()
    pend(if (is.null(cur)) new else rbind(cur, new))
  })
  observeEvent(input$pend_rm, {
    d <- pend()
    if (!is.null(d)) {
      d <- d[-input$pend_rm, , drop = FALSE]
      pend(if (nrow(d)) d else NULL)
    }
  })
  output$pend_list <- renderUI({
    d <- pend()
    if (is.null(d)) return(NULL)
    lapply(seq_len(nrow(d)), function(i) {
      div(class = "pend", icon_file, span(class = "pname", d$name[i]),
          span(class = "muted", fmt_size(d$size[i])),
          tags$a(title = "Remove",
                 onclick = sprintf("Shiny.setInputValue('pend_rm',%d,{priority:'event'})", i), HTML("&times;")))
    })
  })

  output$add_msg <- renderUI(if (!is.null(add_err())) div(class = "msg err", add_err()))

  reset_form <- function() {
    editing_id(NULL); add_err(NULL)
    for (id in c("f_part", "f_mfrpart", "f_name", "f_mfr")) updateTextInput(session, id, value = "")
    for (id in c("f_desc", "f_notes")) updateTextAreaInput(session, id, value = "")
    updateSelectizeInput(session, "f_cat", selected = "")
    updateSelectizeInput(session, "f_vendor", selected = "")
    for (id in c("f_cost", "f_price", "f_lead_from", "f_lead_to", "f_units", "f_moq"))
      updateNumericInput(session, id, value = NA)
    updateSelectInput(session, "f_currency", selected = "USD")
    updateSelectInput(session, "f_lead_unit", selected = "Weeks")
    updateSelectInput(session, "f_sstatus", selected = "Available at vendor")
    updateCheckboxInput(session, "f_pref", value = FALSE)
    updateDateInput(session, "f_valid", value = NA)
    qb(data.frame(min = numeric(), max = numeric(), price = numeric()))
    pend(NULL)
  }

  load_for_edit <- function(x) {
    sv <- function(v) if (blank(v)) "" else as.character(v)
    editing_id(x$id); add_err(NULL)
    updateTextInput(session, "f_part", value = x$part_number)
    updateTextInput(session, "f_mfrpart", value = sv(x$mfr_part))
    updateTextInput(session, "f_name", value = x$name)
    updateTextInput(session, "f_mfr", value = sv(x$manufacturer))
    updateTextAreaInput(session, "f_desc", value = sv(x$description))
    updateTextAreaInput(session, "f_notes", value = sv(x$notes))
    updateSelectizeInput(session, "f_cat", choices = unique(c("", get_categories(), sv(x$category))),
                         selected = sv(x$category))
    updateSelectizeInput(session, "f_vendor", choices = unique(c("", get_vendors(), sv(x$vendor))),
                         selected = sv(x$vendor))
    updateNumericInput(session, "f_cost", value = x$cost_price)
    updateNumericInput(session, "f_price", value = x$unit_price)
    updateSelectInput(session, "f_currency", selected = cur_of(x$currency))
    updateDateInput(session, "f_valid",
                    value = if (blank(x$price_valid_until)) NA else as.Date(x$price_valid_until))
    updateCheckboxInput(session, "f_pref", value = isTRUE(x$preferred == 1))
    in_st <- isTRUE(x$in_stock == 1)
    updateNumericInput(session, "f_lead_from", value = if (in_st || is.na(x$lead_min_wk)) NA else x$lead_min_wk)
    updateNumericInput(session, "f_lead_to", value = if (in_st || is.na(x$lead_max_wk)) NA else x$lead_max_wk)
    updateSelectInput(session, "f_lead_unit", selected = "Weeks")
    updateSelectInput(session, "f_sstatus",
                      selected = if (!blank(x$stock_status)) x$stock_status else if (in_st) "In stock" else "Available at vendor")
    updateNumericInput(session, "f_units", value = x$stock_units)
    updateNumericInput(session, "f_moq", value = x$moq)
    b <- get_breaks(x$id)
    qb(data.frame(min = as.numeric(b$min_qty), max = as.numeric(b$max_qty), price = as.numeric(b$unit_price)))
    pend(NULL)
  }

  save_form <- function(draft) {
    eid <- editing_id()
    if (blank(input$f_part)) return(add_err("Part number is required."))
    if (blank(input$f_name)) return(add_err("Item name is required."))
    fl <- form_lead()
    if (!is.null(fl$err)) return(add_err(fl$err))
    if (!draft) {
      miss <- c(
        if (blank(input$f_mfr)) "Manufacturer",
        if (blank(input$f_cat)) "Category",
        if (blank(input$f_vendor)) "Vendor",
        if (is.na(num(input$f_cost))) "Cost price",
        if (is.na(num(input$f_price))) "Sell price",
        if (isTRUE(fl$missing)) "Lead time")
      if (length(miss))
        return(add_err(paste0("Required: ", paste(miss, collapse = ", "), ". Or use Save as draft.")))
    }
    price <- num(input$f_price)
    if (draft && is.na(price)) price <- 0
    valid <- if (length(input$f_valid) == 0) NA else input$f_valid
    b <- build_rec(part = input$f_part, name = input$f_name, mfr = input$f_mfr, vendor = input$f_vendor,
                   price = price, cost = input$f_cost, lead = fl$str, units = input$f_units,
                   moq = input$f_moq, valid = valid, notes = input$f_notes,
                   category = input$f_cat, desc = input$f_desc, currency = input$f_currency,
                   sstatus = input$f_sstatus, mfrpart = input$f_mfrpart,
                   status = if (draft) "draft" else "active")
    if (!is.null(b$err)) return(add_err(b$err))
    if (!is.null(eid)) {
      # fields the form doesn't show keep their stored values
      old <- get_item(eid)
      if (!is.null(old))
        for (f in c("list_price", "availability", "vendor_part", "quote_ref"))
          if (!is.na(old[[f]])) b$rec[[f]] <- old[[f]]
    }

    qd <- capture_qb()
    qd <- qd[!(is.na(qd$min) & is.na(qd$max) & is.na(qd$price)), , drop = FALSE]
    if (nrow(qd)) {
      if (any(is.na(qd$min) | is.na(qd$price) | qd$min < 1 | qd$price < 0))
        return(add_err("Each quantity break needs a minimum quantity (1 or more) and a unit sell price."))
      if (any(!is.na(qd$max) & qd$max < qd$min))
        return(add_err("A quantity break's max qty can't be below its min qty."))
      qd <- qd[order(qd$min), , drop = FALSE]
    }

    if (draft && is.null(eid)) {
      ex <- with_db(function(con) dbGetQuery(con,
        "SELECT status FROM items WHERE part_number = ? AND vendor = ?",
        params = list(b$rec$part_number, b$rec$vendor)))
      if (nrow(ex) && !identical(ex$status[1], "draft"))
        return(add_err("That part # and vendor already exist as an active item. Use Save item to update it."))
    }

    pref <- isTRUE(input$f_pref)
    id <- tryCatch(
      with_db(function(con) dbWithTransaction(con, {
        new_id <- save_item(con, b$rec, id = eid, source = "Manual entry")
        set_breaks(con, new_id, qd)
        if (pref) {
          dbExecute(con, "UPDATE items SET preferred = 0 WHERE part_number = ?",
                    params = list(b$rec$part_number))
          dbExecute(con, "UPDATE items SET preferred = 1 WHERE id = ?", params = list(new_id))
        } else if (!is.null(eid)) {
          dbExecute(con, "UPDATE items SET preferred = 0 WHERE id = ?", params = list(new_id))
        }
        new_id
      })),
      error = function(e) {
        add_err(if (grepl("UNIQUE", conditionMessage(e))) "Another item already uses that part # and vendor."
                else conditionMessage(e))
        NULL
      })
    if (is.null(id)) return(invisible())

    store_attachments(id, pend())
    ver(ver() + 1)
    showNotification(paste(if (draft) "Saved draft" else "Saved", b$rec$part_number), type = "message")
    reset_form()
    open_item(id)
  }

  observeEvent(input$add_submit, save_form(FALSE))
  observeEvent(input$add_draft, save_form(TRUE))
  observeEvent(input$add_cancel, {
    eid <- editing_id()
    reset_form()
    if (is.null(eid)) go("search") else open_item(eid)
  })

  # ------------------------------------------------------- 4. bulk upload --
  parsed <- reactive({
    req(input$bulk_file, bulk_active())
    f <- input$bulk_file
    tryCatch(read_price_file(f$datapath, f$name),
             error = function(e) list(error = paste("Couldn't read that file:", conditionMessage(e))))
  })
  observeEvent(input$bulk_file, {
    bulk_active(TRUE); prev_filter("auto"); prev_limit(10)
  })

  # effective mapping: what the (possibly edited) selects say, falling back to the auto-detected one
  map_eff <- reactive({
    p <- parsed(); req(is.null(p$error))
    out <- p$auto
    for (f in names(MAP_FIELDS)) {
      v <- input[[paste0("map_", f)]]
      if (!is.null(v) && (identical(v, "") || v %in% names(p$df))) out[[f]] <- v
    }
    out
  })
  map_missing <- reactive({
    mp <- map_eff()
    c(if (!nzchar(mp$part_number)) "Part number",
      if (!any(nzchar(c(mp$unit_price, mp$list_price, mp$cost_price)))) "a price column")
  })

  output$tmpl <- downloadHandler(
    filename = function() if (HAVE_WRITEXL) "item_pricing_template.xlsx" else "item_pricing_template.csv",
    content = function(file) {
      df <- data.frame(
        part_number = "NET-SW-48X", name = "48-port 10G SFP+ access switch",
        manufacturer = "HPE Aruba", vendor = "Ingram Micro", category = "Networking › Switches",
        unit_price = 8420, list_price = 9900, cost_price = 7150, lead_time = "3-4", availability = "",
        stock_units = 12, moq = 1, vendor_part = "", price_valid_until = "2026-11-30", notes = "",
        stringsAsFactors = FALSE)
      if (HAVE_WRITEXL) writexl::write_xlsx(df, file) else write.csv(df, file, row.names = FALSE)
    })

  output$stepper <- renderUI({
    has <- isTRUE(bulk_active()) && !is.null(input$bulk_file)
    p <- if (has) tryCatch(parsed(), error = function(e) NULL) else NULL
    ok <- !is.null(p) && is.null(p$error)
    mp <- if (ok) tryCatch(map_eff(), error = function(e) NULL) else NULL
    miss <- if (!is.null(mp)) tryCatch(map_missing(), error = function(e) NULL) else NULL
    s1 <- if (!has) list("active", "Choose a file") else if (ok) list("done", "Done") else list("active", "Problem with file")
    s2 <- if (!ok || is.null(mp)) {
      list("pend", "Waiting for a file")
    } else if (length(miss)) {
      list("active", paste("Missing:", paste(miss, collapse = ", ")))
    } else {
      list("done", sprintf("%d fields mapped", sum(nzchar(unlist(mp)))))
    }
    s3 <- if (ok && !length(miss)) list("active", "In progress") else list("pend", "Waiting")
    step <- function(i, title, s) {
      div(class = paste("step", s[[1]]),
          div(class = "sc", if (s[[1]] == "done") icon_check else i),
          div(div(class = "st", title), div(class = "ss", s[[2]])))
    }
    div(class = "stepper", step(1, "Upload file", s1), step(2, "Map columns", s2), step(3, "Review & import", s3))
  })

  output$bulk_body <- renderUI({
    if (!isTRUE(bulk_active()) || is.null(input$bulk_file)) {
      return(tags$label(class = "dropzone big", `for` = "bulk_file", `data-for` = "bulk_file",
                        icon_upload,
                        div(class = "dz-title", "Drop a vendor price list or spreadsheet here"),
                        div(class = "dz-sub", "or click to browse · XLSX, XLS or CSV"),
                        div(class = "dz-sub", "Columns are matched by header name; you can review and change the mapping before anything is imported.")))
    }
    p <- parsed()
    fname <- input$bulk_file$name
    filecard <- function(sub) {
      div(class = "card filecard",
          div(class = "fileico", icon_file),
          div(div(class = "fname", fname), div(class = "fsub", sub)),
          tags$label(class = "bx", `for` = "bulk_file", "Replace file"))
    }
    if (!is.null(p$error)) return(tagList(filecard("Could not be read"), div(class = "msg err", p$error)))

    auto <- p$auto
    sub <- paste(c(if (!is.na(p$sheet)) paste0("Sheet “", p$sheet, "”"),
                   sprintf("%d rows", nrow(p$df)),
                   if (nzchar(p$meta$distributor)) paste("Vendor:", p$meta$distributor),
                   if (!is.na(p$meta$quote_no)) paste("Quote", p$meta$quote_no)),
                 collapse = " · ")
    choices <- c("— none —" = "", stats::setNames(names(p$df), names(p$df)))
    selects <- lapply(names(MAP_FIELDS), function(f) {
      selectInput(paste0("map_", f),
                  paste0(MAP_FIELDS[[f]], if (f %in% MAP_REQUIRED) " *" else ""),
                  choices = choices, selected = auto[[f]], width = "100%")
    })
    vendor_hint <- if (nzchar(auto$vendor)) "Vendors come from the file's vendor column; fill this in to override them."
                   else "The file has no vendor column. If this is blank, the manufacturer is used as the vendor."
    tagList(
      filecard(sub),
      div(class = "card mapcard",
          div(class = "maphead", span("Column mapping"), actionLink("map_edit", "Edit mapping")),
          uiOutput("map_summary"),
          conditionalPanel(
            "input.map_edit % 2 == 1",
            div(class = "mapeditor",
                div(class = "g3", selects),
                tags$h4("Import options"),
                div(class = "g3",
                    div(textInput("q_vendor", "Vendor (all rows)", width = "100%",
                                  value = if (nzchar(auto$vendor)) "" else p$meta$distributor,
                                  placeholder = "e.g. Ingram Micro"),
                        div(class = "hint", vendor_hint)),
                    div(dateInput("q_valid", "Price valid until", value = p$expiry$date, width = "100%"),
                        div(class = "hint", p$expiry$note)),
                    div(textInput("q_lead", "Default lead time", width = "100%", placeholder = "optional, e.g. 3-4"),
                        div(class = "hint", "Used for rows with no lead time or availability. Weeks."))),
                checkboxInput("q_skip0", "Skip $0 / no-charge lines (e.g. power cords)", FALSE)))),
      uiOutput("bulk_review"))
  })

  output$map_summary <- renderUI({
    mp <- map_eff()
    fields <- names(MAP_FIELDS)[nzchar(unlist(mp[names(MAP_FIELDS)]))]
    if (!length(fields)) return(div(class = "muted", "No columns matched — choose them with Edit mapping."))
    div(class = "mapgrid", lapply(fields, function(f) {
      div(class = "mapcell", span(class = "mfrom", title = mp[[f]], mp[[f]]), span(class = "marrow", "→"),
          span(class = "mto", MAP_FIELDS[[f]]))
    }))
  })

  review <- reactive({
    p <- parsed(); req(is.null(p$error))
    ver()
    mp <- map_eff()
    miss <- map_missing()
    if (length(miss)) return(list(missing = miss))
    dl <- trimws(input$q_lead %||% "")
    if (nzchar(dl) && lead_invalid(parse_lead(dl)))
      return(list(error = "Default lead time must look like 'In stock', '2' or '3-4' (weeks)."))
    qv <- input$q_valid
    valid <- if (length(qv) == 0 || is.na(qv)) NA_character_ else as.character(qv)
    opts <- list(vendor = trimws(input$q_vendor %||% ""), valid = valid, lead = dl,
                 skip0 = isTRUE(input$q_skip0))
    out <- stage_rows(p, mp, opts, get_existing())
    out$vendor_label <- if (nzchar(opts$vendor)) opts$vendor
                        else if (nzchar(mp$vendor)) "Per row (vendor column)"
                        else "From manufacturer"
    out
  })

  observeEvent(input$pv_filter, { prev_filter(input$pv_filter); prev_limit(10) })
  observeEvent(input$pv_more, prev_limit(prev_limit() + 40))

  output$bulk_review <- renderUI({
    r <- review()
    if (!is.null(r$missing))
      return(div(class = "msg err", paste("Map", paste(r$missing, collapse = " and "), "to continue.")))
    if (!is.null(r$error)) return(div(class = "msg err", r$error))
    tbl <- r$tbl
    n_err <- sum(tbl$status == "Error"); n_warn <- sum(tbl$status == "Warning"); n_ok <- sum(tbl$status == "Ready")
    good <- tbl$status != "Error"
    n_new <- sum(r$is_new & good); n_upd <- sum(!r$is_new & good)
    n_attn <- n_err + n_warn
    filt <- prev_filter()
    if (identical(filt, "auto")) filt <- if (n_attn > 0) "attn" else "all"
    shown <- if (filt == "attn") tbl[tbl$status != "Ready", , drop = FALSE] else tbl
    show <- head(shown, prev_limit())
    rows <- lapply(seq_len(nrow(show)), function(i) {
      x <- show[i, ]
      cls <- switch(x$status, Error = "err", Warning = "warn", "ok")
      tags$tr(tags$td(class = "mono", x$row),
              tags$td(span(class = paste("chip", cls), x$status)),
              tags$td(class = "mono", if (nzchar(x$part)) x$part else "—"),
              tags$td(class = "n", fmt_money(x$price)),
              tags$td(if (x$lead_missing) span(class = "red", "Missing") else x$lead),
              tags$td(x$issue))
    })
    if (!length(rows))
      rows <- list(tags$tr(tags$td(colspan = 6, class = "muted",
                                   if (filt == "attn") "No rows need attention." else "No rows to show.")))
    pill <- function(key, label) {
      tags$button(type = "button", class = paste("pill sm", if (filt == key) "active"),
                  onclick = sprintf("Shiny.setInputValue('pv_filter','%s',{priority:'event'})", key), label)
    }
    n_imp <- n_ok + n_warn
    div(class = "layout",
        div(class = "card prevcard",
            div(class = "phead", span(class = "ptitle", "Preview"),
                div(class = "pills2", pill("all", sprintf("All %d", nrow(tbl))),
                    pill("attn", sprintf("Needs attention %d", n_attn)))),
            tags$table(class = "dt",
                       tags$thead(tags$tr(tags$th("Row"), tags$th("Status"), tags$th("Part #"),
                                          tags$th(class = "right", "Sell price"), tags$th("Lead time"), tags$th("Issue"))),
                       tags$tbody(rows)),
            div(class = "pfoot",
                sprintf("Showing %d of %d rows%s", nrow(show), nrow(shown),
                        if (filt == "attn") " that need attention" else ""),
                if (nrow(shown) > nrow(show))
                  tagList(" · ", tags$a(onclick = "Shiny.setInputValue('pv_more',Math.random(),{priority:'event'})",
                                             "Show more")))),
        div(class = "card sumcard",
            div(class = "ctitle", "Import summary"),
            div(class = "sumbar ready", span("Ready to import"), tags$b(n_ok)),
            div(class = "sumbar warn", span("Warnings (will import)"), tags$b(n_warn)),
            div(class = "sumbar err", span("Errors (skipped)"), tags$b(n_err)),
            div(class = "kv", span("New items"), span(n_new)),
            div(class = "kv", span("Price updates"), span(n_upd)),
            div(class = "kv", span("Vendor"), span(r$vendor_label)),
            if (r$skipped0 > 0) div(class = "kv", span("$0 lines skipped"), span(r$skipped0)),
            checkboxInput("q_hist", "Keep previous prices in item history",
                          value = isolate(input$q_hist %||% TRUE)),
            if (n_imp > 0) {
              tags$button(id = "bulk_go", class = "action-button bx primary",
                          sprintf("Import %d row%s", n_imp, if (n_imp == 1) "" else "s"))
            } else span(class = "bx primary disabled", "Nothing to import"),
            if (n_err > 0) {
              tags$a(id = "dl_err", class = "shiny-download-link bx", href = "", target = "_blank",
                     download = NA, "Download error report")
            } else span(class = "bx disabled", "Download error report")))
  })

  output$dl_err <- downloadHandler(
    filename = function() "import_errors.csv",
    content = function(file) {
      r <- review()
      t <- r$tbl[r$tbl$status == "Error", , drop = FALSE]
      write.csv(data.frame(row = t$row, part_number = t$part, error = t$issue, stringsAsFactors = FALSE),
                file, row.names = FALSE)
    })

  observeEvent(input$bulk_go, {
    r <- review()
    req(is.null(r$error), is.null(r$missing))
    recs <- Filter(Negate(is.null), r$recs)
    req(length(recs) > 0)
    p <- parsed()
    quote_mode <- isTRUE(p$is_quote)
    src <- if (quote_mode) "Vendor quote" else "Bulk upload"
    keep_hist <- isTRUE(input$q_hist %||% TRUE)
    n_new <- sum(r$is_new & r$tbl$status != "Error")
    with_db(function(con) dbWithTransaction(con, {
      for (rec in recs)
        save_item(con, rec, keep_price = quote_mode, source = src, keep_history = keep_hist)
    }))
    ver(ver() + 1)
    showNotification(sprintf("Imported %d row%s: %d new, %d updated.", length(recs),
                             if (length(recs) == 1) "" else "s", n_new, length(recs) - n_new),
                     type = "message")
    bulk_active(FALSE)
    updateTextInput(session, "q", value = ""); lead("all"); sel(NULL)
    go("search")
  })
}

init_db()
dir.create(ATT_DIR, showWarnings = FALSE, recursive = TRUE)
addResourcePath("att", ATT_DIR)
# NetSuite sync is not run from here: use ns_sync() in the console or netsuite_sync.R.
shinyApp(ui, server)
