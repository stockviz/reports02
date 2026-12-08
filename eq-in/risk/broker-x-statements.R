# Dependencies are deliberately declared at the top; no extraction or network calls.
# Uses DBI, RSQLite and htmltools via their namespaces.

# Resolve only the production mount or an explicitly configured database path.
cnbcStatementsDbPath <- function() {
  Sys.getenv("STOCKVIZ_X_STREAM_DB", unset = "/mnt/icelandD/x-stream/market_statements.sqlite")
}

# Retain column types even when the feed is empty or unavailable.
emptyCnbcStatements <- function() {
  data.frame(tweet_id = character(), statement_id = integer(), subject_id = integer(),
    source_url = character(), published_at_utc = character(), speaker_name = character(),
    speaker_entity = character(), speaker_designation = character(), what_said = character(),
    evidence = character(), account = character(), ticker = character(), kind = character(), call = character(),
    call_normalized = character(), price_target = double(), previous_target = double(),
    target_currency = character(), target_action = character(), target_evidence = character(),
    horizon = character(), is_recommendation = logical(), is_management = logical(), stringsAsFactors = FALSE)
}

# Require an explicit executive designation and employer; do not infer titles from names.
cnbcIsManagement <- function(data) {
  role <- tolower(trimws(ifelse(is.na(data$speaker_designation), "", data$speaker_designation)))
  employer <- tolower(trimws(ifelse(is.na(data$speaker_entity), "", data$speaker_entity)))
  executive <- grepl("\\b(ceo|md|cmd|cfo|coo|chairman|chairperson|president|director|management)\\b|chief executive|chief financial|chief operating", role)
  external <- grepl("analyst|research|broker|investment|fund manager|portfolio manager|strategist", role) |
    grepl("capital|securities|broker|research|asset management|mutual fund|\\bamc\\b|investment|wealth", employer)
  executive & nzchar(employer) & !external
}

# Read completed, exact-company statements without creating or modifying SQLite files.
readCnbcStatements <- function(ticker, dbPath = cnbcStatementsDbPath(), asOf = Sys.time()) {
  result <- list(status = "unavailable", message = "CNBC-TV18 / ET NOW feed unavailable.",
    data = emptyCnbcStatements())
  if(length(ticker) != 1 || is.na(ticker) || !grepl("^[A-Z0-9&._-]+$", ticker)) {
    result$message <- "CNBC-TV18 / ET NOW feed unavailable: invalid ticker."
    return(result)
  }
  if(length(dbPath) != 1 || is.na(dbPath) || !nzchar(dbPath) || !file.exists(dbPath)) {
    result$message <- "CNBC-TV18 / ET NOW feed unavailable: database missing or not configured."
    return(result)
  }
  tryCatch({
    con <- DBI::dbConnect(RSQLite::SQLite(), dbname = dbPath,
      flags = RSQLite::SQLITE_RO, synchronous = NULL)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    DBI::dbExecute(con, "PRAGMA busy_timeout = 5000")
    # query_only is connection-local defense in depth, not a database journal setting.
    DBI::dbExecute(con, "PRAGMA query_only = ON")
    # v_x_statements carries every account (CNBC-TV18 and ET NOW); an older database only has the
    # CNBC-only v_market_statements, so fall back to it and label its rows as CNBC. Both strings are fixed literals.
    wide <- "v_x_statements" %in% DBI::dbListTables(con)
    source <- if(wide) "v_x_statements" else "v_market_statements"
    account <- if(wide) "v.account" else "'CNBCTV18Live'"
    data <- DBI::dbGetQuery(con, paste0("
      SELECT v.tweet_id, v.statement_id, v.subject_id, v.source_url, v.published_at_utc,
             v.speaker_name, v.speaker_entity, v.speaker_designation, v.what_said,
             v.evidence, ", account, " AS account, v.ticker, v.kind, v.call, v.call_normalized, v.price_target,
             v.previous_target, v.target_currency, v.target_action, v.target_evidence, v.horizon
      FROM ", source, " v JOIN tweets t ON t.tweet_id = v.tweet_id
      WHERE v.ticker = $1 AND v.kind = 'company' AND t.status = 'completed_relevant'
        AND julianday(v.published_at_utc) <= julianday($2)
      ORDER BY julianday(v.published_at_utc) DESC, v.statement_id DESC, v.subject_id DESC"),
      params = list(ticker, format(asOf, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))
    if(nrow(data) == 0) {
      result$status <- "ok"
      result$message <- "No recorded CNBC-TV18 or ET NOW statements for this ticker."
      return(result)
    }
    data <- data[!duplicated(data[c("tweet_id", "statement_id", "subject_id")]), , drop = FALSE]
    target <- suppressWarnings(as.numeric(data$price_target))
    previous <- suppressWarnings(as.numeric(data$previous_target))
    explicit <- !is.na(data$target_evidence) & nzchar(trimws(data$target_evidence))
    valid <- is.finite(target) & target > 0 & explicit
    data$price_target <- ifelse(valid, target, NA_real_)
    data$previous_target <- ifelse(valid & is.finite(previous) & previous > 0, previous, NA_real_)
    rating <- tolower(trimws(ifelse(is.na(data$call), data$call_normalized, data$call)))
    rating <- gsub("[_-]", " ", rating)
    known <- rating %in% c("buy", "sell", "hold", "add", "accumulate", "reduce", "overweight",
      "underweight", "equalweight", "equal weight", "neutral", "outperform", "underperform",
      "top pick", "positive", "negative", "not rated", "unrated", "under review",
      "subscribe", "exit", "dropping coverage")
    data$is_recommendation <- (known | valid) & !(rating %in% c("own", "owned", "ownership"))
    data$is_management <- cnbcIsManagement(data) & !data$is_recommendation
    list(status = "ok", message = "", data = data)
  }, error = function(e) {
    # Never leak connection strings or turn a damaged/mismatched schema into 'no calls'.
    result$message <- "CNBC-TV18 / ET NOW feed unavailable: could not read required database schema/data."
    result
  })
}

# Render missing text consistently without interpreting it as HTML.
cnbcText <- function(value, fallback = "\u2014") {
  if(length(value) == 0 || is.na(value) || !nzchar(trimws(value))) fallback else as.character(value)
}

# Format explicit prices without guessing a currency or a forecast horizon.
cnbcPrice <- function(value, currency) {
  if(is.na(value)) return("\u2014")
  paste(cnbcText(currency, "Currency unspecified"),
    format(value, big.mark = ",", scientific = FALSE, trim = TRUE))
}

# Display name of the publishing account; unknown accounts get no label rather than a guess.
cnbcSourceName <- function(account) {
  if(length(account) != 1 || is.na(account)) return(NA_character_)
  switch(tolower(account), cnbctv18live = "CNBC-TV18", etnowlive = "ET NOW", NA_character_)
}

# Label a row's source only when it is not CNBC-TV18, so existing CNBC rows render exactly as before.
cnbcSourceTag <- function(row) {
  name <- cnbcSourceName(row$account)
  if(is.na(name) || identical(name, "CNBC-TV18")) NULL else htmltools::tags$div(name)
}

# Render an original source link only when both its host/account and ID match the row's own account.
cnbcPublished <- function(row) {
  utc <- sub("(\\+00:00|Z)$", "", row$published_at_utc)
  time <- as.POSIXct(utc, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
  label <- format(time, "%Y-%m-%d", tz = "Asia/Kolkata")
  url <- cnbcText(row$source_url, "")
  handle <- c(cnbctv18live = "CNBCTV18Live", etnowlive = "ETNOWlive")[tolower(cnbcText(row$account, "CNBCTV18Live"))]
  safe <- !is.na(handle) &&
    grepl(paste0("^https://(x\\.com|twitter\\.com)/", handle, "/status/[0-9]+$"), url) &&
    identical(sub(".*/", "", url), as.character(row$tweet_id))
  if(safe) htmltools::tags$a(label, href = url, target = "_blank", rel = "noopener noreferrer") else label
}

# Present each attributed statement with its unchanged rating, targets and commentary.
cnbcStatementRow <- function(row) {
  tags <- htmltools::tags
  attribution <- tags$div(tags$strong(cnbcText(row$speaker_entity,
    cnbcText(row$speaker_name, "Speaker unspecified"))))
  if(!is.na(row$speaker_name) && nzchar(row$speaker_name) &&
     !identical(row$speaker_name, row$speaker_entity)) {
    attribution <- htmltools::tagList(attribution, tags$div(row$speaker_name))
  }
  if(!is.na(row$speaker_designation) && nzchar(row$speaker_designation)) {
    attribution <- htmltools::tagList(attribution, tags$div(row$speaker_designation))
  }
  terms <- tags$div(tags$strong(cnbcText(row$call)))
  if(!is.na(row$price_target)) {
    terms <- htmltools::tagList(terms,
      tags$div(paste("Target:", cnbcPrice(row$price_target, row$target_currency))))
    if(!is.na(row$previous_target)) {
      terms <- htmltools::tagList(terms,
        tags$div(paste("Previous target:", cnbcPrice(row$previous_target, row$target_currency))))
    }
    if(!is.na(row$target_action) && nzchar(row$target_action)) {
      terms <- htmltools::tagList(terms, tags$div(paste("Target action:", row$target_action)))
    }

  }
  if(!is.na(row$horizon) && nzchar(row$horizon)) {
    terms <- htmltools::tagList(terms, tags$div(paste("Horizon:", row$horizon)))
  }
  tags$tr(tags$td(cnbcPublished(row), cnbcSourceTag(row)), tags$td(attribution), tags$td(terms),
    tags$td(cnbcText(row$what_said)))
}

# Build a static, escaped, responsive section; keep non-rating commentary separate.
cnbcStatementsHtml <- function(result) {
  tags <- htmltools::tags
  heading <- tags$h2("CNBC-TV18 and ET NOW: ratings, targets and commentary")
  if(result$status != "ok" || nrow(result$data) == 0) {
    return(tags$section(class = "cnbc-statements", heading,
      tags$p(role = if(result$status == "ok") "status" else "alert", result$message)))
  }
  data <- result$data[!result$data$is_management, , drop = FALSE]
  content <- list()
  for(recommendations in c(TRUE, FALSE)) {
    part <- data[data$is_recommendation == recommendations, , drop = FALSE]
    if(nrow(part) == 0) next
    rows <- lapply(seq_len(nrow(part)), function(i) cnbcStatementRow(part[i, , drop = FALSE]))
    content <- c(content, list(
      tags$h3(if(recommendations) "Ratings and targets" else "Other company commentary (not broker ratings)"),
      tags$div(class = "cnbc-table-scroll", tags$table(class = "cnbc-table",
        tags$thead(tags$tr(tags$th("Published / source (IST)"), tags$th("Speaker / affiliation"),
          tags$th("Rating / target"), tags$th("Commentary"))), tags$tbody(rows)))))
  }
  tags$section(class = "cnbc-statements", heading,
    tags$style(".cnbc-table-scroll{overflow-x:auto;margin-bottom:20px}.cnbc-table{width:100%;min-width:850px;border-collapse:collapse;font-size:14px}.cnbc-table th,.cnbc-table td{padding:10px;vertical-align:top;border:1px solid #ddd;overflow-wrap:anywhere}.cnbc-table th{background:#eef3f6}.cnbc-table th:nth-child(1){width:16%}.cnbc-table th:nth-child(2){width:17%}.cnbc-table th:nth-child(3){width:24%}.cnbc-table small{display:block;margin-top:8px;color:#555}"),
    tags$p("Extracted from CNBC-TV18 and ET NOW posts; ratings and targets are as published, not current consensus. OCR may contain errors. Speaker attribution is retained; not all speakers are brokers. These statements are separate from the Broker Narrative and Broker Timeline and have no calculated performance or outcomes."),
    content)
}

# Render management comments grouped by person and IST day, retaining every source.
cnbcManagementHtml <- function(result) {
  tags <- htmltools::tags
  heading <- tags$h2("Management comments")
  if(result$status != "ok") {
    return(tags$section(class = "cnbc-management", heading, tags$p(role = "alert", result$message)))
  }
  data <- result$data[result$data$is_management, , drop = FALSE]
  if(nrow(data) == 0) {
    return(tags$section(class = "cnbc-management", heading,
      tags$p(role = "status", "No recorded management comments with an explicit designation and affiliation for this ticker.")))
  }
  # Group on the IST calendar day and normalized person, not the UTC date.
  utc <- sub("(\\+00:00|Z)$", "", data$published_at_utc)
  times <- as.POSIXct(utc, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
  days <- format(times, "%Y-%m-%d", tz = "Asia/Kolkata")
  people <- tolower(gsub("[[:space:]]+", " ", trimws(data$speaker_name)))
  unnamed <- is.na(people) | !nzchar(people)
  people <- paste0("person:", people)
  people[unnamed] <- paste0("affiliation:", tolower(trimws(data$speaker_entity[unnamed])))
  # Keep malformed dates or unattributed records separate rather than guessing identities.
  keys <- paste(days, people, sep = "\r")
  unsafe <- is.na(days) | unnamed
  keys[unsafe] <- paste0("unattributed:", which(unsafe))
  groups <- lapply(unique(keys), function(key) which(keys == key))
  rows <- lapply(groups, function(indices) {
    part <- data[indices, , drop = FALSE]
    row <- part[1, , drop = FALSE]
    sources <- part[!duplicated(part[c("tweet_id", "source_url")]), , drop = FALSE]
    links <- lapply(seq_len(nrow(sources)), function(i) {
      link <- cnbcPublished(sources[i, , drop = FALSE])
      if(i > 1 && inherits(link, "shiny.tag")) link$children <- list(paste("Source", i))
      tags$div(link, cnbcSourceTag(sources[i, , drop = FALSE]))
    })
    affiliations <- unique(part[c("speaker_entity", "speaker_designation")])
    attribution <- lapply(seq_len(nrow(affiliations)), function(i) {
      tags$div(tags$div(cnbcText(affiliations$speaker_entity[i])),
        tags$div(cnbcText(affiliations$speaker_designation[i])))
    })
    comments <- lapply(seq_len(nrow(part)), function(i) tags$li(cnbcText(part$what_said[i])))
    tags$tr(tags$td(links),
      tags$td(tags$strong(cnbcText(trimws(row$speaker_name), "Company management")), attribution),
      tags$td(tags$ul(comments)))
  })
  tags$section(class = "cnbc-management", heading,
    tags$p("Company-related comments from CNBC-TV18 and ET NOW posts in x-stream. Speakers are management of the displayed affiliation, not necessarily management of this company. Only explicit executive designations and affiliations are included; analyst, broker and investment-manager commentary remains separate. OCR may contain errors."),
    tags$style(".cnbc-management table{width:100%;border-collapse:collapse;font-size:14px}.cnbc-management th,.cnbc-management td{padding:10px;vertical-align:top;border:1px solid #ddd;overflow-wrap:anywhere}.cnbc-management th{background:#eef3f6}.cnbc-management th:first-child{width:19%}.cnbc-management th:nth-child(2){width:23%}@media(max-width:600px){.cnbc-management table,.cnbc-management tbody,.cnbc-management tr,.cnbc-management td{display:block}.cnbc-management thead{display:none}.cnbc-management tr{margin-bottom:16px}.cnbc-management td+td{border-top:0}}"),
    tags$table(tags$thead(tags$tr(tags$th("Published / source (IST)"),
      tags$th("Speaker / affiliation / designation"), tags$th("Commentary"))), tags$tbody(rows)))
}
