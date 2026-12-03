# generate_feed.R
# Queries the Scopus API for publications by specified authors (via AU-ID)
# and generates an RSS XML feed file.
#
# Publication dates: Scopus's prism:coverDate is the *issue* (cover) date,
# not the date the article actually appeared. For online-first articles this
# can be months off (often in the future). This script therefore looks up each
# DOI in Crossref and uses the earliest of the online / print publication
# dates, falling back to the Scopus cover date only when Crossref has nothing.
#
# Required environment variable: SCOPUS_API_KEY
# Optional environment variable: CROSSREF_MAILTO (a contact email; Crossref
#   routes requests that include one to its faster "polite" pool)
# Output: docs/feed.xml (served by GitHub Pages)

library(httr2)
library(xml2)
library(glue)

`%||%` <- function(x, y) if (is.null(x)) y else x

# RSS dates must use English day/month names regardless of the server locale
invisible(Sys.setlocale("LC_TIME", "C"))

# --- Configuration -----------------------------------------------------------

# Scopus Author IDs (used for querying and filtering authors)
author_map <- list(
  "57212495960" = "Spigner M.",
  "57031978800" = "Gussick M.",
  "57190754112" = "Lohmeier M.",
  "55314929900" = "Mancera M.",
  "56943490400" = "Genthe N.",
  "57201460258" = "Tschautscher C.",
  "55635899500" = "Bernardoni B.",
  "57207298867" = "Cathers D.",
  "57201897308" = "Newberry R.",
  "56012093400" = "Kim M.",
  "57221073727" = "Kim M."
)

author_ids <- names(author_map)

feed_title       <- "Prehospital Division Publications"
feed_description <- "Recent publications from the UW Prehospital Division."
feed_link        <- "https://uwdem.github.io/Prehospital-Division-Publications/feed.xml"
max_per_author   <- 25

crossref_mailto  <- Sys.getenv("CROSSREF_MAILTO")

# --- Helper functions --------------------------------------------------------

safe_get <- function(entry, field, default = "") {
  val <- entry[[field]]
  if (is.null(val)) default else as.character(val)
}

xml_escape <- function(text) {
  text <- gsub("&",  "&amp;",  text, fixed = TRUE)
  text <- gsub("<",  "&lt;",   text, fixed = TRUE)
  text <- gsub(">",  "&gt;",   text, fixed = TRUE)
  text <- gsub("\"", "&quot;", text, fixed = TRUE)
  text <- gsub("'",  "&apos;", text, fixed = TRUE)
  text
}

safe_as_date <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x) || nchar(x) == 0) return(as.Date(NA))
  tryCatch(as.Date(x), error = function(e) as.Date(NA))
}

# Crossref dates look like {"date-parts": [[2024, 3, 15]]}; month and/or day
# can be missing, in which case we pad with 1 (e.g. 2024 -> 2024-01-01).
date_from_parts <- function(field) {
  parts <- field[["date-parts"]][[1]]
  if (is.null(parts) || length(parts) == 0 || is.null(parts[[1]])) {
    return(as.Date(NA))
  }
  y <- as.integer(parts[[1]])
  m <- if (length(parts) >= 2 && !is.null(parts[[2]])) as.integer(parts[[2]]) else 1L
  d <- if (length(parts) >= 3 && !is.null(parts[[3]])) as.integer(parts[[3]]) else 1L
  safe_as_date(sprintf("%04d-%02d-%02d", y, m, d))
}

# Pick the best publication date out of a Crossref "message" object:
# earliest of published-online / published-print, else "issued".
crossref_best_date <- function(msg) {
  candidates <- c(
    date_from_parts(msg[["published-online"]]),
    date_from_parts(msg[["published-print"]])
  )
  candidates <- candidates[!is.na(candidates)]
  if (length(candidates) > 0) return(min(candidates))
  date_from_parts(msg[["issued"]])
}

get_crossref_date <- function(doi) {
  if (nchar(doi) == 0) return(as.Date(NA))

  url <- paste0("https://api.crossref.org/works/",
                utils::URLencode(doi, reserved = TRUE))

  ua <- if (nchar(crossref_mailto) > 0) {
    paste0("PrehospitalPubsFeed/1.0 (mailto:", crossref_mailto, ")")
  } else {
    "PrehospitalPubsFeed/1.0"
  }

  resp <- tryCatch(
    request(url) |>
      req_user_agent(ua) |>
      req_retry(max_tries = 3) |>
      req_error(is_error = function(resp) FALSE) |>
      req_perform(),
    error = function(e) NULL
  )

  if (is.null(resp) || resp_status(resp) != 200) return(as.Date(NA))

  msg <- tryCatch(resp_body_json(resp)[["message"]], error = function(e) NULL)
  if (is.null(msg)) return(as.Date(NA))
  crossref_best_date(msg)
}

# Extract ALL authors from entry's author list.
# NOTE: the Scopus Search API only returns the "author" array in the COMPLETE
# view, which this script does not request. In the default view this falls
# back to dc:creator (first author only).
get_all_authors <- function(entry) {
  authors <- entry[["author"]]

  if (is.null(authors)) {
    return(entry[["dc:creator"]] %||% "Unknown Author")
  }

  all_names <- sapply(authors, function(a) a[["authname"]] %||% "")
  all_names <- all_names[nchar(all_names) > 0]

  if (length(all_names) == 0) {
    return(entry[["dc:creator"]] %||% "Unknown Author")
  }

  paste(all_names, collapse = ", ")
}

# --- Query Scopus API (one author at a time) ---------------------------------

query_author <- function(au_id, api_key) {
  query <- paste0("AU-ID(", au_id, ")")
  message(glue("  Querying {query}..."))

  resp <- request("https://api.elsevier.com/content/search/scopus") |>
    req_url_query(
      query = query,
      count = max_per_author,
      sort  = "-coverDate"
    ) |>
    req_headers(
      `X-ELS-APIKey` = api_key,
      Accept         = "application/json"
    ) |>
    req_error(is_error = function(resp) FALSE) |>
    req_perform()

  status <- resp_status(resp)

  if (status != 200) {
    body <- resp_body_string(resp)
    warning(glue("AU-ID {au_id} returned status {status}: {body}"))
    return(list())
  }

  data <- resp_body_json(resp)
  entries <- data[["search-results"]][["entry"]]

  if (is.null(entries) || length(entries) == 0) {
    return(list())
  }
  if (length(entries) == 1 && !is.null(entries[[1]][["error"]])) {
    return(list())
  }

  message(glue("    Found {length(entries)} articles"))
  return(entries)
}

# Only run the pipeline when executed with Rscript. This lets you source()
# the file to test the helper functions above without calling the APIs.
if (sys.nframe() == 0L) {

api_key <- Sys.getenv("SCOPUS_API_KEY")
if (nchar(api_key) == 0) {
  stop("SCOPUS_API_KEY environment variable is not set.")
}

message("Querying Scopus API for each author...")
all_entries <- list()
for (au_id in author_ids) {
  entries <- query_author(au_id, api_key)
  all_entries <- c(all_entries, entries)
  Sys.sleep(0.5)
}

# Deduplicate by DOI or title (DOIs compared case-insensitively)
seen <- character(0)
unique_entries <- list()
for (entry in all_entries) {
  doi   <- tolower(entry[["prism:doi"]] %||% "")
  title <- entry[["dc:title"]]  %||% ""
  key   <- if (nchar(doi) > 0) doi else title

  if (nchar(key) > 0 && !(key %in% seen)) {
    seen <- c(seen, key)
    unique_entries <- c(unique_entries, list(entry))
  }
}

message(glue("Total unique articles: {length(unique_entries)}"))

# --- Resolve publication dates -----------------------------------------------

message("Looking up publication dates in Crossref...")
n_crossref <- 0L
for (i in seq_along(unique_entries)) {
  e   <- unique_entries[[i]]
  doi <- e[["prism:doi"]] %||% ""

  d <- get_crossref_date(doi)
  if (!is.na(d)) {
    n_crossref <- n_crossref + 1L
  } else {
    d <- safe_as_date(e[["prism:coverDate"]])   # fallback: Scopus cover date
  }

  # Stored as "YYYY-MM-DD" (or "" if unknown) for sorting and output
  unique_entries[[i]][["pub_date"]] <- if (is.na(d)) "" else format(d, "%Y-%m-%d")
  Sys.sleep(0.1)
}
message(glue("  Crossref dates found for {n_crossref} of {length(unique_entries)} articles ",
             "(the rest use the Scopus cover date)."))

# Sort by resolved publication date (newest first; unknown dates last)
dates <- as.Date(vapply(unique_entries,
                        function(e) if (nchar(e$pub_date) > 0) e$pub_date else NA_character_,
                        character(1)))
unique_entries <- unique_entries[order(dates, decreasing = TRUE, na.last = TRUE)]

# --- Build RSS XML ------------------------------------------------------------

items_xml <- vapply(unique_entries, function(entry) {
  title   <- xml_escape(safe_get(entry, "dc:title", "Untitled"))
  doi     <- safe_get(entry, "prism:doi", "")
  journal <- safe_get(entry, "prism:publicationName", "")
  eid     <- safe_get(entry, "eid", "")
  date    <- safe_get(entry, "pub_date", "")

  all_authors <- get_all_authors(entry)

  # Build link
  if (nchar(eid) > 0) {
    link <- paste0("https://www.scopus.com/record/display.uri?eid=", eid, "&amp;origin=resultslist")
  } else if (nchar(doi) > 0) {
    link <- xml_escape(paste0("https://doi.org/", doi))
  } else {
    link <- xml_escape(safe_get(entry, "prism:url", "#"))
  }

  desc_body <- ""
  if (nchar(journal) > 0) desc_body <- paste0(journal, "<br />")
  if (nchar(doi) > 0)     desc_body <- paste0(desc_body, "DOI: ", doi)

  # Omit <pubDate> entirely when unknown (an empty <pubDate></pubDate> is invalid RSS)
  pub_date_xml <- ""
  parsed_date <- safe_as_date(date)
  if (!is.na(parsed_date)) {
    pub_date_xml <- paste0("\n      <pubDate>",
                           format(parsed_date, "%a, %d %b %Y 00:00:00 +0000"),
                           "</pubDate>")
  }

  as.character(glue("    <item>
      <title>{title}</title>
      <link>{link}</link>
      <description><![CDATA[{desc_body}]]></description>
      <dc:creator><![CDATA[{all_authors}]]></dc:creator>{pub_date_xml}
      <guid isPermaLink=\"true\">{link}</guid>
    </item>"))
}, character(1))

build_date <- format(Sys.time(), "%a, %d %b %Y %H:%M:%S +0000", tz = "UTC")

rss_xml <- glue('<?xml version="1.0" encoding="UTF-8"?>
<rss version="2.0" xmlns:atom="http://www.w3.org/2005/Atom" xmlns:dc="http://purl.org/dc/elements/1.1/">
<channel>
    <title>{xml_escape(feed_title)}</title>
    <link>{feed_link}</link>
    <description>{xml_escape(feed_description)}</description>
    <lastBuildDate>{build_date}</lastBuildDate>
    <atom:link href="{feed_link}" rel="self" type="application/rss+xml"/>
{paste(items_xml, collapse = "\n")}
  </channel>
</rss>')

# Stop (instead of publishing a broken feed) if the XML is malformed
invisible(xml2::read_xml(rss_xml))

# --- Write Output -------------------------------------------------------------

dir.create("docs", showWarnings = FALSE)
writeLines(rss_xml, "docs/feed.xml", useBytes = TRUE)
message(glue("RSS feed written to docs/feed.xml with {length(unique_entries)} items."))
message("Done!")

}
