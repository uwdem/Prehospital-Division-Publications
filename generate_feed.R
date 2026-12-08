# generate_feed.R
# Queries the Scopus API for publications by specified authors (via AU-ID)
# and generates an RSS XML feed file.
#
# Scopus is used only to FIND the division's articles. Each article is then
# enriched by DOI from two free sources:
#   - PubMed (NCBI E-utilities): PubMed link, full author list, abstract
#   - Crossref: publication date (online-first), plus authors/abstract for
#     articles that are not in PubMed
# Fallback order for each field:
#   link     : PubMed  -> doi.org      -> Scopus record
#   authors  : PubMed  -> Crossref     -> Scopus first author
#   abstract : PubMed  -> Crossref     -> (none)
#   date     : Crossref (earliest of online/print) -> PubMed electronic date
#              -> Scopus cover date
#
# Required environment variable: SCOPUS_API_KEY
# Optional environment variables:
#   CONTACT_EMAIL  - contact email sent to NCBI and Crossref, as both request
#                    (CROSSREF_MAILTO is also accepted for backward compatibility)
#   NCBI_API_KEY   - raises the PubMed rate limit from 3 to 10 requests/second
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

feed_title         <- "Prehospital Division Publications"
feed_description   <- "Recent publications from the UW Prehospital Division."
feed_link          <- "https://uwdem.github.io/Prehospital-Division-Publications/feed.xml"
max_per_author     <- 25
abstract_max_chars <- 400   # length of the abstract excerpt; use Inf for the full abstract

contact_email <- Sys.getenv("CONTACT_EMAIL", Sys.getenv("CROSSREF_MAILTO"))
ncbi_api_key  <- Sys.getenv("NCBI_API_KEY")
user_agent    <- if (nchar(contact_email) > 0) {
  paste0("PrehospitalPubsFeed/1.1 (mailto:", contact_email, ")")
} else {
  "PrehospitalPubsFeed/1.1"
}

# --- General helpers ---------------------------------------------------------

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

# Collapse runs of whitespace/newlines into single spaces
squish <- function(x) trimws(gsub("\\s+", " ", x))

# First character of a string that is NA, NULL or "" counts as empty
is_blank <- function(x) is.null(x) || length(x) == 0 || is.na(x[1]) || nchar(x[1]) == 0

safe_as_date <- function(x) {
  if (is_blank(x)) return(as.Date(NA))
  tryCatch(as.Date(x), error = function(e) as.Date(NA))
}

ymd_to_date <- function(y, m = NA, d = NA) {
  y <- suppressWarnings(as.integer(y))
  if (is.na(y)) return(as.Date(NA))
  m <- suppressWarnings(as.integer(m)); if (is.na(m)) m <- 1L
  d <- suppressWarnings(as.integer(d)); if (is.na(d)) d <- 1L
  safe_as_date(sprintf("%04d-%02d-%02d", y, m, d))
}

# Shorten text to at most n characters, cutting at a word boundary
truncate_text <- function(x, n) {
  if (is_blank(x) || nchar(x) <= n) return(x)
  cut <- substr(x, 1, n)
  cut <- sub("\\s+\\S*$", "", cut)          # drop the partial last word
  cut <- sub("[[:punct:]]+$", "", cut)      # drop trailing comma/period etc.
  paste0(cut, "…")
}

# "Michael J." -> "MJ";  "Mary-Kate" -> "MK"
initials_of <- function(given) {
  if (is_blank(given)) return("")
  parts <- strsplit(given, "[[:space:].-]+")[[1]]
  parts <- parts[nchar(parts) > 0]
  paste(toupper(substr(parts, 1, 1)), collapse = "")
}

# --- Crossref ----------------------------------------------------------------

crossref_fetch <- function(doi) {
  if (is_blank(doi)) return(NULL)
  url <- paste0("https://api.crossref.org/works/", utils::URLencode(doi, reserved = TRUE))
  resp <- tryCatch(
    request(url) |>
      req_user_agent(user_agent) |>
      req_retry(max_tries = 3) |>
      req_error(is_error = function(resp) FALSE) |>
      req_perform(),
    error = function(e) NULL
  )
  if (is.null(resp) || resp_status(resp) != 200) return(NULL)
  tryCatch(resp_body_json(resp)[["message"]], error = function(e) NULL)
}

# Crossref dates look like {"date-parts": [[2024, 3, 15]]}; month/day may be missing
date_from_parts <- function(field) {
  parts <- field[["date-parts"]][[1]]
  if (is.null(parts) || length(parts) == 0 || is.null(parts[[1]])) return(as.Date(NA))
  ymd_to_date(parts[[1]],
              if (length(parts) >= 2) parts[[2]] %||% NA else NA,
              if (length(parts) >= 3) parts[[3]] %||% NA else NA)
}

# Earliest of published-online / published-print, else "issued"
crossref_best_date <- function(msg) {
  if (is.null(msg)) return(as.Date(NA))
  candidates <- c(date_from_parts(msg[["published-online"]]),
                  date_from_parts(msg[["published-print"]]))
  candidates <- candidates[!is.na(candidates)]
  if (length(candidates) > 0) return(min(candidates))
  date_from_parts(msg[["issued"]])
}

# Authors formatted PubMed-style: "Spigner MJ, Lohmeier M, ..."
crossref_authors <- function(msg) {
  authors <- msg[["author"]]
  if (is.null(authors) || length(authors) == 0) return("")
  names <- vapply(authors, function(a) {
    if (!is.null(a[["family"]])) {
      squish(paste(a[["family"]], initials_of(a[["given"]] %||% "")))
    } else {
      a[["name"]] %||% ""                       # group/consortium authors
    }
  }, character(1))
  paste(names[nchar(names) > 0], collapse = ", ")
}

crossref_journal <- function(msg) {
  ct <- msg[["container-title"]]
  if (is.null(ct) || length(ct) == 0) return("")
  squish(as.character(ct[[1]]))
}

# Crossref abstracts are JATS XML (e.g. "<jats:p>...</jats:p>"); strip the tags
crossref_abstract <- function(msg) {
  abs <- msg[["abstract"]]
  if (is_blank(abs)) return("")
  abs <- gsub("<jats:title>[^<]*</jats:title>", " ", abs)   # drop "Abstract" headings
  abs <- gsub("<[^>]+>", " ", abs)
  abs <- xml_text(read_html(paste0("<p>", abs, "</p>")))   # decode &amp; etc.
  squish(abs)
}

# --- PubMed (NCBI E-utilities) -----------------------------------------------

eutils_post <- function(endpoint, params) {
  params$tool <- "PrehospitalPubsFeed"
  if (nchar(contact_email) > 0) params$email   <- contact_email
  if (nchar(ncbi_api_key)  > 0) params$api_key <- ncbi_api_key

  resp <- tryCatch(
    request(paste0("https://eutils.ncbi.nlm.nih.gov/entrez/eutils/", endpoint)) |>
      req_user_agent(user_agent) |>
      req_body_form(!!!params) |>
      req_retry(max_tries = 3) |>
      req_error(is_error = function(resp) FALSE) |>
      req_perform(),
    error = function(e) { warning("PubMed request failed: ", conditionMessage(e)); NULL }
  )
  # NCBI allows 3 requests/second without a key, 10 with one
  Sys.sleep(if (nchar(ncbi_api_key) > 0) 0.15 else 0.4)

  if (is.null(resp)) return(NULL)
  if (resp_status(resp) != 200) {
    warning(glue("PubMed {endpoint} returned status {resp_status(resp)}"))
    return(NULL)
  }
  resp
}

# Find PMIDs for a vector of DOIs (searched 50 at a time with the [aid] field)
pubmed_pmids_for_dois <- function(dois) {
  dois  <- unique(gsub('"', "", dois[nchar(dois) > 0]))
  pmids <- character(0)
  if (length(dois) == 0) return(pmids)
  for (chunk in split(dois, ceiling(seq_along(dois) / 50))) {
    term <- paste0('"', chunk, '"[aid]', collapse = " OR ")
    resp <- eutils_post("esearch.fcgi",
                        list(db = "pubmed", term = term, retmax = 500, retmode = "json"))
    if (is.null(resp)) next
    ids <- resp_body_json(resp)[["esearchresult"]][["idlist"]]
    pmids <- c(pmids, unlist(ids))
  }
  unique(pmids)
}

# Pull what we need out of one <PubmedArticle> node
parse_pubmed_article <- function(node) {
  art <- xml_find_first(node, "./MedlineCitation/Article")

  pmid <- xml_text(xml_find_first(node, "./MedlineCitation/PMID"))

  # DOIs: the article's own IDs only (not the DOIs in its reference list)
  dois <- c(xml_text(xml_find_all(node, "./PubmedData/ArticleIdList/ArticleId[@IdType='doi']")),
            xml_text(xml_find_all(art,  "./ELocationID[@EIdType='doi']")))
  dois <- unique(tolower(trimws(dois)))

  # Authors: "LastName Initials", or the group name for collective authors
  author_nodes <- xml_find_all(art, "./AuthorList/Author")
  authors <- vapply(author_nodes, function(a) {
    coll <- xml_find_first(a, "./CollectiveName")
    if (!inherits(coll, "xml_missing")) return(squish(xml_text(coll)))
    last <- xml_text(xml_find_first(a, "./LastName"))
    ini  <- xml_text(xml_find_first(a, "./Initials"))
    if (is.na(last)) return("")
    squish(paste(last, if (is.na(ini)) "" else ini))
  }, character(1))
  authors <- paste(authors[nchar(authors) > 0], collapse = ", ")

  journal <- squish(xml_text(xml_find_first(art, "./Journal/Title")))
  if (is.na(journal)) journal <- ""

  # Abstract: structured abstracts have several <AbstractText> sections
  abstract <- squish(paste(xml_text(xml_find_all(art, "./Abstract/AbstractText")),
                           collapse = " "))

  # Electronic publication date, if PubMed has one
  ed <- xml_find_first(art, "./ArticleDate[@DateType='Electronic']")
  epub_date <- if (inherits(ed, "xml_missing")) as.Date(NA) else
    ymd_to_date(xml_text(xml_find_first(ed, "./Year")),
                xml_text(xml_find_first(ed, "./Month")),
                xml_text(xml_find_first(ed, "./Day")))

  list(pmid = pmid, dois = dois, authors = authors, journal = journal,
       abstract = abstract, epub_date = epub_date)
}

parse_pubmed_xml <- function(xml_string) {
  doc <- read_xml(xml_string)
  lapply(xml_find_all(doc, "//PubmedArticle"), parse_pubmed_article)
}

# Returns a list keyed by lower-case DOI, each element from parse_pubmed_article()
pubmed_lookup <- function(dois) {
  pmids <- pubmed_pmids_for_dois(dois)
  message(glue("  PubMed matched {length(pmids)} PMIDs"))
  out <- list()
  if (length(pmids) == 0) return(out)
  for (chunk in split(pmids, ceiling(seq_along(pmids) / 200))) {
    resp <- eutils_post("efetch.fcgi",
                        list(db = "pubmed", id = paste(chunk, collapse = ","),
                             rettype = "xml", retmode = "xml"))
    if (is.null(resp)) next
    records <- tryCatch(parse_pubmed_xml(resp_body_string(resp)),
                        error = function(e) { warning("Could not parse PubMed XML"); list() })
    for (rec in records) for (d in rec$dois) out[[d]] <- rec
  }
  out
}

# --- Scopus ------------------------------------------------------------------

# First author from the Scopus record (the Search API's standard view does
# not include the full author list). Used only as a last resort.
scopus_authors <- function(entry) entry[["dc:creator"]] %||% "Unknown Author"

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

# --- RSS item ----------------------------------------------------------------

build_item <- function(entry) {
  title    <- xml_escape(squish(safe_get(entry, "dc:title", "Untitled")))
  doi      <- safe_get(entry, "prism:doi", "")
  journal  <- safe_get(entry, "journal_full", safe_get(entry, "prism:publicationName", ""))
  eid      <- safe_get(entry, "eid", "")
  pmid     <- safe_get(entry, "pmid", "")
  authors  <- safe_get(entry, "authors_full", "")
  abstract <- safe_get(entry, "abstract_full", "")

  # Link: PubMed, else DOI, else Scopus
  if (nchar(pmid) > 0) {
    link <- paste0("https://pubmed.ncbi.nlm.nih.gov/", pmid, "/")
  } else if (nchar(doi) > 0) {
    link <- paste0("https://doi.org/", doi)
  } else if (nchar(eid) > 0) {
    link <- paste0("https://www.scopus.com/record/display.uri?eid=", eid, "&origin=resultslist")
  } else {
    link <- safe_get(entry, "prism:url", "#")
  }

  # Stable ID that does not change if the link later switches to PubMed
  guid <- if (nchar(doi) > 0) paste0("doi:", tolower(doi)) else
          if (nchar(eid) > 0) paste0("scopus:", eid) else link

  # Description (HTML). Journal name first, then the abstract excerpt, so that
  # readers which show only the first few words (e.g. the WordPress RSS block)
  # show both. The " <br />" keeps a space between words when tags are stripped.
  parts <- character(0)
  if (nchar(journal) > 0)  parts <- c(parts, paste0("<em>", xml_escape(journal), "</em>."))
  if (nchar(abstract) > 0) parts <- c(parts, xml_escape(truncate_text(abstract, abstract_max_chars)))
  cite <- character(0)
  if (nchar(doi) > 0)     cite <- c(cite, paste0("DOI: <a href=\"https://doi.org/", xml_escape(doi),
                                                 "\">", xml_escape(doi), "</a>"))
  if (nchar(pmid) > 0)    cite <- c(cite, paste0("PMID: ", pmid))
  desc_body <- paste(parts, collapse = " <br />")
  if (length(cite) > 0) {
    sep <- if (nchar(desc_body) > 0) " <br /><br />" else ""
    desc_body <- paste0(desc_body, sep, paste(cite, collapse = ". "))
  }

  # Omit <pubDate> when unknown (an empty <pubDate></pubDate> is invalid RSS)
  pub_date_xml <- ""
  parsed_date <- safe_as_date(safe_get(entry, "pub_date", ""))
  if (!is.na(parsed_date)) {
    pub_date_xml <- paste0("\n  <pubDate>",
                           format(parsed_date, "%a, %d %b %Y 00:00:00 +0000"),
                           "</pubDate>")
  }

  as.character(glue("    <item>
      <title>{title}</title>
      <link>{xml_escape(link)}</link>
      <description><![CDATA[{desc_body}]]></description>
      <dc:creator>{xml_escape(authors)}</dc:creator>{pub_date_xml}
      <guid isPermaLink=\"false\">{xml_escape(guid)}</guid>
    </item>"))
}

# Only run the pipeline when executed with Rscript. This lets you source()
# the file to test the helper functions above without calling the APIs.
if (sys.nframe() == 0L) {

api_key <- Sys.getenv("SCOPUS_API_KEY")
if (nchar(api_key) == 0) {
  stop("SCOPUS_API_KEY environment variable is not set.")
}

# --- 1. Find articles in Scopus ----------------------------------------------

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

# --- 2. Look up PubMed records (batched) -------------------------------------

message("Looking up articles in PubMed...")
all_dois <- vapply(unique_entries, function(e) e[["prism:doi"]] %||% "", character(1))
pubmed   <- pubmed_lookup(all_dois)

# --- 3. Fill in date, authors, abstract, PMID for each article ---------------

message("Looking up articles in Crossref and combining sources...")
n_pm <- 0L; n_cr_date <- 0L
for (i in seq_along(unique_entries)) {
  e   <- unique_entries[[i]]
  doi <- e[["prism:doi"]] %||% ""
  pm  <- if (nchar(doi) > 0) pubmed[[tolower(doi)]] else NULL
  cr  <- crossref_fetch(doi)
  if (!is.null(pm)) n_pm <- n_pm + 1L

  # Date
  d <- crossref_best_date(cr)
  if (!is.na(d)) n_cr_date <- n_cr_date + 1L
  if (is.na(d) && !is.null(pm)) d <- pm$epub_date
  if (is.na(d)) d <- safe_as_date(e[["prism:coverDate"]])

  # Authors
  authors <- if (!is.null(pm) && nchar(pm$authors) > 0) pm$authors else ""
  if (nchar(authors) == 0 && !is.null(cr)) authors <- crossref_authors(cr)
  if (nchar(authors) == 0) authors <- scopus_authors(e)

  # Journal: Scopus full name, else PubMed, else Crossref
  journal <- squish(e[["prism:publicationName"]] %||% "")
  if (nchar(journal) == 0 && !is.null(pm)) journal <- pm$journal
  if (nchar(journal) == 0 && !is.null(cr)) journal <- crossref_journal(cr)

  # Abstract
  abstract <- if (!is.null(pm)) pm$abstract else ""
  if (nchar(abstract) == 0 && !is.null(cr)) abstract <- crossref_abstract(cr)

  unique_entries[[i]][["pub_date"]]      <- if (is.na(d)) "" else format(d, "%Y-%m-%d")
  unique_entries[[i]][["authors_full"]]  <- authors
  unique_entries[[i]][["journal_full"]]  <- journal
  unique_entries[[i]][["abstract_full"]] <- abstract
  unique_entries[[i]][["pmid"]]          <- if (!is.null(pm)) pm$pmid else ""
  Sys.sleep(0.1)
}
message(glue("  In PubMed: {n_pm} of {length(unique_entries)}; ",
             "Crossref dates: {n_cr_date} of {length(unique_entries)}."))

# Sort by resolved publication date (newest first; unknown dates last)
dates <- as.Date(vapply(unique_entries,
                        function(e) if (nchar(e$pub_date) > 0) e$pub_date else NA_character_,
                        character(1)))
unique_entries <- unique_entries[order(dates, decreasing = TRUE, na.last = TRUE)]

# --- 4. Build RSS XML --------------------------------------------------------

items_xml <- vapply(unique_entries, build_item, character(1))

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

# --- 5. Write Output ---------------------------------------------------------

dir.create("docs", showWarnings = FALSE)
writeLines(rss_xml, "docs/feed.xml", useBytes = TRUE)
message(glue("RSS feed written to docs/feed.xml with {length(unique_entries)} items."))
message("Done!")

}
