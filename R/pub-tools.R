# Tools for maintaining cv-web/data/publications.bib, the master list of
# peer-reviewed journal articles used by the website, the CV, the annual
# evaluations, and the promotion documents.
#
#   find_new_pubs()  journal articles OpenAlex lists for you that are not in the bib
#   add_pub(doi)     append an article to the bib, with metadata from Crossref
#   check_bib()      flag entries without a DOI, with initials-only names, or duplicated
#
# How to use them: cv-web/make_pub_list.qmd.
#
# Rules for the bib file:
#   * Nothing regenerates it. Add articles with add_pub() and fix anything by
#     editing the file; your corrections stay.
#   * Never change an existing citation key: TenurePackage documents cite them.
#   * Give every entry a DOI when the article has one.

orcid_id <- "0000-0002-0614-0771"

# Items OpenAlex lists as journal articles that should not be in the bib.
# find_new_pubs() does not show these.
ignored_dois <- c(
  "10.21428/d28e8e57.c58e9bde" # The Unjournal: authors' response to evaluations
)

# Entries that have no DOI (the publication never had one). check_bib() does
# not flag these.
keys_without_doi <- c(
  "yasushishoji2008_36", # Economics Bulletin (2008) does not issue DOIs
  "brittaniedge2022_35" # symposium proceedings
)

# Entries whose initials-only author names are all any source has.
# check_bib() does not flag these.
keys_with_initials_ok <- c(
  "tdkelly2021_8" # Crossref and OpenAlex list "T.D. Kelly"
)

http_user_agent <- "pub-tools/1.0 (R)"

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

pub_bib_path <- function() {
  candidates <- c(
    "cv-web/data/publications.bib", # working directory: Website/
    "data/publications.bib", # Website/cv-web/
    "../cv-web/data/publications.bib", # Website/R/
    "Website/cv-web/data/publications.bib" # PromotionTenure/
  )
  hit <- candidates[file.exists(candidates)]
  if (length(hit) == 0) stop("Cannot find publications.bib from ", getwd())
  normalizePath(hit[1])
}

or_na <- function(x) if (is.null(x) || length(x) == 0) NA_character_ else as.character(x[[1]])

`%|na|%` <- function(x, y) if (is.na(x)) y else x
`%||%` <- function(x, y) if (is.null(x)) y else x # base R has this only from 4.4

get_json <- function(url, tries = 5) {
  handle <- curl::new_handle(useragent = http_user_agent)
  for (k in seq_len(tries)) {
    res <- curl::curl_fetch_memory(url, handle = handle)
    if (!(res$status_code %in% c(429, 503)) || k == tries) break
    Sys.sleep(2^k) # rate-limited: wait 2, 4, 8, 16 seconds
  }
  if (res$status_code != 200) stop("HTTP ", res$status_code, " from ", url, call. = FALSE)
  txt <- rawToChar(res$content)
  Encoding(txt) <- "UTF-8"
  jsonlite::fromJSON(txt, simplifyVector = FALSE)
}

clean_doi <- function(x) {
  x <- tolower(trimws(x))
  x <- sub("^https?://(dx\\.)?doi\\.org/", "", x)
  x <- sub("^doi:\\s*", "", x)
  sub("/(full|abstract|pdf|epdf|html)$", "", x) # suffixes of publisher page URLs
}

norm_title <- function(x) {
  x <- iconv(tolower(x), "UTF-8", "ASCII//TRANSLIT", sub = "")
  gsub("[^a-z0-9]", "", x)
}

# TRUE where a title matches one in `pool` (ignoring case and punctuation;
# a long title may also be a prefix of the other, e.g. a missing subtitle)
title_in <- function(titles, pool) {
  titles <- norm_title(titles)
  pool <- norm_title(pool)
  vapply(titles, function(t) {
    if (is.na(t) || !nzchar(t)) return(FALSE)
    any(t == pool) ||
      (nchar(t) > 40 && any(startsWith(pool, t))) ||
      any(nchar(pool) > 40 & startsWith(t, pool))
  }, logical(1), USE.NAMES = FALSE)
}

# a name like "N Brozović" or "DS Bullock": the given part is initials only
is_initials_only <- function(names) {
  given <- sub("\\s+\\S+$", "", trimws(names))
  grepl("^([A-Z]\\.?\\s*)+$", given) & given != trimws(names)
}

read_pubs <- function(file = pub_bib_path()) {
  n_entries <- sum(grepl("^\\s*@", readLines(file, encoding = "UTF-8", warn = FALSE)))
  bib <- suppressMessages(suppressWarnings(bib2df::bib2df(file)))
  if (nrow(bib) != n_entries) {
    stop("bib2df read ", nrow(bib), " entries but ", basename(file), " has ", n_entries)
  }
  bib
}

# DOI of each entry: the DOI field, else a DOI inside the URL
doi_of <- function(bib) {
  doi <- if ("DOI" %in% names(bib)) as.character(bib$DOI) else rep(NA_character_, nrow(bib))
  url <- if ("URL" %in% names(bib)) as.character(bib$URL) else rep("", nrow(bib))
  url[is.na(url)] <- ""
  m <- regexpr("10\\.[0-9]{4,9}/[^[:space:]?#]+", url)
  from_url <- rep(NA_character_, nrow(bib))
  from_url[m > 0] <- regmatches(url, m)
  clean_doi(ifelse(is.na(doi), from_url, doi))
}

format_entry <- function(key, fields, type = "Article") {
  keep <- vapply(fields, function(v) length(v) == 1 && !is.na(v) && nzchar(trimws(v)), logical(1))
  fields <- fields[keep]
  lines <- sprintf("  %s = {%s}", names(fields), unlist(fields))
  lines[-length(lines)] <- paste0(lines[-length(lines)], ",")
  c(sprintf("@%s{%s,", type, key), lines, "}")
}

# ---------------------------------------------------------------------------
# OpenAlex and Crossref
# ---------------------------------------------------------------------------

openalex_works <- function(orcid = orcid_id) {
  base <- paste0(
    "https://api.openalex.org/works?filter=author.orcid:", orcid,
    "&per-page=200&select=doi,title,publication_date,type,primary_location"
  )
  works <- list()
  cursor <- "*"
  while (!is.null(cursor)) {
    page <- get_json(paste0(base, "&cursor=", utils::URLencode(cursor, reserved = TRUE)))
    works <- c(works, page$results)
    cursor <- if (length(page$results) > 0) page$meta$next_cursor else NULL
  }
  source_of <- function(w) w$primary_location$source
  data.frame(
    date = vapply(works, function(w) or_na(w$publication_date), ""),
    type = vapply(works, function(w) or_na(w$type), ""),
    venue = vapply(works, function(w) or_na(source_of(w)$display_name), ""),
    venue_type = vapply(works, function(w) or_na(source_of(w)$type), ""),
    title = vapply(works, function(w) or_na(w$title), ""),
    doi = clean_doi(vapply(works, function(w) or_na(w$doi), "")),
    stringsAsFactors = FALSE
  )
}

crossref_work <- function(doi) {
  get_json(paste0("https://api.crossref.org/works/", utils::URLencode(clean_doi(doi))))$message
}

# Crossref text can contain HTML tags (<i>) and entities (&amp;)
crossref_text <- function(x) {
  x <- gsub("<[^>]+>", "", x)
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  gsub("&#39;|&apos;", "'", x)
}

# Year convention of the bib: the year of the print issue when there is one,
# otherwise the year the article first appeared.
crossref_year <- function(m) {
  date <- m$`published-print` %||% m$issued
  as.integer(date$`date-parts`[[1]][[1]])
}

crossref_title <- function(m) {
  title <- crossref_text(or_na(m$title))
  subtitle <- crossref_text(or_na(m$subtitle))
  if (!is.na(subtitle) && !grepl(norm_title(subtitle), norm_title(title), fixed = TRUE)) {
    title <- paste0(title, ": ", subtitle)
  }
  trimws(gsub("\\s+", " ", title))
}

crossref_authors <- function(m) {
  vapply(m$author, function(a) {
    if (!is.null(a$family)) trimws(paste(or_na(a$given) %|na|% "", a$family)) else or_na(a$name)
  }, "")
}

# ---------------------------------------------------------------------------
# The three tools
# ---------------------------------------------------------------------------

find_new_pubs <- function(orcid = orcid_id, file = pub_bib_path()) {
  works <- openalex_works(orcid)
  bib <- read_pubs(file)
  in_bib <- (!is.na(works$doi) & works$doi %in% doi_of(bib)) | title_in(works$title, bib$TITLE)
  new <- works[!in_bib & !(works$doi %in% ignored_dois), ]
  new <- new[order(new$date, decreasing = TRUE), ]
  is_article <- new$type %in% c("article", "review", "data-paper") & new$venue_type %in% "journal"
  articles <- new[is_article, ]
  other <- new[!is_article, ]

  message(nrow(works), " works on OpenAlex for ORCID ", orcid, "; ", sum(in_bib), " are in the bib.")
  if (nrow(articles) > 0) {
    message("\nJournal articles not in the bib (add each with add_pub(\"<doi>\")):")
    for (i in seq_len(nrow(articles))) {
      a <- articles[i, ]
      message("\n  ", a$date, "  ", a$venue, "\n  ", a$title, "\n  doi: ", a$doi)
    }
  } else {
    message("\nNo journal articles are missing from the bib.")
  }
  message(
    "\n", nrow(other), " other items (preprints, conference papers, software, ...) ",
    "are not in the bib; they are in `$other` of the result."
  )
  invisible(list(articles = articles, other = other))
}

add_pub <- function(doi, file = pub_bib_path(), allow_non_journal = FALSE) {
  doi <- clean_doi(doi)
  bib <- read_pubs(file)
  if (doi %in% doi_of(bib)) stop(doi, " is already in ", basename(file), call. = FALSE)

  m <- crossref_work(doi)
  if (!identical(m$type, "journal-article") && !allow_non_journal) {
    stop(doi, " is a '", m$type, "' on Crossref, not a journal article. ",
      "Use add_pub(doi, allow_non_journal = TRUE) to add it anyway.",
      call. = FALSE
    )
  }
  title <- crossref_title(m)
  if (title_in(title, bib$TITLE)) {
    stop("An entry with this title is already in ", basename(file), call. = FALSE)
  }

  authors <- crossref_authors(m)
  year <- crossref_year(m)
  key_base <- gsub("[^a-z]", "", iconv(tolower(authors[1]), "UTF-8", "ASCII//TRANSLIT", sub = ""))
  key_num <- suppressWarnings(max(as.integer(sub(".*_", "", bib$BIBTEXKEY)), na.rm = TRUE))
  key <- paste0(key_base, year, "_", max(key_num, 0) + 1)

  entry <- format_entry(key, list(
    AUTHOR = paste(authors, collapse = " and "),
    TITLE = title,
    JOURNAL = crossref_text(or_na(m$`container-title`)),
    YEAR = as.character(year),
    VOLUME = or_na(m$volume),
    NUMBER = or_na(m$issue),
    PAGES = or_na(m$page) %|na|% or_na(m$`article-number`),
    DOI = doi
  ))
  cat(c("", entry), file = file, sep = "\n", append = TRUE)

  message("Added to ", basename(file), ":\n")
  cat(entry, sep = "\n")
  if (any(is_initials_only(authors))) {
    message(
      "\nCrossref gives only initials for: ",
      paste(authors[is_initials_only(authors)], collapse = ", "),
      ". Edit the AUTHOR field if you know the full names."
    )
  }
  invisible(key)
}

check_bib <- function(file = pub_bib_path(), quiet = FALSE) {
  bib <- read_pubs(file)
  doi <- doi_of(bib)
  problems <- character()

  no_doi <- bib$BIBTEXKEY[is.na(doi) & !(bib$BIBTEXKEY %in% keys_without_doi)]
  if (length(no_doi)) problems <- c(problems, paste("No DOI:", paste(no_doi, collapse = ", ")))

  initials <- vapply(bib$AUTHOR, function(a) any(is_initials_only(a)), logical(1))
  initials <- initials & !(bib$BIBTEXKEY %in% keys_with_initials_ok)
  if (any(initials)) {
    problems <- c(problems, paste(
      "Initials-only author names:",
      paste(bib$BIBTEXKEY[initials], collapse = ", ")
    ))
  }

  dup_doi <- unique(doi[!is.na(doi) & duplicated(doi)])
  if (length(dup_doi)) problems <- c(problems, paste("Duplicate DOI:", paste(dup_doi, collapse = ", ")))
  dup_title <- bib$BIBTEXKEY[duplicated(norm_title(bib$TITLE))]
  if (length(dup_title)) problems <- c(problems, paste("Duplicate title:", paste(dup_title, collapse = ", ")))
  dup_key <- unique(bib$BIBTEXKEY[duplicated(bib$BIBTEXKEY)])
  if (length(dup_key)) problems <- c(problems, paste("Duplicate key:", paste(dup_key, collapse = ", ")))

  if (!quiet) {
    if (length(problems)) {
      message(basename(file), ": ", paste(problems, collapse = "\n  "))
    } else {
      message(basename(file), ": ", nrow(bib), " entries, no problems found.")
    }
  }
  invisible(problems)
}
