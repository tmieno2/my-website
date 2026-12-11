# Tools for maintaining cv-web/data/publications.bib, the master list of
# peer-reviewed journal articles used by the website, the CV, the annual
# evaluations, and the promotion documents.
#
#   find_new_pubs()  journal articles linked to my ORCID that are not in the bib
#   add_pub(doi)     append an article to the bib, with metadata from Crossref
#   update_pubs()    complete entries added before they were in an issue
#   check_bib()      flag missing DOIs, incomplete entries, initials-only names,
#                    duplicates, and Dropbox conflicted copies (offline; runs on
#                    every website render)
#
# How to use them: cv-web/make_pub_list.qmd.
#
# Rules for the bib file:
#   * Nothing regenerates it. Add articles with add_pub() and fix anything by
#     editing the file; your corrections stay.
#   * Never change an existing citation key: TenurePackage documents cite them.
#   * YEAR is the year the article first appeared (usually online). It is set
#     when the article is added and never changes, so a paper is not counted
#     in two different years. (Three entries added before 2027 use the year of
#     the print issue instead: taromieno2017_5, paulbhegedus2023_13,
#     palochsuchato2022_28.)
#   * Give every entry a DOI when the article has one.
#
# The website and the CV only read the bib; they never contact OpenAlex or
# Crossref, so they keep working if those services change or are down.

orcid_id <- "0000-0002-0614-0771"

# Items listed as journal articles that should not be in the bib.
# find_new_pubs() does not show these.
ignored_dois <- c(
  "10.21428/d28e8e57.c58e9bde" # The Unjournal: authors' response to evaluations
)

# Entries that have no DOI (the publication never had one), or have one but no
# volume/pages anywhere. check_bib() does not flag these.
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

or_na <- function(x) {
  if (is.null(x) || length(x) == 0) NA_character_ else as.character(x[[1]])
}

`%|na|%` <- function(x, y) if (is.na(x)) y else x
`%||%` <- function(x, y) if (is.null(x)) y else x # base R has it only from 4.4

get_json <- function(url, tries = 5) {
  handle <- curl::new_handle(useragent = http_user_agent)
  for (k in seq_len(tries)) {
    res <- tryCatch(curl::curl_fetch_memory(url, handle = handle), error = function(e) e)
    if (inherits(res, "error")) {
      stop("Could not reach ", sub("^https?://([^/]+).*", "\\1", url), ": ",
        conditionMessage(res), ". Nothing was changed.",
        call. = FALSE
      )
    }
    if (!(res$status_code %in% c(429, 500, 502, 503, 504)) || k == tries) break
    Sys.sleep(2^k) # rate-limited or busy: wait 2, 4, 8, 16 seconds
  }
  if (res$status_code != 200) {
    stop("HTTP ", res$status_code, " from ", url, ". Nothing was changed.", call. = FALSE)
  }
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
    if (is.na(t) || !nzchar(t)) {
      return(FALSE)
    }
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

date_string <- function(parts) {
  parts <- unlist(parts)
  if (length(parts) == 0) {
    return(NA_character_)
  }
  paste(sprintf(c("%04d", "%02d", "%02d")[seq_along(parts)], as.integer(parts)), collapse = "-")
}

# ---------------------------------------------------------------------------
# Reading and writing the bib
# ---------------------------------------------------------------------------

read_pubs <- function(file = pub_bib_path()) {
  n_entries <- sum(grepl("^\\s*@", readLines(file, encoding = "UTF-8", warn = FALSE)))
  bib <- suppressMessages(suppressWarnings(bib2df::bib2df(file)))
  if (nrow(bib) != n_entries) {
    stop("bib2df read ", nrow(bib), " entries but ", basename(file), " has ", n_entries)
  }
  for (f in c("DOI", "URL", "VOLUME", "NUMBER", "PAGES")) {
    if (!f %in% names(bib)) bib[[f]] <- NA_character_
  }
  bib
}

# DOI of each entry: the DOI field, else a DOI inside the URL
doi_of <- function(bib) {
  url <- as.character(bib$URL)
  url[is.na(url)] <- ""
  m <- regexpr("10\\.[0-9]{4,9}/[^[:space:]?#]+", url)
  from_url <- rep(NA_character_, nrow(bib))
  from_url[m > 0] <- regmatches(url, m)
  doi <- as.character(bib$DOI)
  clean_doi(ifelse(is.na(doi), from_url, doi))
}

field_order <- c("AUTHOR", "TITLE", "JOURNAL", "YEAR", "VOLUME", "NUMBER", "PAGES", "DOI", "URL")

format_entry <- function(key, fields, type = "Article") {
  keep <- vapply(fields, function(v) length(v) == 1 && !is.na(v) && nzchar(trimws(v)), logical(1))
  fields <- fields[keep]
  fields <- fields[c(intersect(field_order, names(fields)), setdiff(names(fields), field_order))]
  lines <- sprintf("  %s = {%s}", names(fields), unlist(fields))
  lines[-length(lines)] <- paste0(lines[-length(lines)], ",")
  c(sprintf("@%s{%s,", type, key), lines, "}")
}

# all fields of entry i of a read_pubs() table, as a named list of strings
entry_fields <- function(bib, i) {
  skip <- c("CATEGORY", "BIBTEXKEY")
  fields <- lapply(setdiff(names(bib), skip), function(f) {
    v <- bib[[f]][[i]]
    v <- v[!is.na(v)]
    if (length(v) == 0) NA_character_ else paste(v, collapse = " and ")
  })
  names(fields) <- setdiff(names(bib), skip)
  fields[!is.na(unlist(fields))]
}

# replace the entries named in `updates` (key -> lines); keep everything else
rewrite_entries <- function(file, updates) {
  lines <- readLines(file, encoding = "UTF-8", warn = FALSE)
  starts <- grep("^\\s*@", lines)
  ends <- c(starts[-1] - 1, length(lines))
  keys <- trimws(sub("^\\s*@\\w+\\s*\\{\\s*([^,]+),.*$", "\\1", lines[starts]))
  out <- lines[seq_len(starts[1] - 1)]
  for (j in seq_along(starts)) {
    block <- if (keys[j] %in% names(updates)) c(updates[[keys[j]]], "") else lines[starts[j]:ends[j]]
    out <- c(out, block)
  }
  writeLines(out, file, useBytes = TRUE)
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
    source = rep("OpenAlex", length(works)),
    stringsAsFactors = FALSE
  )
}

# works whose publisher recorded my ORCID with Crossref: fewer than OpenAlex,
# but they appear as soon as the DOI is registered
crossref_orcid_works <- function(orcid = orcid_id) {
  items <- get_json(paste0(
    "https://api.crossref.org/works?filter=orcid:", orcid,
    "&rows=1000&select=DOI,title,type,issued,container-title"
  ))$message$items
  is_article <- vapply(items, function(it) identical(it$type, "journal-article"), logical(1))
  data.frame(
    date = vapply(items, function(it) date_string(it$issued$`date-parts`[[1]]), ""),
    type = ifelse(is_article, "article", vapply(items, function(it) or_na(it$type), "")),
    venue = vapply(items, function(it) crossref_text(or_na(it$`container-title`)), ""),
    venue_type = ifelse(is_article, "journal", NA_character_),
    title = vapply(items, function(it) crossref_text(or_na(it$title)), ""),
    doi = clean_doi(vapply(items, function(it) or_na(it$DOI), "")),
    source = rep("Crossref", length(items)),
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

# the year the article first appeared (see the rules at the top)
crossref_year <- function(m) as.integer(m$issued$`date-parts`[[1]][[1]])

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

# replace initials-only names with OpenAlex's fuller ones when they clearly
# refer to the same person (same position and family name)
fill_names_from_openalex <- function(authors, doi) {
  if (!any(is_initials_only(authors))) {
    return(authors)
  }
  w <- tryCatch(
    get_json(paste0("https://api.openalex.org/works/doi:", doi, "?select=authorships")),
    error = function(e) NULL
  )
  if (is.null(w) || length(w$authorships) != length(authors)) {
    return(authors)
  }
  oa <- vapply(w$authorships, function(a) or_na(a$author$display_name), "")
  for (k in which(is_initials_only(authors))) {
    family <- sub(".*\\s", "", authors[k])
    if (!is.na(oa[k]) && !is_initials_only(oa[k]) &&
      endsWith(norm_title(oa[k]), norm_title(family))) {
      authors[k] <- paste(sub("\\s+\\S+$", "", oa[k]), family)
    }
  }
  authors
}

missing_issue_info <- function(bib) {
  doi <- doi_of(bib)
  !is.na(doi) & (is.na(bib$VOLUME) | is.na(bib$PAGES)) & !(bib$BIBTEXKEY %in% keys_without_doi)
}

# ---------------------------------------------------------------------------
# The tools
# ---------------------------------------------------------------------------

find_new_pubs <- function(orcid = orcid_id, file = pub_bib_path()) {
  # two sources, so that one being down or slow to index does not hide a paper
  sources <- list(
    OpenAlex = tryCatch(openalex_works(orcid), error = function(e) e),
    Crossref = tryCatch(crossref_orcid_works(orcid), error = function(e) e)
  )
  failed <- vapply(sources, inherits, logical(1), what = "error")
  for (s in names(sources)[failed]) message(s, " could not be searched: ", conditionMessage(sources[[s]]))
  if (all(failed)) stop("No source could be searched. Nothing was changed.", call. = FALSE)
  works <- do.call(rbind, sources[!failed])
  works <- works[is.na(works$doi) | !duplicated(works$doi), ] # OpenAlex first

  bib <- read_pubs(file)
  in_bib <- (!is.na(works$doi) & works$doi %in% doi_of(bib)) | title_in(works$title, bib$TITLE)
  new <- works[!in_bib & !(works$doi %in% ignored_dois), ]
  new <- new[order(new$date, decreasing = TRUE), ]
  is_article <- new$type %in% c("article", "review", "data-paper") & new$venue_type %in% "journal"
  articles <- new[is_article, ]
  other <- new[!is_article, ]

  message(
    nrow(works), " works linked to ORCID ", orcid, " (",
    paste(names(sources)[!failed], collapse = " + "), "); ", sum(in_bib), " are in the bib."
  )
  if (nrow(articles) > 0) {
    message("\nJournal articles not in the bib (add each with add_pub(\"<doi>\")):")
    for (i in seq_len(nrow(articles))) {
      a <- articles[i, ]
      message("\n  ", a$date, "  ", a$venue, "\n  ", a$title, "\n  doi: ", a$doi)
    }
  } else {
    message("\nNo journal articles are missing from the bib.")
  }
  incomplete <- bib$BIBTEXKEY[missing_issue_info(bib)]
  if (length(incomplete)) {
    message(
      "\nEntries without volume/pages (run update_pubs()): ",
      paste(incomplete, collapse = ", ")
    )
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

  authors <- fill_names_from_openalex(crossref_authors(m), doi)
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
      "\nOnly initials are available for: ",
      paste(authors[is_initials_only(authors)], collapse = ", "),
      ". Edit the AUTHOR field if you know the full names."
    )
  }
  if (is.na(or_na(m$volume)) || is.na(or_na(m$page) %|na|% or_na(m$`article-number`))) {
    message("\nNo volume/pages yet (online first). Run update_pubs() later to fill them in.")
  }
  message(
    "\nWebsite: it will be on the Publications page. To list it on a project page or link ",
    "its code, edit project_lists / code_repos in R/build-pub-listings.R."
  )
  invisible(key)
}

update_pubs <- function(file = pub_bib_path()) {
  bib <- read_pubs(file)
  todo <- which(missing_issue_info(bib))
  if (length(todo) == 0) {
    message("All entries with a DOI have volume and pages.")
    return(invisible(character()))
  }
  doi <- doi_of(bib)
  updates <- list()
  still <- character()
  for (i in todo) {
    key <- bib$BIBTEXKEY[i]
    m <- tryCatch(crossref_work(doi[i]), error = function(e) NULL)
    if (is.null(m) || !title_in(crossref_title(m), bib$TITLE[i])) {
      still <- c(still, key)
      next
    }
    fields <- entry_fields(bib, i)
    new <- list(
      VOLUME = or_na(m$volume),
      NUMBER = or_na(m$issue),
      PAGES = or_na(m$page) %|na|% or_na(m$`article-number`)
    )
    added <- character()
    for (f in names(new)) {
      if (is.null(fields[[f]]) && !is.na(new[[f]])) {
        fields[[f]] <- new[[f]] # only fill what is missing; never overwrite
        added <- c(added, paste0(tolower(f), " ", new[[f]]))
      }
    }
    if (length(added)) {
      type <- tools::toTitleCase(tolower(bib$CATEGORY[i]))
      updates[[key]] <- format_entry(key, fields, type = type)
      message("Updated ", key, ": ", paste(added, collapse = ", "))
    }
    if (is.null(fields$VOLUME) || is.null(fields$PAGES)) still <- c(still, key)
  }
  if (length(updates)) rewrite_entries(file, updates)
  if (length(still)) {
    message("Still without volume/pages (not yet in an issue?): ", paste(still, collapse = ", "))
  }
  invisible(names(updates))
}

check_bib <- function(file = pub_bib_path(), quiet = FALSE) {
  bib <- read_pubs(file)
  doi <- doi_of(bib)
  problems <- character()
  add <- function(label, keys) {
    if (length(keys)) problems <<- c(problems, paste0(label, ": ", paste(keys, collapse = ", ")))
  }

  add("No DOI", bib$BIBTEXKEY[is.na(doi) & !(bib$BIBTEXKEY %in% keys_without_doi)])
  add("No volume/pages (run update_pubs())", bib$BIBTEXKEY[missing_issue_info(bib)])
  initials <- vapply(bib$AUTHOR, function(a) any(is_initials_only(a)), logical(1))
  add("Initials-only author names", bib$BIBTEXKEY[initials & !(bib$BIBTEXKEY %in% keys_with_initials_ok)])
  add("Duplicate DOI", unique(doi[!is.na(doi) & duplicated(doi)]))
  add("Duplicate title", bib$BIBTEXKEY[duplicated(norm_title(bib$TITLE))])
  add("Duplicate key", unique(bib$BIBTEXKEY[duplicated(bib$BIBTEXKEY)]))
  # Dropbox writes a "conflicted copy" when two machines change the file at
  # once; edits in that copy are invisible to everything that reads the bib
  add(
    "Dropbox conflicted copy (merge it into the bib, then delete it)",
    list.files(dirname(file), pattern = "conflicted copy", ignore.case = TRUE)
  )

  if (!quiet) {
    if (length(problems)) {
      message(basename(file), ": ", paste(problems, collapse = "\n  "))
    } else {
      message(basename(file), ": ", nrow(bib), " entries, no problems found.")
    }
  }
  invisible(problems)
}
