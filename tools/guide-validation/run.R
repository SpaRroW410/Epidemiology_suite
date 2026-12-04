# Testing the study design guide against published articles (docs/CHECKLIST.md FIND-09, FIND-10).
#
#   Rscript tools/guide-validation/run.R [--refresh]
#
# Input: tools/guide-validation/articles.csv -- the owner's list (title, authors, year, journal, DOI or PMID, the study type the
# article reports; `scored_as`, when filled, is the design used for scoring instead, e.g. the design a study protocol plans; `note`).
# Articles given without a DOI carry the PMID a PubMed title search found, or none. Each article's PubMed record (PMID, title, abstract, publication types) is fetched from NCBI E-utilities once and
# kept in pubmed_cache.csv, so later runs give the same result offline (--refresh fetches again). The guide's free-text reader
# (walk_free_text(), R/design_free_text.R) is run twice: on the title alone, and on the title with the abstract. Where it stops is
# compared with the route expected for the study type (expected_routes.csv). Output: results.csv, read by make_workbook.py.

# accented author names (Olesinska with an acute n, ...) are kept as UTF-8 only in a UTF-8 locale
if (!l10n_info()[["UTF-8"]]) stop("Run in a UTF-8 locale, e.g. LANG=C.UTF-8 Rscript tools/guide-validation/run.R")
args <- commandArgs(TRUE)
refresh <- "--refresh" %in% args
here <- "tools/guide-validation"
suppressMessages(pkgload::load_all(".", quiet = TRUE, export_all = TRUE))

articles <- utils::read.csv(file.path(here, "articles.csv"), stringsAsFactors = FALSE, encoding = "UTF-8", check.names = FALSE)
routes <- utils::read.csv(file.path(here, "expected_routes.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
cache_file <- file.path(here, "pubmed_cache.csv")
cache <- if (file.exists(cache_file) && !refresh) utils::read.csv(cache_file, stringsAsFactors = FALSE, encoding = "UTF-8",
                                                                   colClasses = "character") else NULL

eutils <- "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/"
pubmed_lookup <- function(doi_pmid) {
  id <- trimws(doi_pmid)
  pmid <- if (!nzchar(id)) "" else if (grepl("^[0-9]+$", id)) id else {
    q <- utils::URLencode(paste0(id, "[doi]"), reserved = TRUE)
    js <- tryCatch(jsonlite::fromJSON(paste0(eutils, "esearch.fcgi?db=pubmed&retmode=json&term=", q)), error = function(e) NULL)
    ids <- js$esearchresult$idlist
    if (length(ids) == 1) ids else ""
  }
  empty <- data.frame(doi_pmid = id, pmid = pmid, pubmed_title = "", abstract = "", publication_types = "", pubmed_year = "",
                      pubmed_authors = "", stringsAsFactors = FALSE)
  if (!nzchar(pmid)) return(empty)
  Sys.sleep(0.4)   # NCBI asks for at most 3 requests a second without a key
  x <- tryCatch(xml2::read_xml(paste0(eutils, "efetch.fcgi?db=pubmed&retmode=xml&id=", pmid)), error = function(e) NULL)
  if (is.null(x)) return(empty)
  txt <- function(path) xml2::xml_text(xml2::xml_find_all(x, path))
  abs <- xml2::xml_find_all(x, "//Abstract/AbstractText")
  abstract <- paste(vapply(abs, function(n) { l <- xml2::xml_attr(n, "Label"); t <- xml2::xml_text(n)
    if (is.na(l)) t else paste0(l, ": ", t) }, ""), collapse = " ")
  authors <- vapply(xml2::xml_find_all(x, "//AuthorList/Author"), function(a) {
    ln <- xml2::xml_text(xml2::xml_find_first(a, "LastName")); ini <- xml2::xml_text(xml2::xml_find_first(a, "Initials"))
    if (is.na(ln)) xml2::xml_text(xml2::xml_find_first(a, "CollectiveName")) else paste(ln, ini) }, "")
  year <- c(txt("//ArticleDate/Year"), txt("//PubDate/Year"))[1]
  data.frame(doi_pmid = id, pmid = pmid, pubmed_title = paste(txt("//ArticleTitle"), collapse = " "), abstract = abstract,
             publication_types = paste(txt("//PublicationType"), collapse = "; "), pubmed_year = if (is.na(year)) "" else year,
             pubmed_authors = paste(authors, collapse = "; "), stringsAsFactors = FALSE)
}

new <- setdiff(trimws(articles$doi_pmid), if (is.null(cache)) character() else cache$doi_pmid)
if (length(new)) {
  got <- do.call(rbind, lapply(new, pubmed_lookup))
  cache <- rbind(cache, got)
  utils::write.csv(cache, cache_file, row.names = FALSE, fileEncoding = "UTF-8")
}

# where a walk stopped, in words: the end point (design and calculator) or the question the guide asks next
describe <- function(w) {
  node <- design_nodes[[w$node_id]]
  path <- paste(vapply(w$trace, function(t) t$answer, ""), collapse = " > ")
  first <- if (length(w$trace)) w$trace[[1]]$answer else ""
  if (isTRUE(node$terminal)) {
    key <- if (is.function(node$catalog_key)) node$catalog_key(w$flags) else node$catalog_key
    entry <- if (!is.null(key)) tryCatch(catalog_entry(key), error = function(e) NULL) else NULL
    list(stop = "end point", node = w$node_id, where = node$design, first = first, path = path,
         calculator = if (is.null(entry)) "(no calculator: guidance or not built)" else paste0(entry$nav_target, ": ", entry$label))
  } else if (isTRUE(w$flags$not_a_study)) {
    list(stop = "no route found", node = w$node_id, where = "The guide says: not a study (no sample size to plan)", first = "",
         path = "", calculator = "")
  } else if (!length(w$trace) && !is.null(w$flags$ambiguous)) {
    # the guide shows the designs the text could mean and lets the user choose (R/design_wizard.R, .render_rq_choices)
    a <- .free_text_ambiguities[[w$flags$ambiguous]]
    offered <- if (is.null(a)) names(.rq_routes)[1:4] else a$routes
    list(stop = "offers a choice of designs", node = w$node_id, first = "", path = "", calculator = "", offered = offered,
         where = paste(vapply(offered, function(r) .rq_routes[[r]]$label, ""), collapse = " / "))
  } else if (!is.null(w$flags$conflict)) {
    list(stop = "asks which (the text fits two answers)", node = w$node_id, where = node$question, first = first, path = path, calculator = "")
  } else {
    list(stop = if (length(w$trace)) "asks the next question" else "no route found", node = w$node_id, where = node$question,
         first = first, path = path, calculator = "")
  }
}

# the expected route for a study type: the first rule (in file order) whose pattern matches it
expected_for <- function(study_type) {
  hit <- which(vapply(routes$study_type_pattern, function(p) grepl(p, study_type, ignore.case = TRUE, perl = TRUE), logical(1)))
  if (!length(hit)) return(NULL)
  as.list(routes[hit[1], ])
}

# Verdicts. A route is right when its first answer matches `first_pattern`, every key question it reached has an answer matching
# the key answer, and an end point it reached matches `end_pattern` (any end point when that is empty):
#   "Right end point"            reached an expected end point;
#   "Right route, then asks"     every key question answered as expected, then a question the text does not answer (the user does);
#   "Right start, then asks"     the expected first answer, then a question before the key ones;
#   "Wrong route"                a different first answer, a key question answered otherwise, or another end point;
#   "No route"                   nothing recognised in the text ("Right: not a study" when no route is the expected outcome);
#   "Offers designs, incl. the right one"  the text fits several designs (e.g. "determinants of ..."), the guide lists them for the
#                                user to choose, and one of them leads to the expected route ("No route" when none does).
judge <- function(d, ex, trace) {
  if (is.null(ex)) return("No expected route defined")
  if (identical(ex$out_of_scope, "yes")) return(if (d$stop == "no route found") "Right: not a study" else "Wrong route")
  if (d$stop == "offers a choice of designs") {
    right <- vapply(d$offered, function(r) {
      w <- .walk_answers(.rq_routes[[r]]$answers)
      judge(describe(w), ex, w$trace) %in% c("Right end point", "Right route, then asks", "Right start, then asks")
    }, logical(1))
    return(if (any(right)) "Offers designs, incl. the right one" else "No route")
  }
  if (d$stop == "no route found") return("No route")
  if (!grepl(ex$first_pattern, d$first, ignore.case = TRUE, perl = TRUE)) return("Wrong route")
  qs <- trimws(strsplit(ex$key_questions, "||", fixed = TRUE)[[1]]); as <- trimws(strsplit(ex$key_answers, "||", fixed = TRUE)[[1]])
  answered <- 0
  for (k in seq_along(qs)) {
    hit <- Filter(function(t) grepl(qs[k], t$question, fixed = TRUE), trace)
    if (length(hit)) {
      answered <- answered + 1
      if (!grepl(as[k], hit[[1]]$answer, ignore.case = TRUE, perl = TRUE)) return("Wrong route")
    }
  }
  if (d$stop == "end point") return(if (!nzchar(ex$end_pattern) || grepl(ex$end_pattern, d$node, perl = TRUE)) "Right end point" else "Wrong route")
  if (answered == length(qs)) "Right route, then asks" else "Right start, then asks"
}

res <- do.call(rbind, lapply(seq_len(nrow(articles)), function(i) {
  a <- articles[i, ]
  pm <- cache[cache$doi_pmid == trimws(a$doi_pmid), ][1, ]
  ex <- expected_for(if (!is.null(a$scored_as) && !is.na(a$scored_as) && nzchar(a$scored_as)) a$scored_as else a$study_type)
  w1 <- walk_free_text(a$title); t1 <- describe(w1)
  text2 <- paste(a$title, if (!is.na(pm$abstract)) pm$abstract else "")
  w2 <- walk_free_text(text2); t2 <- describe(w2)
  data.frame(id = a$id, pmid = if (is.na(pm$pmid)) "" else pm$pmid, publication_types = if (is.na(pm$publication_types)) "" else pm$publication_types,
             pubmed_year = if (is.na(pm$pubmed_year)) "" else pm$pubmed_year, pubmed_authors = if (is.na(pm$pubmed_authors)) "" else pm$pubmed_authors,
             has_abstract = !is.na(pm$abstract) && nzchar(pm$abstract),
             expected_route = if (is.null(ex)) "" else ex$expected_route, calculator_exists = if (is.null(ex)) "" else ex$calculator_exists,
             title_stop = t1$stop, title_first = t1$first, title_where = t1$where, title_calculator = t1$calculator, title_path = t1$path,
             title_node = t1$node, title_verdict = judge(t1, ex, w1$trace),
             abs_stop = t2$stop, abs_first = t2$first, abs_where = t2$where, abs_calculator = t2$calculator, abs_path = t2$path,
             abs_node = t2$node, abs_verdict = judge(t2, ex, w2$trace), stringsAsFactors = FALSE)
}))
utils::write.csv(res, file.path(here, "results.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat(nrow(res), "articles;", "title:", paste(names(table(res$title_verdict)), table(res$title_verdict), collapse = ", "),
    "| title + abstract:", paste(names(table(res$abs_verdict)), table(res$abs_verdict), collapse = ", "), "\n")
