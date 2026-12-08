# Generates the sources of the documentation site (ROADMAP item 17) from the package itself:
#   vignettes/articles/<module>.Rmd   one page per calculator, built from its <module>_content object
#                                     (title, formula, explanation, worked example, citation, "implemented via")
#   vignettes/articles/calculators.Rmd   the overview by workbench and group
#   vignettes/articles/{checklist,pending,design,algorithm}.Rmd   the docs/*.md files with a header
#   _pkgdown.yml                      tools/docs/pkgdown_template.yml plus the generated article menu
#   pkgdown/index.md                  the home page: README.md with its links to repository files fixed for the site
#   pkgdown/article_sources.csv       the real source of each generated article (for tools/docs/fix_source_links.R)
# Nothing generated is committed (see .gitignore): the pages are rebuilt from the source of truth on every
# build, so the site cannot drift from the app. Run from the repository root:
#   Rscript tools/docs/build_site_sources.R
# It needs only pkgload (to read the content objects); building the site then needs pkgdown + pandoc.

suppressMessages(pkgload::load_all(".", quiet = TRUE))
ns <- asNamespace("epidemiologysuite")
registry <- module_registry()
by_id <- setNames(registry, vapply(registry, `[[`, "", "id"))
out_dir <- "vignettes/articles"   # pkgdown-only articles; the hand-written package vignettes sit in vignettes/
unlink(out_dir, recursive = TRUE)
dir.create(out_dir, recursive = TRUE)

`%||%` <- function(a, b) if (is.null(a)) b else a
yq <- function(x) paste0('"', gsub('"', '\\\\"', gsub("\\\\", "\\\\\\\\", x)), '"')
one_line <- function(x) trimws(gsub("\\s+", " ", x))
write_rmd <- function(name, title, description, body) {
  writeLines(c("---", paste0("title: ", yq(title)), paste0("description: ", yq(description)), "---", "", body),
             file.path(out_dir, paste0(name, ".Rmd")), useBytes = TRUE)
}
field <- function(d, nm) {
  v <- d[[nm]]
  if (is.null(v) || length(v) == 0 || (length(v) == 1 && is.na(v)) || !nzchar(trimws(paste(v, collapse = "")))) return(NULL)
  paste(v, collapse = "\n")
}

design_section <- function(d) {
  if (!is.list(d)) return(character())
  parts <- character()
  ttl <- field(d, "title")
  if (!is.null(ttl)) parts <- c(parts, paste0("## ", one_line(ttl)), "")
  f <- field(d, "formula_latex");     if (!is.null(f)) parts <- c(parts, f, "")
  e <- field(d, "explanation");       if (!is.null(e)) parts <- c(parts, e, "")
  w <- field(d, "worked_example");    if (!is.null(w)) parts <- c(parts, "**Worked example**", "", w, "")
  g <- field(d, "guidance");          if (!is.null(g)) parts <- c(parts, g, "")
  ci <- field(d, "citation");         if (!is.null(ci)) parts <- c(parts, "**Citations.** ", ci, "")
  b <- field(d, "backend");           if (!is.null(b)) parts <- c(parts, paste0("**Implemented via.** `", one_line(b), "`"), "")
  parts
}

is_design <- function(x) is.list(x) && any(c("title", "formula_latex", "explanation") %in% names(x))

# Where each generated article really comes from, for its "Source:" link (tools/docs/fix_source_links.R): pkgdown links the
# generated vignettes/articles/<name>.Rmd, which is not committed, so on GitHub that link was a 404.
content_file_of <- function(obj) {
  hit <- Filter(function(f) any(grepl(paste0("^", obj, " *(<-|=)"), readLines(f, warn = FALSE))), list.files("R", full.names = TRUE))
  if (length(hit)) hit[[1]] else "tools/docs/build_site_sources.R"
}
article_sources <- c(calculators = "tools/docs/build_site_sources.R", checklist = "docs/CHECKLIST.md", pending = "docs/PENDING.md",
                     design = "docs/SDD.md", algorithm = "docs/design_identification_algorithm.md")

overview <- c()
n_pages <- 0L
for (wb in module_workbenches) {
  overview <- c(overview, paste0("## ", wb$title), "")
  for (g in wb$groups) {
    overview <- c(overview, paste0("### ", g$title), "")
    for (mid in g$module_ids) {
      m <- by_id[[mid]]
      cont <- get0(paste0(mid, "_content"), envir = ns, inherits = FALSE)
      article_sources[[mid]] <- content_file_of(paste0(mid, "_content"))
      designs <- if (is_design(cont)) list(cont) else Filter(is_design, cont)
      body <- unlist(lapply(designs, design_section), use.names = FALSE)
      if (length(body) == 0) body <- "Guidance only: see the app."
      write_rmd(mid, m$title, paste0(wb$title, " > ", g$title), c(
        paste0("*", wb$title, " workbench, ", g$title, ".* Open it in the app from **", wb$title, " > ", m$title, "**."), "", body))
      n_pages <- n_pages + 1L
      ttls <- vapply(designs, function(d) one_line(field(d, "title") %||% ""), "")
      overview <- c(overview, paste0("- [", m$title, "](", mid, ".html)",
                                     if (length(ttls) > 1) paste0(" -- ", length(ttls), " designs") else ""))
    }
    overview <- c(overview, "")
  }
}
write_rmd("calculators", "Calculators", "Every calculator in the app, by workbench",
          c("Each page below shows what the calculator does, its formula, a worked example, the citation and how it is computed -- the same text as the **Formula / Help** and **Reference** tabs in the app.", "", overview))

# Links between the repository's markdown files (README.md -> docs/PENDING.md, docs/SDD.md -> ../NEWS.md, ...) work on GitHub
# but not on the site, which holds only the package documentation: there they gave 404s. On the site a link to a document the
# site has a page for goes to that page; a link to any other file of the repository goes to the file on GitHub. The markdown
# files themselves keep their relative links, so they still work on GitHub.
repo_url <- sub("/issues/?$", "", read.dcf("DESCRIPTION", "BugReports")[1, 1])
site_page_of <- c("docs/PENDING.md" = "articles/pending.html", "docs/CHECKLIST.md" = "articles/checklist.html",
                  "docs/SDD.md" = "articles/design.html", "docs/design_identification_algorithm.md" = "articles/algorithm.html",
                  "NEWS.md" = "news/index.html")
norm_path <- function(p) {                                   # "docs/../NEWS.md" -> "NEWS.md"
  out <- character()
  for (s in strsplit(p, "/", fixed = TRUE)[[1]]) {
    if (s %in% c("", ".")) next
    if (s == "..") out <- utils::head(out, -1) else out <- c(out, s)
  }
  paste(out, collapse = "/")
}
# src_dir: the folder of the markdown source ("" for the root, "docs"); page_dir: where its page is served ("" or "articles")
site_links <- function(txt, src_dir, page_dir) {
  rx <- "\\]\\(([^)[:space:]#]+)\\)"
  m <- gregexpr(rx, txt, perl = TRUE)
  regmatches(txt, m) <- lapply(regmatches(txt, m), function(hits) vapply(hits, function(h) {
    target <- sub(rx, "\\1", h, perl = TRUE)
    if (grepl("^[A-Za-z][A-Za-z0-9+.-]*:", target) || startsWith(target, "/")) return(h)     # a URL or an absolute path
    p <- norm_path(file.path(src_dir, sub("/$", "", target)))
    new <- if (!is.na(site_page_of[p])) {
      page <- site_page_of[[p]]
      if (page_dir == "") page else if (dirname(page) == page_dir) basename(page) else paste0("../", page)
    } else if (dir.exists(p)) {
      paste0(repo_url, "/tree/main/", p)
    } else if (file.exists(p)) {
      paste0(repo_url, "/blob/main/", p)
    } else {
      warning("link to a file that does not exist: ", target, " (in ", if (nzchar(src_dir)) src_dir else "the root", ")", call. = FALSE)
      target
    }
    paste0("](", new, ")")
  }, ""))
  txt
}

# The home page: README.md with its links fixed for the site (pkgdown uses pkgdown/index.md before README.md).
dir.create("pkgdown", showWarnings = FALSE)
writeLines(site_links(readLines("README.md", warn = FALSE), "", ""), "pkgdown/index.md")

doc_page <- function(src, name, title, description) {
  txt <- readLines(src, warn = FALSE)
  if (length(txt) && grepl("^# ", txt[1])) txt <- txt[-1]      # the page title replaces the first level-1 heading
  write_rmd(name, title, description, site_links(txt, dirname(src), "articles"))
}
doc_page("docs/CHECKLIST.md", "checklist", "Checklist", "Every item of the project, done or open, with its source")
doc_page("docs/PENDING.md", "pending", "Pending", "What is still open, generated from the checklist")
doc_page("docs/SDD.md", "design", "Software design", "Architecture, module contract and verification approach")
doc_page("docs/design_identification_algorithm.md", "algorithm", "Study-design identification algorithm", "How the guided wizard routes a question to a calculator")

tpl <- readLines("tools/docs/pkgdown_template.yml", warn = FALSE)
# articles in vignettes/articles/ are named "articles/<file>" by pkgdown
pages <- function(ids) paste0("      - articles/", ids)
art <- c("articles:",
         "  - title: Start here", "    contents:", "      - articles/calculators",
         "  - title: Using it from R", "    contents:", "      - getting-started", "      - sample-size-from-r", "      - analyze-from-r",
         "  - title: Using it from R, by topic", "    contents:", "      - survival-from-r", "      - trials-from-r",
         "      - diagnostic-accuracy-from-r", "      - surveillance-from-r",
         "  - title: Project", "    contents:", "      - articles/pending", "      - articles/checklist", "      - articles/design",
         "      - articles/algorithm")
for (wb in module_workbenches) for (g in wb$groups) {
  art <- c(art, paste0("  - title: ", yq(paste0(wb$title, ": ", g$title))), "    contents:", pages(g$module_ids))
}
writeLines(c(tpl, "", art), "_pkgdown.yml")
utils::write.csv(data.frame(article = names(article_sources), source = unname(article_sources)), "pkgdown/article_sources.csv",
                 row.names = FALSE)
cat(sprintf("Wrote %d calculator pages, the overview, 4 project pages and _pkgdown.yml\n", n_pages))
