# Testing the study design guide against published articles (FIND-09, FIND-10)

1. Add articles to `articles.csv`: title, authors, year, journal, DOI or PMID, and the study type the article reports. An article sent
   without a DOI gets the PMID a PubMed title search finds (said in `note`), or none (tested on its title only). `scored_as`, when
   filled, is the design used for scoring instead of the study type (a study protocol is scored as the design it plans).
2. `LANG=C.UTF-8 Rscript tools/guide-validation/run.R` fetches each new article's PubMed record (title, abstract, publication types)
   into `pubmed_cache.csv` (later runs work offline; `--refresh` fetches again), runs the guide's free-text reader on the title and on
   the title with the abstract, and writes `results.csv`.
3. `python3 tools/guide-validation/make_workbook.py` writes `docs/guide_validation/guide_validation.xlsx` (Read me, Summary with the
   hit rates as formulas, Articles, Expected routes, Gaps).

`expected_routes.csv` says, for each study type, which first answer, key answers and end points count as right; `gaps.csv` lists what
each miss shows and the checklist item that follows from it. Run the battery before and after a change to the reader
(R/design_free_text.R) and compare the Summary.
