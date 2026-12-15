# Focused source/privacy and rendered-product checks; no rendering framework.
source("scripts/site.R")
store <- cv_read_store()
cv_validate_store(store, quiet = TRUE)
appointment <- Filter(function(r) r$id == store$person$profile$current_appointment, store$records$appointments)[[1]]
stopifnot(appointment$title == "Assistant Professor", is.null(appointment$field))
stopifnot(inherits(tryCatch(cv_release(), error = identity), "error"))
for (path in c("private/test.bib", "./private/test.bib", "../test.bib")) {
  stopifnot(inherits(tryCatch(public_path(path, must_exist = FALSE), error = identity), "error"))
}
bad <- store
bad$records$appointments[[1]]$start_date <- "2025-02-30"
stopifnot(inherits(tryCatch(cv_validate_store(bad, quiet = TRUE), error = identity), "error"))
bad <- store
bad$records$software[[1]]$publication_id <- "missing-reference"
stopifnot(inherits(tryCatch(cv_validate_store(bad, quiet = TRUE), error = identity), "error"))
normalize <- function(x) gsub("[^a-z0-9]", "", tolower(x))
requested <- commandArgs(trailingOnly = TRUE)
kinds <- if (length(requested)) requested else c("Full", "Standardized")
stopifnot(all(kinds %in% c("Full", "Standardized")))
for (kind in kinds) {
  stem <- file.path("content/cv/_build", paste0("SSalerno_CV_", kind))
  stopifnot(file.exists(paste0(stem, ".pdf")), file.exists(paste0(stem, ".json")))
  report <- jsonlite::read_json(paste0(stem, ".json"))
  stopifnot(identical(report$data_hash, cv_data_hash(store)), identical(report$code_hash, cv_code_hash()))
  out <- tempfile()
  errors <- tempfile()
  code <- system2("swift", c("-module-cache-path", shQuote(file.path(tempdir(), "cv-swift-cache")), "scripts/check-cv-pdf.swift", shQuote(paste0(stem, ".pdf"))), stdout = out, stderr = errors)
  if (code != 0L) stop("PDF inspection failed: ", paste(readLines(errors), collapse = " "))
  checks <- jsonlite::read_json(out, simplifyVector = TRUE)
  unlink(c(out, errors))
  stopifnot(
    checks$pages > 0, checks$bookmark_count > 0, all(checks$page_number_checks),
    all(unlist(checks$embedded_fonts)), checks$private_use_characters == 0, !length(checks$invalid_links),
    checks$double_hyphens == 0, sum(unlist(checks$dash_characters)[names(checks$dash_characters) != "U+002D"]) == 0
  )
  # PDFKit can collect margin citation labels at the start of the next page.
  pages <- vapply(checks$page_texts, function(x) normalize(gsub("(?m)^(?:[0-9]+[.]\\s*)+", "", x, perl = TRUE)), "")
  # Natural page breaks may divide a title; remove running footers before joining pages.
  footer <- normalize(paste(store$person$profile$name, store$person$profile$credentials))
  extracted <- paste0(vapply(seq_along(pages), function(i) sub(paste0(footer, "(?:prepared[a-z]+[0-9]+)?", i, "$"), "", pages[i], perl = TRUE), ""), collapse = "")
  for (phrase in c("Assistant Professor (tenure track)", "Bursky School of Public Health", "Washington University in St. Louis", "Prepared"))
    stopifnot(grepl(normalize(phrase), pages[1], fixed = TRUE))
  profile <- store$person$profile
  contacts <- setNames(vapply(profile$links, `[[`, "", "url"), vapply(profile$links, `[[`, "", "label"))
  github_label <- if (kind == "Full") paste0("GitHub: @", basename(sub("/$", "", contacts[["GitHub"]]))) else sub("^https?://", "", contacts[["GitHub"]])
  for (address in c(profile$email, sub("/$", "", sub("^https?://", "", contacts[["Website"]])), github_label))
    stopifnot(grepl(normalize(address), pages[1], fixed = TRUE))
  required_contacts <- c(paste0("mailto:", profile$email), contacts[c("Website", "GitHub")], if (kind == "Standardized") contacts[["Google Scholar"]])
  hidden_contacts <- if (kind == "Full") c("Google Scholar", "LinkedIn", "Twitter") else c("LinkedIn", "Twitter")
  stopifnot(all(required_contacts %in% checks$link_destinations),
    !any(vapply(contacts[hidden_contacts], function(url) grepl(normalize(sub("^https?://(www[.])?", "", url)), pages[1], fixed = TRUE), TRUE)),
    !any(grepl("FontAwesome", names(checks$embedded_fonts), ignore.case = TRUE)))
  if (kind == "Standardized") {
    raw <- gsub("[[:space:]]+", "", paste(checks$page_texts, collapse = " "))
    for (pair in c("SunY*,SalernoS*", "SalernoS*,ZhaoZ*", "NeedhamB*,SalernoS*",
      "YuSB*,YuanHH*", "LiuJ*,YuSB*", "SalernoS*,MehrmohamadiM*", "FanS*,VisokayA*"))
      stopifnot(grepl(pair, raw, fixed = TRUE))
    stopifnot(length(gregexpr("SunY*,SalernoS*", raw, fixed = TRUE)[[1]]) == 2L,
      grepl("2027-present", checks$text, fixed = TRUE),
      grepl("2023, 2027", checks$text, fixed = TRUE),
      !grepl("Thesis advisor: Li", checks$text, fixed = TRUE),
      grepl("scholar.google.com/citations?user=XUH1C6YAAAAJ", checks$page_texts[[1]], fixed = TRUE),
      !grepl("2020 Joint Statistical Meetings, Session Organizer", checks$text, fixed = TRUE),
      "salerno2020jsm" %in% unlist(report$records$presentations))
    stopifnot(!any(grepl("not-public([.]pdf)?", c(checks$link_destinations, checks$remote_actions), ignore.case = TRUE)),
      grepl("[invitedwebinar]", raw, fixed = TRUE))
    rendered_bib <- RefManageR::ReadBib("content/cv/source/_build/records.bib", check = FALSE)
    for (id in c("salerno2022npc", "salerno2021npc", "salerno2020ashe", "salerno2020ichps",
      "salerno2019ah", "salerno2018asn", "salerno2018ah"))
      stopifnot(id %in% names(rendered_bib), cv_empty(rendered_bib[id]$verbb))
    for (r in Filter(cv_included, store$records$software))
      stopifnot(all(vapply(cv_software_resources(r, store), `[[`, "", "url") %in% checks$link_destinations))
  }
  stopifnot(!grepl(normalize("Assistant Professor of Biostatistics"), extracted, fixed = TRUE))
  for (r in Filter(function(r) cv_included(r) && identical(r$service_type, "editorial"), store$records$service)) {
    stopifnot(grepl(normalize(r$organization), extracted, fixed = TRUE),
      grepl(normalize(r$role), extracted, fixed = TRUE))
  }
  stopifnot(grepl(normalize(if (kind == "Full") "NIH F31 Application Co-Sponsor (submitted)" else "F31 Application Co-Sponsor"), extracted, fixed = TRUE),
    grepl(normalize("Research Mentor"), extracted, fixed = TRUE),
    any(grepl("TeXGyreTermes", names(checks$embedded_fonts))),
    !any(grepl("Inter|Roboto|SourceSerif|Avenir", names(checks$embedded_fonts))))
  for (collection in c("publications", "presentations")) {
    selected <- Filter(function(r) r$id %in% unlist(report$records[[collection]]), store$records[[collection]])
    for (r in selected) {
      title <- normalize(bib_text_to_plain(r$title))
      if (!grepl(title, extracted, fixed = TRUE)) stop("Rendered title missing: ", r$id)
      if (!cv_empty(r$doi)) stopifnot(paste0("https://doi.org/", normalize_doi(r$doi)) %in% checks$link_destinations)
    }
  }
  for (r in Filter(cv_included, store$records$grants)) stopifnot(grepl(normalize(r$title), extracted, fixed = TRUE))
  stopifnot(!grepl("r35gm144128", extracted, fixed = TRUE),
    !any(grepl("Prior Research Support", checks$bookmarks$title, fixed = TRUE)))
  completed <- which(checks$bookmarks$title == "Completed Research Support")
  scorcher <- which(grepl("Scorcher: Democratizing AI/ML Workflows", checks$bookmarks$title, fixed = TRUE))
  stopifnot(length(completed) == 1L, length(scorcher) == 1L, scorcher > completed)
  for (r in Filter(function(r) isTRUE(r$public_cv), store$records$mentoring)) stopifnot(grepl(normalize(r$trainee_name), extracted, fixed = TRUE))
  software_heading <- if (kind == "Full") "Research Software" else "Software"
  heading <- which(checks$bookmarks$title == software_heading)
  stopifnot(length(heading) == 1L, checks$bookmarks$level[heading] == if (kind == "Full") 0L else 1L)
  if (kind == "Standardized") stopifnot(heading > which(checks$bookmarks$title == "Non-Peer-Reviewed Publications"), !"Research Software" %in% checks$bookmarks$title)
  for (r in Filter(cv_included, store$records$software)) {
    prefix <- normalize(paste(r$title, r$description))
    hits <- gregexpr(prefix, extracted, fixed = TRUE)[[1]]
    stopifnot(length(hits) == 1L, hits[1] > 0L)
    entry <- substring(extracted, hits[1] + nchar(prefix))
    entry <- substring(entry, 1L, regexpr("github", entry, fixed = TRUE)[1] - 1L)
    owner <- Filter(function(a) a$name == "Stephen Salerno", r$authors)[[1]]
    roles <- knitr::combine_words(unname(unlist(store$schema$collections$software$author_role_labels[owner$roles])))
    stopifnot(grepl(normalize(paste(if (kind == "Full") owner$name else "Salerno S", roles)), entry, fixed = TRUE))
  }
  abstracts <- Filter(function(r) r$publication_type == "published-abstract" && cv_included(r), store$records$publications)
  stopifnot(all(vapply(abstracts, function(r) identical(r$id %in% unlist(report$records$publications), kind == "Full"), TRUE)))
  checks$text <- NULL
  checks$page_texts <- NULL
  report$pdf_checks <- checks
  report$pdf_md5 <- unname(tools::md5sum(paste0(stem, ".pdf")))
  jsonlite::write_json(report, paste0(stem, ".json"), pretty = TRUE, auto_unbox = TRUE)
  cat(kind, ":", checks$pages, "pages;", length(report$records$publications), "publications;", length(report$records$presentations), "presentations/workshops; embedded fonts, bookmarks, links, ASCII hyphens and record titles verified.\n")
}
