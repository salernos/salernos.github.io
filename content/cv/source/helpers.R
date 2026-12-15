## ---- cv-records
# Shared public data preparation. Quarto documents select and display the views.
library(dplyr)
library(purrr)
source("../../../scripts/records.R")
store <- cv_read_store(normalizePath("../../.."))
cv_validate_store(store, quiet = TRUE)
p <- store$person$profile
records <- lapply(store$records, function(x) Filter(cv_included, x))
join <- function(..., sep = ", ") {
  values <- vapply(list(...), function(x) trimws(gsub("[[:space:]]+", " ", paste(x %or% "", collapse = ", "))), "")
  paste(values[nzchar(values)], collapse = sep)
}
link <- function(x, url = NULL) if (cv_empty(url)) join(x) else paste0("[", join(x), "](<", url, ">)")
org <- function(id, linked = TRUE) {
  hit <- Filter(function(x) identical(x$id, id), records$organizations)
  if (!length(hit)) return(join(id))
  if (linked) link(hit[[1]]$name, hit[[1]]$url) else hit[[1]]$name
}
date <- function(x) {
  if (cv_empty(x)) return("")
  x <- as.character(x)
  if (nchar(x) == 4) return(x)
  if (nchar(x) == 10) return(sub(" 0", " ", format(as.Date(x), "%b %d, %Y"), fixed = TRUE))
  format(as.Date(paste0(x, "-01")), "%b %Y")
}
dates <- function(r, years = FALSE) {
  a <- r$start_date; b <- r$end_date %or% r$graduation_date
  if (years) { a <- substr(a, 1, 4); b <- substr(b, 1, 4) }
  if (isTRUE(r$open_ended) && cv_empty(b)) return(paste0(date(a), "-"))
  end <- if (!cv_empty(b)) date(b) else if (r$status %or% "" %in% c("current", "active")) "present" else ""
  paste(unique(Filter(nzchar, c(date(a), end))), collapse = "-")
}
newest <- function(x) x[order(map_chr(x, function(r) if (r$status %or% "" %in% c("current", "active")) paste0("9999", r$start_date) else as.character(r$graduation_date %or% r$award_date %or% r$participation_end_date %or% r$end_date %or% r$start_date %or% "")), decreasing = TRUE)]
current <- Filter(function(x) x$id == p$current_appointment, records$appointments)[[1]]
profiles <- setNames(map_chr(p$links, "url"), map_chr(p$links, "label"))
contacts <- if (full) {
  list(list(email = p$email), list(website = profiles[["Website"]]),
    list(github = list(handle = profiles[["GitHub"]], label = paste0("GitHub: @", basename(sub("/$", "", profiles[["GitHub"]]))))))
} else {
  list(list(email = p$email), list(website = profiles[["Website"]]),
    list(github = list(url = profiles[["GitHub"]], label = sub("^https?://(www\\.)?", "", profiles[["GitHub"]]))),
    list(googlescholar = list(url = profiles[["Google Scholar"]], label = sub("&.*$", "", sub("^https?://(www\\.)?", "", profiles[["Google Scholar"]])))))
}
cat("---\n", yaml::as.yaml(list(
  name = join(p$name, p$credentials),
  position = paste(c(paste0(current$title, " (", current$tenure_status, ")"),
    if (full) c(current$school, org(current$institution)) else join(current$school, org(current$institution))), collapse = "  \n"),
  social = contacts
)), "---\n\n", sep = "")
education <- map_dfr(newest(records$education), function(r) tibble(
  what = join(r$degree, link(r$field, r$field_url)), with = org(r$institution),
  when = dates(r), where = join(r$school, r$location),
  why = join(if (!cv_empty(r$minor)) paste("Minor in", link(r$minor, r$minor_url)),
    r$distinctions, if (!cv_empty(r[["advisor"]])) paste("Adviser:", r[["advisor"]]),
    if (!cv_empty(r$thesis_title)) paste("Thesis:", r$thesis_title))))
training <- map_dfr(newest(records$training), function(r) tibble(
  what = r$title, with = org(r$institution), when = dates(r), where = join(r$location),
  why = join(r$department, if (!cv_empty(r$supervisor)) paste("Mentor:", r$supervisor))))
appointments <- map_dfr(newest(records$appointments), function(r) tibble(
  when = dates(r), title = paste0(r$title,
    if (!cv_empty(r$tenure_status)) paste0(" (", r$tenure_status, ")")),
  affiliation = join(r$department, r$school), institution = org(r$institution),
  where = join(r$location), why = join(if (!cv_empty(r[["advisor"]])) paste("Adviser:", r[["advisor"]]),
    if (length(r$advisors)) paste("Advisers:", join(r$advisors)), r$description))) |>
  mutate(what = title, with = if (full) map2_chr(institution, affiliation, join) else institution)
honors <- map_dfr(newest(records$honors), function(r) tibble(
  category = r$award_category, group = r$display_group %or% r$id,
  what = link(join(if (r$role == "Winner") "Winner", gsub(" · ", ", ", r$display_title %or% r$title, fixed = TRUE)), r$url),
  with = join(org(r$organization), if (!r$role %in% c("Winner", "Recipient", "Fellow", "Tradition Fellow", "Rackham Merit Fellow")) r$role),
  when = join(r$award_date))) |>
  group_by(group) |> summarise(across(c(category, what, with), first), latest = max(when),
    when = paste(sort(unique(when)), collapse = ", "), .groups = "drop") |> arrange(desc(latest))
service <- map_dfr(newest(Filter(function(r) r$service_type != "journal-reviewing", records$service)), function(r) {
  role <- paste0(sub(", Statistical Conferences$", "", r$role),
    if (!cv_empty(r$role_start_date)) paste0(" (", r$role_start_date, "-", r$role_end_date, ")"))
  role <- knitr::combine_words(c(role, unlist(r$additional_roles)))
  name <- org(r$organization, FALSE)
  if (r$organization == "org-asa") name <- paste0(name, " (ASA)")
  if (r$organization == "org-ibs-enar") name <- paste0(gsub(" · ", ", ", name, fixed = TRUE), " (ENAR)")
  contribution <- r$contribution %or% if (r$service_type == "professional-society" || grepl("^Michigan Institute for Data Science", name)) r$description
  target <- r$url %or% { hit <- Filter(function(o) o$id == r$organization, records$organizations); if (length(hit)) hit[[1]]$url }
  tibble(type = r$service_type, what = link(name, target),
    with = if (r$service_type == "membership") "" else paste0(
      if (!cv_empty(r$institution)) paste0(org(r$institution), ". "), role, ".",
      if (!cv_empty(contribution)) paste0(" ", contribution)), when = dates(r, !full))
})
journals <- Filter(function(r) r$service_type == "journal-reviewing", records$service)
journal_text <- paste(sort(unlist(map(journals, ~ map_chr(.x$journals, "name")))), collapse = "; ")
money <- function(x) if (cv_empty(x)) "" else paste0("$", format(x, big.mark = ",", scientific = FALSE, trim = TRUE))
grants <- map_dfr(newest(records$grants), function(r) {
  agency <- org(r$funding_agency, FALSE)
  acronyms <- regmatches(agency, gregexpr("(?<=\\()[A-Z][A-Z0-9]+(?=\\))", agency, perl = TRUE))[[1]]
  sponsor <- if (length(acronyms) > 1) paste(acronyms, collapse = "/") else agency
  financial <- c(paste0("Total project award: ", money(r$total_award_amount), "."),
    if (!cv_empty(r$subaward_amount)) paste0("WashU subaward: ", money(r$subaward_amount), " (", dates(list(start_date = r$subaward_start_date, end_date = r$subaward_end_date)), ")."),
    if (!cv_empty(r$effort_percent)) paste0("Funded effort: ", r$effort_percent, "% FTE."),
    map_chr(r$subaward_budget_periods, ~ paste0("WashU ", dates(.x), ": ", money(.x$total_award_amount), " total; ", money(.x$direct_costs), " direct costs.")),
    if (!cv_empty(r$participation_end_date)) if (cv_empty(r$participation_start_date)) paste0("Participation concluded ", date(r$participation_end_date), ".") else paste0("Participation: ", date(r$participation_start_date), "-", date(r$participation_end_date), "."),
    if (!cv_empty(r$transfer_initiated)) paste0("Transfer initiated ", date(r$transfer_initiated), "."),
    if (!cv_empty(r$funded_effort_start)) paste0("Funded effort began ", date(r$funded_effort_start), "."))
  tibble(status = if (r$status == "past-support") "completed" else r$status, title = link(r$title, r$url),
    details = paste0(join(sponsor, if (cv_empty(r$grant_number) || !startsWith(r$grant_number, r$funding_mechanism %or% " ")) r$funding_mechanism, r$grant_number), "; ", dates(r), "; ", store$schema$collections$grants$role_labels[[r$role]], "; PI: ", r$project_pi, "."),
    finances = paste(financial, collapse = " "), aim = join(r$aim_short))
})
teaching <- map_dfr(newest(records$teaching), function(r) tibble(
  institution = r$institution, with = link(join(r$course_number, r$title), r$url %or% r$materials_url),
  what = r$role_label %or% r$role,
  when = if (grepl("^(Fall|Spring|Summer|Winter)", r$date_label %or% "")) r$date_label else dates(r),
  why = join(r$description, if (!cv_empty(r$enrollment)) paste("Enrollment:", r$enrollment))))
mentoring <- map_dfr(newest(Filter(function(r) isTRUE(r$public_cv), records$mentoring)), function(r) {
  roles <- Filter(function(a) !cv_false(a$cv) && !a$status %or% "" %in% c("pending", "scheduled"), r$roles)
  labels <- map_chr(roles, function(a) if (grepl("sponsor", a$type)) paste0(a$mechanism, " ",
    if (a$award_status %or% "" %in% c("awarded", "completed")) "Fellowship" else "Application", " Co-Sponsor",
    if (!cv_empty(a$award_status %or% a$application_status)) paste0(" (", a$award_status %or% a$application_status, ")")) else store$schema$collections$mentoring$role_labels[[a$type]])
  if (!full) labels <- sub("^NIH F31 Application Co-Sponsor \\(submitted\\)$", "F31 Application Co-Sponsor", labels)
  program <- r$program
  if (!full && r$training_level == "doctoral") program <- sub("^PhD in ", "PhD student in ", program)
  if (!full && identical(r$id, "mentoring-campbell-pallera")) program <- paste0(program, " (major) and ", r$planned_minor, " (minor)")
  if (!full && identical(r$id, "mentoring-bella-dai")) program <- paste0(program, " (majors)")
  affiliation <- join(program, r$school, org(r$institution),
    if (full && !cv_empty(r$planned_minor)) paste(r$planned_minor, "minor planned"))
  focus <- if (full) r$research_focus else r$research_focus_compact %or% r$research_focus
  tibble(category = if (r$training_level == "undergraduate") "undergraduate" else if (any(grepl("committee", map_chr(roles, "type")))) "committees" else r$training_level,
    what = r$trainee_name, when = dates(r, !full),
    with = paste0(affiliation, ". ", paste(labels, collapse = " and "), ". ", focus,
      if (r$research_credit$status %or% "" %in% c("enrolled", "completed")) paste0(" Research credit: ", join(r$research_credit$course, r$research_credit$status), "."),
      if (!cv_empty(r$completion_date)) paste0(" Completed ", date(r$completion_date), "."),
      if (!cv_empty(r$current_position)) paste0(" Subsequent position: ", r$current_position, ".")))
})

# RefManageR exports structured entries. No parsing or citation formatting here.
RefManageR::BibOptions(check.entries = FALSE)
bib <- list()
bib_ids <- list()
for (kind in c("publications", "presentations")) {
  x <- Filter(function(r) !cv_true(r$draft) && !r$status %in% c("submitted", "in-preparation", "private", "draft", "unpublished"), records[[kind]])
  if (kind == "publications") x <- Filter(function(r) r$status %in% c("published", "accepted", "in-press") || (full && r$status == "preprint" && !cv_empty(r$preprint)), x)
  if (kind == "publications" && !full) x <- Filter(function(r) r$publication_type != "published-abstract", x)
  if (kind == "presentations" && !params$include_posters) x <- Filter(function(r) r$presentation_type != "poster", x)
  bib_ids[[kind]] <- map_chr(x, "id")
  for (r in x) {
    f <- r[intersect(names(r), c("author", "title", "subtitle", "journal", "booktitle", "year", "volume", "number", "pages", "publisher", "organization", "address", "edition", "series", "chapter", "note", "doi"))]
    f$url <- if (kind == "publications") r$url %or% cv_publication_url(r) else cv_publication_url(r)
    if (!cv_empty(r$doi)) f$doi <- normalize_doi(r$doi)
    f$keywords <- paste(c(kind, record_keywords(r), r$bibliography_category), collapse = ",")
    final <- r$final_publication_date %or% r$date %or% r$publication_date
    if (kind == "publications" && !cv_empty(final) && substr(final, 1, 4) == as.character(r$year)) {
      f$date <- as.character(final)
      f$year <- NULL
    }
    if (cv_empty(f$pages)) f$pages <- r[["article-number"]]
    if (r$bibtype == "Article" && cv_empty(f$journal)) r$bibtype <- "Misc"
    if (kind == "presentations") {
      f$date <- as.character(r$date %or% r$year)
      f$year <- NULL
      invited <- cv_true(r$invited) || (!full && identical(r$id, "salerno2026hpss"))
      if (!full || !r$presentation_type %in% c("invited-talk", "contributed-talk", "seminar", "poster"))
        f$entrysubtype <- paste0("[", if (invited) "invited ", gsub("-", " ", r$presentation_type), "]")
      if (full && r$presentation_type == "workshop") f$entrysubtype <- if (invited) "[invited]" else NULL
    }
    if (r$status %in% c("accepted", "in-press")) f$pubstate <- "inpress"
    if (!cv_empty(f$note) && grepl("contributed equally", f$note, ignore.case = TRUE)) f$note <- NULL
    f$verba <- r$repository_url
    f$verbb <- if (!full && kind == "presentations") r[["materials_url"]] %or% r[["materials"]] else r$materials_url %or% r$materials
    if (!full && kind == "presentations" && (identical(r$materials_status, "not-public") ||
      (!cv_empty(f$verbb) && grepl("(^|/)not-public([.]pdf)?([?#].*)?$", f$verbb, ignore.case = TRUE)))) f$verbb <- NULL
    f$verbc <- r$preprint
    f$eprint <- r$eprint
    bib[[length(bib) + 1L]] <- do.call(RefManageR::BibEntry, c(list(bibtype = r$bibtype, key = r$id), f[!vapply(f, cv_empty, TRUE)]))
  }
}
for (r in records$software) {
  entry <- list(bibtype = "Misc", key = r$id, title = r$title,
    author = paste(map_chr(cv_software_authors(r, TRUE), "name"), collapse = " and "),
    editor = paste(map_chr(Filter(function(a) "cre" %in% a$roles, cv_software_authors(r)), "name"), collapse = " and "),
    namea = paste(map_chr(Filter(function(a) "ths" %in% a$roles, cv_software_authors(r)), "name"), collapse = " and "), year = r$citation_year)
  bib[[length(bib) + 1L]] <- do.call(RefManageR::BibEntry, entry[!vapply(entry, cv_empty, TRUE)])
}
dir.create("_build", showWarnings = FALSE)
RefManageR::WriteBib(do.call(c, bib), "_build/records.bib", biblatex = TRUE, verbose = FALSE)
software <- map_dfr(records$software, function(r) {
  credits <- cv_software_authors(r)
  owner <- Filter(function(a) a$name == "Stephen Salerno", credits)
  role <- if (length(owner)) knitr::combine_words(unname(unlist(store$schema$collections$software$author_role_labels[owner[[1]]$roles]))) else ""
  resources <- cv_software_resources(r, store)
  extra <- c(if (any(map_lgl(credits, ~ "cre" %in% .x$roles && .x$name != "Stephen Salerno"))) paste0("Maintainer: \\citename{", r$id, "}{editor}."),
    if (full && any(map_lgl(credits, ~ "ths" %in% .x$roles))) paste0("Thesis advisor: \\citename{", r$id, "}{namea}."))
  tibble(id = r$id, title = link(r$title, r$repository_url), description = sub("[.]$", "", join(r$description)),
    credits = paste0("\\begingroup\\def\\cvsoftwareroles{", role, "}\\citename{", r$id, "}{author}\\endgroup. ", paste(extra, collapse = " ")),
    version = if (full && !cv_empty(r$version)) paste0("Version ", r$version, if (!cv_empty(r$release_date)) paste0(" (", date(r$release_date), ")"), ".") else "",
    resources = paste(map_chr(resources, ~ link(tools::toTitleCase(.x$label), .x$url)), collapse = " / "))
})
jsonlite::write_json(
  list(
    profile = if (full) "full" else "standardized",
    data_hash = cv_data_hash(store), code_hash = cv_code_hash(store$root),
    records = c(bib_ids, lapply(records[c("education", "training", "appointments", "honors", "grants", "teaching", "mentoring", "service", "software")], function(x) map_chr(x, "id")))
  ),
  file.path("../_build", paste0("SSalerno_CV_", if (full) "Full" else "Standardized", ".json")),
  pretty = TRUE, auto_unbox = TRUE
)

## ---- cv-funding
for (status in intersect(c("active", "completed"), grants$status)) {
  cat("## ", c(active = "Active Research Support", completed = "Completed Research Support")[[status]], "\n\n", sep = "")
  rows <- which(grants$status == status)
  for (i in rows) {
    cat("### ", grants$title[i], "\n\n", grants$details[i], "  \n",
      grants$finances[i], "  \nAim: ", grants$aim[i], "\n\n", sep = "")
  }
}

## ---- cv-software
selected <- software |> arrange(match(id, c("software-ipd", "software-scorcher",
  "software-svycdiff", "software-semicompdnn", "software-pseudoscr", "software-rrmix")))
for (i in seq_len(nrow(selected))) {
  cat("**", selected$title[i], ":** ", selected$description[i], ". ",
    trimws(paste(selected$credits[i], selected$version[i])),
    if (nzchar(selected$resources[i])) paste0(" [", selected$resources[i], "]") else "",
    "\n\n", sep = "")
}
