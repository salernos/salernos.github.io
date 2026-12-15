# Public-only academic records library. No discovery of arbitrary bibliography files.
# Run commands from repository root; all source paths are explicitly allowlisted.
`%or%` <- function(x, y) if (is.null(x) || !length(x) || identical(x, "")) y else x

academic_root <- function() {
  root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  if (!file.exists(file.path(root, "_quarto.yml"))) stop("Run from the website repository root.", call. = FALSE)
  root
}

require_academic_packages <- function() {
  for (p in c("yaml", "RefManageR"))
    if (!requireNamespace(p, quietly = TRUE)) stop("Required R package unavailable: ", p, call. = FALSE)
}

public_path <- function(path, root = academic_root(), must_exist = TRUE) {
  # Reject absolute paths, traversal and symlinks (including linked ancestors).
  if (length(path) != 1 || is.na(path) || grepl("(^/|^[A-Za-z]:|(^|/)\\.\\.(/|$)|\\\\)", path))
    stop("Public record path must stay inside the repository.", call. = FALSE)
  parts <- strsplit(path, "/", fixed = TRUE)[[1]]
  effective_parts <- parts[nzchar(parts) & parts != "."]
  if (length(effective_parts) && tolower(effective_parts[1]) == "private")
    stop("Private paths cannot be used as public record inputs.", call. = FALSE)
  for (i in seq_along(parts)) {
    candidate <- file.path(root, paste(parts[seq_len(i)], collapse = "/"))
    link <- Sys.readlink(candidate)
    if (!is.na(link) && nzchar(link)) stop("Symlink rejected in public record input.", call. = FALSE)
  }
  target <- file.path(root, path)
  if (must_exist && !file.exists(target)) stop("Required public record input is missing: ", path, call. = FALSE)
  target
}

read_public_bib <- function(path, root = academic_root()) {
  file <- public_path(path, root)
  schema<-if(file.exists(file.path(root,"data/cv-schema.yml")))read_academic_yaml("data/cv-schema.yml",root)else NULL
  collection<-if(path %in% unlist(schema$bibliographies$presentations))"presentations"else if(path %in% unlist(schema$bibliographies$publications))"publications"else NULL
  raw <- readLines(file, warn = FALSE, encoding = "UTF-8")
  # Parse each entry separately so duplicate citation keys cannot be silently merged.
  starts <- grep("^[[:space:]]*@[[:alpha:]]+[[:space:]]*[{(]", raw)
  if (!length(starts)) return(list())
  out <- vector("list", length(starts))
  for (i in seq_along(starts)) {
    end <- if (i < length(starts)) starts[i + 1] - 1L else length(raw)
    fragment <- tempfile(fileext = ".bib")
    writeLines(raw[starts[i]:end], fragment, useBytes = TRUE)
    entry <- tryCatch(suppressWarnings(suppressMessages(RefManageR::ReadBib(fragment, check = FALSE))),
      error = function(e) NULL)
    unlink(fragment)
    if (is.null(entry) || length(entry) != 1) stop("Invalid bibliography entry in ", path, " at entry ", i, ".", call. = FALSE)
    value <- unclass(entry)[[1]]
    value$id <- attr(value, "key")
    value$bibtype <- attr(value, "bibtype")
    value[["source-file"]] <- path
    if(!is.null(collection)) {
      type_field<-if(collection=="presentations")"presentation_type"else "publication_type"
      allowed<-if(collection=="presentations")unlist(schema$presentation_types)else unlist(schema$publication_types)
      types<-intersect(record_keywords(value),allowed)
      if(length(types)>1L)stop("Use exactly one citation-type keyword in ",path,": ",value$id,call.=FALSE)
      if(length(types)==1L) {
        if(!is.null(value[[type_field]])&&!identical(value[[type_field]],types[[1]]))stop("Conflicting citation-type keyword and legacy type field in ",path,": ",value$id,call.=FALSE)
        value[[type_field]]<-types[[1]]
      } else if(is.null(value[[type_field]]))stop("Add one citation-type keyword in ",path,": ",value$id,call.=FALSE)
    }
    out[[i]] <- value
  }
  out
}

record_keywords <- function(record) {
  words <- trimws(unlist(strsplit(record$keywords %or% "", "[,;]")))
  words[nzchar(words)]
}

valid_academic_date <- function(x) {
  if (length(x) != 1 || is.na(x)) return(FALSE)
  x <- as.character(x)
  if (grepl("^[0-9]{4}$", x)) return(as.integer(x) >= 1800L && as.integer(x) <= 2199L)
  if (grepl("^[0-9]{4}-[0-9]{2}$", x)) x <- paste0(x, "-01")
  if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)) return(FALSE)
  date <- tryCatch(as.Date(x, format = "%Y-%m-%d"), error = function(e) NA)
  !is.na(date) && identical(format(date, "%Y-%m-%d"), x)
}

normalize_doi <- function(x) tolower(sub("^https?://(dx\\.)?doi\\.org/|^doi:[[:space:]]*", "", trimws(x), ignore.case = TRUE))

read_academic_yaml <- function(path, root=academic_root()) {
  tryCatch(suppressWarnings(yaml::read_yaml(public_path(path,root),eval.expr=FALSE)),
    error=function(e)stop("Invalid or missing academic YAML: ",path,". Values suppressed for privacy.",call.=FALSE))
}

# One public record catalog, independent of the output layout.
cv_true <- function(x) identical(x,TRUE) || identical(tolower(as.character(x %or% "")),"true")
cv_false <- function(x) identical(x,FALSE) || identical(tolower(as.character(x %or% "")),"false")
cv_empty <- function(x) is.null(x)||!length(x)||all(is.na(x))||(is.character(x)&&!any(nzchar(trimws(x))))
cv_read_yaml <- function(path,root=academic_root()) read_academic_yaml(path,root)

cv_read_store <- function(root=academic_root()) {
  require_academic_packages()
  schema<-cv_read_yaml("data/cv-schema.yml",root)
  person<-cv_read_yaml("data/profile.yml",root)
  if(!identical(person$schema_version,1L))stop("Unsupported profile schema version.",call.=FALSE)
  records<-list(profile=list(person$profile),organizations=person$organizations %or% list(),licenses_certifications=person$licenses_certifications %or% list())
  inputs<-c("data/profile.yml","data/cv-schema.yml")
  for(kind in names(schema$collections)) {
    path<-paste0("data/",kind,".yml")
    doc<-cv_read_yaml(path,root)
    if(!identical(doc$schema_version,1L))stop("Unsupported record schema version in ",kind,".",call.=FALSE)
    records[[kind]]<-doc$records %or% list();inputs<-c(inputs,path)
  }
  for(kind in names(schema$bibliographies)) {
    paths<-schema$bibliographies[[kind]]
    # Schema paths are checked again; private/ and symlink inputs are never opened.
    records[[kind]]<-unlist(lapply(paths,read_public_bib,root=root),recursive=FALSE)
    inputs<-c(inputs,paths)
  }
  list(records=records,schema=schema,person=person,root=root,inputs=unique(inputs))
}

# Files explicitly loaded from data/ are public. cv controls output inclusion only.
cv_included <- function(record) !cv_false(record$cv)
cv_migration_fields <- c("review_notes","visibility","approved_public","review_status","source","approval_source","publicsource","public_display","date_status","metadata_review","source_locations","source_section","source_title","source_grant_label","sourcekey","previous_year","previous_volume","previous_number","previous_pages")
cv_grant_legacy_fields <- c("date_label","currency","role_label","major_goals","total_direct_costs","annual_direct_costs","institution_amount")
cv_software_legacy_fields <- c("role","role_label","citation_authors")
cv_software_authors <- function(record,citation_only=FALSE) {
  Filter(function(a)is.list(a)&&!cv_empty(a$name)&&(!citation_only||"aut" %in% unlist(a$roles,use.names=FALSE)),record$authors %or% list())
}
# Exact dates produce dated venue folders; partial dates retain a temporary ID path.
presentation_page_path <- function(record) {
  section<-switch(record$presentation_type,poster="posters",workshop="workshops","talks")
  date<-as.character(record$date %or% "")
  if(nchar(date)==10&&valid_academic_date(date)) {
    abbreviation<-record$venue_abbreviation %or% toupper(sub("^.*[0-9]{4}","",record$id))
    abbreviation<-sub("WORKSHOP$","",abbreviation)
    if(!grepl("^[A-Za-z0-9][A-Za-z0-9-]*$",abbreviation))
      stop("Use letters, digits or hyphens in presentation venue_abbreviation: ",record$id,call.=FALSE)
    return(paste0("content/presentations/",section,"/",date,"_",abbreviation,"/index.qmd"))
  }
  url<-record$url %or% ""
  local<-sub("^https?://salernos[.]github[.]io/","",url)
  if(grepl("^content/presentations/(talks|posters|workshops)/[^/]+/index[.]html$",local))
    return(sub("[.]html$",".qmd",local))
  paste0("content/presentations/",section,"/",record$id,"/index.qmd")
}

cv_publication_url <- function(record) {
  if(!cv_empty(record$doi))return(paste0("https://doi.org/",normalize_doi(record$doi)))
  url<-record$url %or% record$public_url %or% record$page %or% ""
  if(!cv_empty(record$presentation_type)&&(!nzchar(url)||grepl("^https?://salernos[.]github[.]io/content/presentations/",url)))
    return(paste0("https://salernos.github.io/",sub("[.]qmd$",".html",presentation_page_path(record))))
  if(nzchar(url))return(url)
  if(!cv_empty(record$presentation_type))return(paste0("https://salernos.github.io/",sub("[.]qmd$",".html",presentation_page_path(record))))
  ""
}
cv_software_publication <- function(record,store) {
  if(cv_empty(record$publication_id))return(NULL)
  hits<-Filter(function(p)identical(p$id,record$publication_id),store$records$publications)
  if(length(hits)!=1)stop("Software publication_id must resolve to one publication: ",record$id,call.=FALSE)
  hits[[1]]
}
cv_software_resources <- function(record,store) {
  resources<-list()
  add<-function(key,label,url)if(!cv_empty(url))resources[[length(resources)+1L]]<<-list(key=key,label=label,url=as.character(url))
  add("repository_url",if(grepl("^https://github[.]com/",record$repository_url %or% ""))"GitHub"else "Repository",record$repository_url)
  add("documentation_url","Documentation",record$documentation_url)
  registry<-record$registry_url %or% ""
  label<-if(grepl("^https?://([^/]+[.])?(cran[.]r-project[.]org|cran[.]rstudio[.]com|cran[.]rstudio[.]org)/",registry))"CRAN"else if(grepl("^https://pypi[.]org/",registry))"PyPI"else if(grepl("^https?://(www[.])?bioconductor[.]org/",registry))"Bioconductor"else if(grepl("^https://(www[.])?npmjs[.]com/",registry))"npm"else "Registry"
  add("registry_url",label,registry)
  if(!cv_empty(record$doi))add("software_doi_url","Software DOI",paste0("https://doi.org/",normalize_doi(record$doi)))
  paper<-cv_software_publication(record,store)
  if(!is.null(paper))add("related_publication_url","Related paper",cv_publication_url(paper))
  resources
}
cv_date_fields <- c("start_date","end_date","participation_start_date","participation_end_date","subaward_start_date","subaward_end_date","transfer_initiated","funded_effort_start","role_start_date","role_end_date","final_publication_date","expected_graduation_date","examination_date","application_date","graduation_date","award_date","completion_date","release_date","issued_date","expiry_date","date","publication_date","acceptance_date","year")
cv_date_bound <- function(x,end=FALSE) {
  x<-as.character(x)
  if(nchar(x)==4)x<-paste0(x,if(end)"-12-31"else "-01-01")
  if(nchar(x)==7)x<-paste0(x,if(end)"-31"else "-01")
  x
}

cv_validate_store <- function(store,scope="source",quiet=FALSE) {
  errors<-character();issues<-character();add<-function(x)errors<<-c(errors,x)
  incomplete<-function(x){if(scope=="publish")add(x)else issues<<-c(issues,x)}
  ids<-character();dois<-character();all_records<-list();included<-0L;excluded<-0L
  orgs<-vapply(store$records$organizations,function(r)r$id %or% "","")
  schema<-store$schema
  allowed_tags<-unique(c(unlist(schema$keywords,use.names=FALSE),unlist(schema$publication_types),unlist(schema$presentation_types)))
  grant_roles<-schema$collections$grants
  if(!setequal(names(grant_roles$role_labels),unlist(grant_roles$enums$role)))add("Grant role labels must cover the allowed role codes exactly")
  for(kind in names(store$records)) {
    bib<-kind %in% names(schema$bibliographies)
    spec<-schema$collections[[kind]] %or% list()
    if(kind=="profile")spec$required<-c("name","current_appointment")
    if(kind=="organizations")spec$required<-"name"
    if(kind=="licenses_certifications")spec$required<-c("title","institution","issued_date")
    for(i in seq_along(store$records[[kind]])) {
      r<-store$records[[kind]][[i]];at<-paste(kind,"record",i)
      if(!is.list(r)){add(paste(at,"must be a record map"));next}
      id<-r$id %or% ""
      if(length(id)!=1||is.na(id)||!grepl("^[A-Za-z][A-Za-z0-9_.:-]*$",id))add(paste(at,"invalid or missing ID"))
      ids<-c(ids,as.character(id));all_records[[length(all_records)+1L]]<-r
      is_included<-cv_included(r)
      if(is_included)included<-included+1L else excluded<-excluded+1L
      if(identical(r$visibility,"private")||identical(r$visibility,"confidential"))add(paste(at,"private material cannot be stored in public academic files"))
      retired<-intersect(names(r),cv_migration_fields)
      if(kind=="grants")retired<-union(retired,intersect(names(r),cv_grant_legacy_fields))
      if(kind=="software"&&length(intersect(names(r),cv_software_legacy_fields)))add(paste(at,"replace retired software role/citation_authors fields with authors"))
      if(length(retired))add(paste(at,"remove retired migration fields:",paste(retired,collapse=", ")))
      required<-if(bib)c("title","author")else spec$required
      if(bib&& !((r$status %or% "") %in% c("accepted","in-press")))required<-c(required,"year")
      if(is_included||bib) {
        missing<-required[vapply(required,function(f)cv_empty(r[[f]]),TRUE)]
        if(length(missing)) {
          # Keep unknown grant agencies/software credits visible without fabricating
          # values. A complete CV build still requires these facts.
          optional_source<-if(kind=="grants")"funding_agency"else if(kind=="software")"authors"else character()
          hard<-setdiff(missing,optional_source);soft<-intersect(missing,optional_source)
          if(length(hard))add(paste(at,"missing required fields:",paste(hard,collapse=", ")))
          if(length(soft))incomplete(paste(at,"missing required fields:",paste(soft,collapse=", ")))
        }
        for(f in setdiff(required,c("author","authors")))if(!cv_empty(r[[f]])&&(is.list(r[[f]])||length(r[[f]])!=1))add(paste(at,"required field must be scalar:",f))
      }
      if(scope=="publish"&&is_included)for(f in spec$release_required %or% character())if(cv_empty(r[[f]]))add(paste(at,"requires",f,"before full release"))
      for(f in intersect(cv_date_fields,names(r)))if(!cv_empty(r[[f]])&&!valid_academic_date(r[[f]]))add(paste(at,"invalid date field",f))
      if(!cv_empty(r$start_date)&&!cv_empty(r$end_date)&&cv_date_bound(r$start_date)>cv_date_bound(r$end_date,TRUE))add(paste(at,"end_date predates start_date"))
      if(identical(r$status,"current")&&!cv_empty(r$end_date))add(paste(at,"current record cannot have an end_date"))
      if(is_included)for(f in names(spec$enums))if(!cv_empty(r[[f]])&&!r[[f]] %in% spec$enums[[f]])add(paste(at,"invalid controlled value for",f))
      if(is_included)for(f in c("institution","organization","funding_agency")) {
        v<-r[[f]]
        if(!cv_empty(v)&&grepl("^org-",v)) {
          if(!v %in% orgs)add(paste(at,"broken organization reference in",f))
        }
      }
      if(!is.null(r$topics)&&any(!unlist(r$topics,use.names=FALSE) %in% schema$keywords$areas))add(paste(at,"unknown research-area topic"))
      if(kind=="software"&&!cv_empty(r$authors)) {
        if(!is.list(r$authors)||!is.null(names(r$authors)))add(paste(at,"authors must be a list of name/roles records"))
        else {
          for(j in seq_along(r$authors)) {
            a<-r$authors[[j]];credit_at<-paste(at,paste0("(",id,")"),"author",j)
            if(!is.list(a)){add(paste(credit_at,"must be a name/roles record"));next}
            if(cv_empty(a$name)||!is.character(a$name)||length(a$name)!=1)add(paste(credit_at,"requires a scalar name"))
            if(cv_empty(a$roles)) {
              if(is_included)incomplete(paste(credit_at,"missing roles; confirm upstream credits"))
            } else {
              roles<-unlist(a$roles,use.names=FALSE)
              if(!is.character(roles)||!length(roles)||any(!roles %in% names(spec$author_role_labels)))add(paste(credit_at,"invalid software author role code"))
            }
          }
          if(is_included&&!length(cv_software_authors(r,TRUE)))incomplete(paste(at,paste0("(",id,")"),"has no verified author (aut) credits; confirm authors and roles"))
        }
      }
      if(kind=="publications"&&r$status %or% "" %in% c("submitted","in-preparation"))add(paste(at,"unpublished records belong in private/, outside public build inputs"))
      if(bib) {
        if(any(!record_keywords(r) %in% allowed_tags))add(paste(at,"unknown bibliography keyword"))
        if(!cv_empty(r$doi)) {
          doi<-normalize_doi(r$doi);dois<-c(dois,doi)
          if(!grepl("^10\\.[0-9]{4,9}/[^[:space:]]+$",doi))add(paste(at,"invalid DOI format"))
        }
        if(is_included) {
          families<-tolower(vapply(unclass(r$author),function(a)paste(a$family,collapse=" "),""))
          if(any(gsub("[[:punct:][:space:]]","",families) %in% c("others","etal")))incomplete(paste(at,"truncated author list; supply all authors in source order"))
          need<-if(kind=="publications")c("publication_type","bibliography_category","status")else c("presentation_type","status","date","venue")
          missing<-need[vapply(need,function(f)cv_empty(r[[f]]),TRUE)]
          if(length(missing))add(paste(at,"missing CV classification:",paste(missing,collapse=", ")))
          if(kind=="publications") {
            if(!cv_empty(r$final_publication_date)&&!cv_empty(r$year)&&substr(r$final_publication_date,1,4)!=as.character(r$year))add(paste(at,"final publication date and citation year disagree"))
            if(identical(r$bibliography_category,"peer-reviewed-conference")&&(!identical(r$publication_type,"conference-paper")||!cv_true(r$peer_reviewed)))add(paste(at,"peer-reviewed conference category requires conference-paper type and peer_reviewed: true"))
            if(identical(r$bibliography_category,"original-research")&&cv_false(r$original_research))add(paste(at,"original-research category conflicts with original_research: false"))
            if(!r$publication_type %or% "" %in% schema$publication_types)add(paste(at,"invalid publication_type"))
            if(!r$bibliography_category %or% "" %in% schema$bibliography_categories)add(paste(at,"invalid bibliography_category"))
            if(xor(identical(r$publication_type,"published-abstract"),identical(r$bibliography_category,"published-abstract")))add(paste(at,"abstract type/category disagree"))
            if(!r$status %or% "" %in% schema$publication_statuses)add(paste(at,"invalid publication status"))
            unpublished<-r$status %or% "" %in% c("submitted","in-preparation","listed")
            if(!unpublished&&cv_empty(r$journal)&&cv_empty(r$booktitle)&&cv_empty(r$publisher)&&cv_empty(r$url))add(paste(at,"missing publication venue or publisher"))
            if(!unpublished&&identical(r$publication_type,"journal-article")&&cv_empty(r$journal))add(paste(at,"journal-article requires the verified journal name"))
            if(r$status %or% "" %in% c("accepted","in-press")&&cv_empty(r$acceptance_date)&&cv_empty(r$date)&&cv_empty(r$year))add(paste(at,"in-press record needs a known date at its actual precision"))
          } else {
            if(!r$presentation_type %or% "" %in% schema$presentation_types)add(paste(at,"invalid presentation_type"))
            if(!r$status %or% "" %in% schema$presentation_statuses)add(paste(at,"invalid presentation status"))
            if(!cv_empty(r$materials_status)&&!r$materials_status %in% schema$presentation_materials_statuses)add(paste(at,"invalid materials_status"))
            if(identical(r$materials_status,"not-public")&&any(vapply(c("materials_url","materials","file","repository_url"),function(f)!cv_empty(r[[f]]),TRUE)))add(paste(at,"not-public materials cannot also have public resource links"))
          }
          restricted<-tolower(r$pubstate %or% "") %in% c("submitted","unpublished","in-preparation","under-review")||cv_true(r$draft)
          if(restricted&&!r$status %or% "" %in% c("submitted","in-preparation"))add(paste(at,"publication status disagrees with draft/pubstate metadata"))
        }
        if(!cv_empty(r$date)&&!cv_empty(r$year)&&substr(r$date,1,4)!=as.character(r$year))add(paste(at,"date and year disagree"))
      }
      for(f in intersect(c("page","file","photo","url","public_url","repository_url","documentation_url","registry_url","materials_url","field_url","minor_url"),names(r))) {
        v<-r[[f]]
        if(!cv_empty(v)&&!grepl("^(https?://|mailto:)",v)) {
          ok<-tryCatch({public_path(sub("#.*$","",sub("^/","",v)),store$root);TRUE},error=function(e)FALSE)
          if(!ok)add(paste(at,"broken or unsafe local link in",f))
        }
      }
      if(kind=="mentoring") {
        if(cv_empty(r[["role"]])&&!length(r$roles))add(paste(at,"requires a mentoring role or structured roles"))
        if(!cv_empty(r[["role"]])&&length(r$roles))add(paste(at,"use one role representation, not role plus roles"))
        for(role in r$roles %or% list()) {
          if(!is.list(role)){add(paste(at,"mentoring role must be a record"));next}
          if(cv_empty(role$type)||!role$type %in% names(schema$collections$mentoring$role_labels))add(paste(at,"invalid mentoring role type"))
          if(!cv_empty(role$status)&&!role$status %in% schema$mentoring_role_statuses)add(paste(at,"invalid mentoring role status"))
          if(!cv_empty(role$application_status)&&!role$application_status %in% schema$fellowship_application_statuses)add(paste(at,"invalid fellowship application status"))
          if(!cv_empty(role$award_status)&&!role$award_status %in% c("pending","awarded","not-awarded","completed"))add(paste(at,"invalid fellowship award status"))
          for(f in intersect(cv_date_fields,names(role)))if(!cv_empty(role[[f]])&&!valid_academic_date(role[[f]]))add(paste(at,"invalid mentoring role date",f))
          if(!cv_empty(role$start_date)&&!cv_empty(role$end_date)&&cv_date_bound(role$start_date)>cv_date_bound(role$end_date,TRUE))add(paste(at,"mentoring role end precedes start"))
          if(identical(role$status,"current")&&!cv_empty(role$end_date))add(paste(at,"current mentoring role cannot have an end date"))
        }
        if(!cv_empty(r$research_credit$status)&&!r$research_credit$status %in% schema$research_credit_statuses)add(paste(at,"invalid research credit status"))
      }
      if(kind=="mentoring"&&!isTRUE(r$public_cv))add(paste(at,"unapproved trainee details belong in private/, not the public catalog"))
      if(kind=="grants") {
        if(!cv_empty(r$participation_start_date)&&!cv_empty(r$start_date)&&cv_date_bound(r$participation_start_date)<cv_date_bound(r$start_date))add(paste(at,"participation starts before parent award"))
        if(identical(r$status,"pending"))add(paste(at,"pending proposals belong in private/, outside public build inputs"))
        for(pair in list(c("participation_start_date","participation_end_date"),c("subaward_start_date","subaward_end_date"))) {
          start<-r[[pair[1]]];end<-r[[pair[2]]]
          if(!cv_empty(start)&&!cv_empty(end)&&cv_date_bound(start)>cv_date_bound(end,TRUE))add(paste(at,"invalid date range",pair[1]))
        }
        if(!cv_empty(r$effort_percent)&&(!is.numeric(r$effort_percent)||length(r$effort_percent)!=1L||r$effort_percent<0||r$effort_percent>100))add(paste(at,"effort_percent must be between 0 and 100"))
        for(period in r$subaward_budget_periods %or% list()) {
          if(!is.list(period)){add(paste(at,"budget period must be a record"));next}
          for(f in c("start_date","end_date"))if(cv_empty(period[[f]])||!valid_academic_date(period[[f]]))add(paste(at,"invalid budget period",f))
          if(valid_academic_date(period$start_date)&&valid_academic_date(period$end_date)) {
            if(cv_date_bound(period$start_date)>cv_date_bound(period$end_date,TRUE))add(paste(at,"budget period end precedes start"))
            if(!cv_empty(r$subaward_start_date)&&cv_date_bound(period$start_date)<cv_date_bound(r$subaward_start_date))add(paste(at,"budget period predates subaward"))
            if(!cv_empty(r$subaward_end_date)&&cv_date_bound(period$end_date,TRUE)>cv_date_bound(r$subaward_end_date,TRUE))add(paste(at,"budget period exceeds subaward"))
          }
          for(f in c("total_award_amount","direct_costs"))if(cv_empty(period[[f]])||!is.numeric(period[[f]])||length(period[[f]])!=1L||period[[f]]<0)add(paste(at,"invalid budget period amount",f))
          if(is.numeric(period$direct_costs)&&is.numeric(period$total_award_amount)&&period$direct_costs>period$total_award_amount)add(paste(at,"budget period direct costs exceed total"))
        }
        if(!cv_empty(r$participation_end_date)&&valid_academic_date(r$participation_end_date)) {
          if(!cv_empty(r$start_date)&&valid_academic_date(r$start_date)&&cv_date_bound(r$participation_end_date,TRUE)<cv_date_bound(r$start_date))add(paste(at,"participation_end_date predates start_date"))
          if(!cv_empty(r$end_date)&&valid_academic_date(r$end_date)&&cv_date_bound(r$participation_end_date)>cv_date_bound(r$end_date,TRUE))add(paste(at,"participation_end_date exceeds end_date"))
        }
        monetary<-c("total_award_amount","subaward_amount")
        for(f in monetary)if(!cv_empty(r[[f]])&&(!is.numeric(r[[f]])||length(r[[f]])!=1||r[[f]]<0))add(paste(at,"invalid monetary amount in",f))
      }
      if(kind=="software"&&!cv_empty(r$publication_id)&&!r$publication_id %in% vapply(store$records$publications,function(p)p$id,""))add(paste(at,"Broken cross-reference: publication_id must refer to a publication"))
      if(any(c("home_address","private_notes","confidential_notes","research_ideas") %in% names(r)))add(paste(at,"contains a field reserved for private information"))
    }
  }
  if(anyDuplicated(ids))add("Duplicate record IDs or citation keys across the academic catalog")
  if(anyDuplicated(dois))add("Duplicate normalized DOI across bibliographies")
  for(r in all_records)for(f in intersect(c("current_appointment","publication_id","related_publications","related_grants","related_presentations","mentoring_ids","trainee_id","presenter_id","concurrent_with"),names(r))) {
    refs<-unlist(r[[f]],use.names=FALSE)
    if(length(refs)&&any(!refs %in% ids))add(paste("Broken cross-reference in",f))
  }
  if(length(store$records$profile)!=1)add("Exactly one profile is required")
  if(length(errors))stop(paste(c("Academic record validation failed:",paste0("- ",unique(errors))),collapse="\n"),call.=FALSE)
  if(!quiet){cat("Validated public academic catalog:",included,"included records;",excluded,"excluded from CV output.\n");if(length(issues))cat(length(unique(issues)),"metadata completeness issues remain; full CV release is blocked until resolved.\n")}
  invisible(list(included_count=included,excluded_count=excluded,metadata_issues=unique(issues)))
}

cv_issue_details <- function(store,issues) {
  lapply(issues,function(issue) {
    match<-regmatches(issue,regexec("^([a-z_]+) record ([0-9]+)",issue))[[1]]
    if(length(match)!=3)return(list(issue=issue))
    kind<-match[2];record<-store$records[[kind]][[as.integer(match[3])]]
    list(id=record$id,title=gsub("[{}]","",record$title %or% record$degree %or% ""),file=record[["source-file"]] %or% paste0("data/",kind,".yml"),issue=issue)
  })
}

cv_data_hash <- function(store) {
  checks<-tools::md5sum(vapply(store$inputs,public_path,"",root=store$root))
  file<-tempfile();on.exit(unlink(file))
  writeLines(paste(store$inputs,unname(checks)),file)
  unname(tools::md5sum(file))
}

# Released downloads are reviewed copies, independent of ordinary site rendering.
cv_code_hash <- function(root=academic_root()) {
  base<-"content/cv/source"
  files<-c(file.path(base,c("full.qmd","standardized.qmd","_quarto.yml","helpers.R","cv-style.tex")),"scripts/records.R",file.path(base,"_extensions",list.files(file.path(root,base,"_extensions"),recursive=TRUE)))
  checks<-tools::md5sum(vapply(files,public_path,"",root=root))
  file<-tempfile();on.exit(unlink(file))
  writeLines(paste(files,unname(checks)),file)
  unname(tools::md5sum(file))
}
cv_downloads <- function(root=academic_root(),strict=TRUE) {
  manifest<-cv_read_yaml("data/cv-releases.yml",root);links<-list()
  for(name in names(manifest$documents %or% list())) {
    doc<-manifest$documents[[name]]
    if(!isTRUE(doc$approved))next
    if(!name %in% c("comprehensive","standardized"))stop("Unknown released CV profile.",call.=FALSE)
    file<-tryCatch(public_path(doc$path,root),error=function(e)NULL)
    valid<-!is.null(file)&&identical(unname(tools::md5sum(file)),doc$md5)&&identical(cv_data_hash(cv_read_store(root)),doc$data_hash)&&identical(cv_code_hash(root),doc$code_hash)
    if(!valid){if(strict)stop("Released CV is stale or missing; regenerate and review before rendering downloads.",call.=FALSE)else next}
    links[[name]]<-paste0("/",doc$path)
  }
  list(primary=links$standardized,secondary=links$comprehensive)
}

# Release already rendered/reviewed PDFs; ordinary Quarto builds never call this.
cv_release <- function(approved=FALSE,root=academic_root(),profile="standardized") {
  if(!isTRUE(approved))stop("Public replacement requires explicit review and approval.",call.=FALSE)
  if(!profile %in% c("standardized","comprehensive"))stop("Choose a CV profile to release.",call.=FALSE)
  old<-setwd(root);on.exit(setwd(old))
  store<-cv_read_store();cv_validate_store(store,scope="publish")
  kind<-if(profile=="standardized")"Standardized" else "Full"
  if(system2("Rscript",c("scripts/test-cv.R",kind))!=0L)stop("CV checks failed; public downloads unchanged.",call.=FALSE)
  release<-cv_read_yaml("data/cv-releases.yml")
  file<-paste0("SSalerno_CV_",kind,".pdf")
  from<-file.path("content/cv/_build",file);to<-file.path("content/cv",file)
  report<-jsonlite::read_json(sub("[.]pdf$",".json",from))
  if(!file.copy(from,to,overwrite=TRUE))stop("Could not copy approved CV.",call.=FALSE)
  release$documents[[profile]]<-list(path=to,md5=unname(tools::md5sum(to)),data_hash=report$data_hash,code_hash=report$code_hash,approved=TRUE)
  yaml::write_yaml(release,"data/cv-releases.yml")
  cat("Approved PDFs copied locally. Nothing committed, pushed or deployed.\n")
}
