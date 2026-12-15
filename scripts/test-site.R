# Tests projections using a temporary public catalog, never the private directory.
source("scripts/site.R")
root<-academic_root()
fixture<-tempfile("software-output-tests-")
dir.create(file.path(fixture,"data"),recursive=TRUE)
dir.create(file.path(fixture,"content/software"),recursive=TRUE)
invisible(file.copy(list.files("data",pattern="[.](yml|bib)$",full.names=TRUE),file.path(fixture,"data")))
yaml::write_yaml(list(schema_version = 1L, documents = list()), file.path(fixture,"data/cv-releases.yml"))
invisible(file.copy("data/apa.csl",file.path(fixture,"data/apa.csl")))
photo<-cv_read_yaml("data/profile.yml",fixture)$profile$photo
if(!cv_empty(photo)) {
  destination<-file.path(fixture,photo)
  dir.create(dirname(destination),recursive=TRUE,showWarnings=FALSE)
  stopifnot(file.copy(public_path(photo,root),destination))
}
writeLines("project:\n  type: website",file.path(fixture,"_quarto.yml"))
writeLines(c("---","title: Old duplicated title","aliases:","  - /pages/software/ipd.html","---","","### Overview","","Handwritten overview survives.","","::: {.software-links}","- [Old link](https://example.invalid/obsolete)",":::"),file.path(fixture,"content/software/ipd.qmd"))
on.exit_cleanup<-function()unlink(fixture,recursive=TRUE)
tryCatch({
  store<-cv_read_store(fixture)
  workshops<-xml2::read_html(as.character(site_workshops(fixture)))
  stopifnot(length(xml2::xml_find_all(workshops,"//article[contains(@class,'workshop-project')]"))==3L,
    length(xml2::xml_find_all(workshops,"//article[contains(@class,'workshop-project--available')]//a"))>0L,
    length(xml2::xml_find_all(workshops,"//article[contains(@class,'workshop-project--soon')]//a"))==0L)
  stopifnot(site_date_label("2026-09-03")=="Sep 3, 2026",site_date_label("2026-09")=="Sep 2026",site_date_label("2026")=="2026")
  # Generated media must survive Markdown parsing as controls, not printed HTML.
  media_md<-file.path(fixture,"media.md");media_html<-file.path(fixture,"media.html")
  writeLines(site_video("V3iGTrot7Ig","STATCOM"),media_md)
  stopifnot(system2("quarto",c("pandoc",shQuote(media_md),"--from=markdown","--to=html","--output",shQuote(media_html)))==0L)
  media<-xml2::read_html(media_html)
  stopifnot(length(xml2::xml_find_all(media,"//button[@data-video-id]"))==1L,length(xml2::xml_find_all(media,"//pre"))==0L)
  # Public HTML decodes display text and never offers an empty abstract action.
  bibliography<-xml2::read_html(as.character(site_bibliography("publications",TRUE,fixture)))
  cards<-xml2::xml_find_all(bibliography,"//article[contains(@class,'publication-entry')]")
  stopifnot(length(cards)>3L,length(xml2::xml_find_all(bibliography,"//input[@id='publication-search']"))==1L)
  for(card in cards) {
    abstract<-trimws(xml2::xml_text(xml2::xml_find_first(card,".//div[@class='payload-abstract']")))
    has_action<-length(xml2::xml_find_all(card,".//button[@data-action='abstract']"))>0
    stopifnot(identical(has_action,nzchar(abstract)&&abstract!="NA"))
  }
  # Both the visible bibliography and citeproc payload exclude nonpublic states.
  for(status in c("submitted","in-preparation","private","draft","unpublished"))
    stopifnot(!site_publication_visible(list(status=status)))
  stopifnot(site_publication_visible(list(status="published")),
    site_publication_visible(list(status="accepted")),
    site_publication_visible(list(status="preprint",preprint="https://example.org/preprint")),
    !site_publication_visible(list(status="submitted",preprint="https://example.org/preprint")))
  # A nonpublic paper linked to software must not enter page or listing metadata.
  software_with_paper<-Filter(function(r)!cv_empty(r$publication_id),store$records$software)[[1]]
  hidden_paper_store<-store
  paper_index<-which(vapply(hidden_paper_store$records$publications,function(r)identical(r$id,software_with_paper$publication_id),TRUE))
  hidden_paper_store$records$publications[[paper_index]]$status<-"submitted"
  hidden_paper_store$records$publications[[paper_index]]$doi<-"10.9999/synthetic-private"
  hidden_software<-software_page_text(software_with_paper,hidden_paper_store)
  stopifnot(!grepl("synthetic-private|related_publication_url",hidden_software))
  citation_md<-file.path(fixture,"public-citations.md")
  citation_html<-file.path(fixture,"public-citations.html")
  writeLines(as.character(site_bibliography_page("publications",TRUE,fixture)),citation_md)
  stopifnot(system2("quarto",c("pandoc",shQuote(citation_md),"--from=markdown","--to=html","--citeproc",paste0("--bibliography=",shQuote(file.path(fixture,"data/publications.bib"))),paste0("--csl=",shQuote(file.path(fixture,"data/apa.csl"))),"--output",shQuote(citation_html)))==0L)
  citations<-xml2::read_html(citation_html)
  keys<-attr(site_bibliography("publications",TRUE,fixture),"public-citation-keys")
  publication_bib<-RefManageR::ReadBib(file.path(fixture,"data/publications.bib"),check=FALSE)
  article_keys<-names(publication_bib)[vapply(names(publication_bib),function(k)
    site_publication_visible(publication_bib[k]) &&
      as.character(publication_bib[k]$bibliography_category %or% "") %in% c("original-research","other-peer-reviewed"),TRUE)]
  stopifnot(setequal(keys,article_keys),
    !any(c("afiaz2026pb3800","dekker2026enabling","gronsbell2026predictioncurriculum") %in% keys))
  refs<-xml2::xml_attr(xml2::xml_find_all(citations,"//div[starts-with(@id,'ref-')]"),"id")
  stopifnot(setequal(refs,paste0("ref-",keys)))
  nonpublic<-Filter(function(r)!site_publication_visible(r),store$records$publications)
  for(r in nonpublic)stopifnot(!grepl(r$id,paste(readLines(citation_html),collapse="\n"),fixed=TRUE))
  metadata<-paste(xml2::xml_text(xml2::xml_find_all(bibliography,"//div[@class='pub-meta']")),collapse=" ")
  stopifnot(!grepl("\\&",metadata,fixed=TRUE))
  site_build("prepare",fixture)
  stopifnot(!dir.exists(file.path(fixture,"pages")),!dir.exists(file.path(fixture,"output")))
  presentation_pages<-list.files(file.path(fixture,"content/presentations"),pattern="^index[.]qmd$",recursive=TRUE,full.names=TRUE)
  stopifnot(length(presentation_pages)==length(store$records$presentations))
  presentation_hash<-tools::md5sum(presentation_pages)
  presentation_write_outputs(store)
  stopifnot(identical(presentation_hash,tools::md5sum(presentation_pages)))
  # Restricted records must fail before pages or their searchable metadata are written.
  for (field in c("status", "draft", "public", "published")) {
    restricted_store<-store
    restricted_store$records$presentations[[1]][[field]]<-switch(field,status="private",draft=TRUE,FALSE)
    restricted_error<-tryCatch({presentation_write_outputs(restricted_store);NULL},error=identity)
    stopifnot(inherits(restricted_error,"error"),
      identical(presentation_hash,tools::md5sum(presentation_pages)))
  }
  # A new bibliography record gets a page without inventing a day or materials.
  future<-store
  future_record<-list(id="test-future-seminar",bibtype="Misc",title="{Synthetic {AI} Seminar}",author=person("Stephen","Salerno"),year="2027",date="2027-04",date_label="April 2027",keywords="seminar",presentation_type="seminar",status="scheduled",venue="Synthetic seminar")
  future$records$presentations<-c(future$records$presentations,list(future_record))
  presentation_write_outputs(future)
  future_path<-file.path(fixture,presentation_page_path(future_record))
  future_page<-software_page_read(future_path)
  stopifnot(is.null(future_page$meta[["date"]]),future_page$meta$"presentation-sort"=="2027-04",future_page$meta$"presentation-id"==future_record$id,!grepl("<iframe",future_page$body,fixed=TRUE))
  stopifnot(future_page$meta$language$"title-block-published"=="Presented",grepl('class="pub-meta presentation-date"',future_page$body,fixed=TRUE))
  pending<-future_record;pending$materials_status<-"pending"
  pending_text<-presentation_page_text(pending,future,presentation_page_path(pending),future_page)
  stopifnot(grepl("Presentation materials will be added when available.",pending_text,fixed=TRUE),!grepl("[View slides",pending_text,fixed=TRUE))
  pdf_record<-future_record;pdf_record$materials_url<-"https://example.org/slides.pdf"
  pdf_text<-presentation_page_text(pdf_record,future,presentation_page_path(pdf_record),future_page)
  stopifnot(grepl('data-pdf-src="https://example.org/slides.pdf"',pdf_text,fixed=TRUE),!grepl('<iframe[^>]+ src=',pdf_text,perl=TRUE),grepl('presentation-preview',pdf_text,fixed=TRUE))
  cat("\nHandwritten presentation notes survive.\n",file=future_path,append=TRUE)
  future$records$presentations[[length(future$records$presentations)]]$materials_url<-"https://example.org/slides"
  future$records$presentations[[length(future$records$presentations)]]$repository_url<-"https://github.com/example/slides"
  presentation_write_outputs(future)
  future_page<-software_page_read(future_path)
  stopifnot(grepl("Handwritten presentation notes survive.",future_page$body,fixed=TRUE),grepl("https://example.org/slides",future_page$body,fixed=TRUE),grepl("https://github.com/example/slides",future_page$body,fixed=TRUE))
  # Month-only RSS entries retain their precision instead of getting today's date.
  presentation_feed<-file.path(fixture,"_site/content/presentations/talks.xml")
  dir.create(dirname(presentation_feed),recursive=TRUE)
  writeLines('<rss xmlns:dc="http://purl.org/dc/elements/1.1/"><channel><item><link>https://example.org/content/presentations/talks/test-future-seminar/index.html</link><pubDate>Mon, 01 Nov 2026 00:00:00 GMT</pubDate></item></channel></rss>',presentation_feed)
  presentation_finalize_feeds(future)
  feed<-xml2::read_xml(presentation_feed)
  stopifnot(length(xml2::xml_find_all(feed,".//pubDate"))==0L,xml2::xml_text(xml2::xml_find_first(feed,".//dc:date",xml2::xml_ns(feed)))=="2027-04")
  # Confirming an exact day renames the folder and preserves prose/media/old URLs.
  future$records$presentations[[length(future$records$presentations)]]$date<-"2027-04-08"
  future$records$presentations[[length(future$records$presentations)]]$venue_abbreviation<-"TEST"
  writeBin(charToRaw("synthetic media payload"),file.path(dirname(future_path),"slides.pdf"))
  presentation_write_outputs(future)
  renamed<-file.path(fixture,presentation_page_path(future$records$presentations[[length(future$records$presentations)]]))
  stopifnot(!file.exists(future_path),file.exists(renamed),grepl("2027-04-08_TEST/index.qmd$",renamed))
  renamed_page<-software_page_read(renamed)
  stopifnot(grepl("Handwritten presentation notes survive.",renamed_page$body,fixed=TRUE),"/content/presentations/talks/test-future-seminar/index.html" %in% unlist(renamed_page$meta$aliases),rawToChar(readBin(file.path(dirname(renamed),"slides.pdf"),"raw",n=100))=="synthetic media payload")
  # A confirmed nonpublic state keeps metadata/prose, without auto-embedding a PDF.
  nonpublic<-future$records$presentations[[length(future$records$presentations)]]
  nonpublic$materials_url<-nonpublic$repository_url<-NULL
  nonpublic$materials_status<-"not-public"
  nonpublic_text<-presentation_page_text(nonpublic,future,presentation_page_path(nonpublic),renamed_page)
  stopifnot(grepl("Materials for this presentation are not publicly available.",nonpublic_text,fixed=TRUE),grepl("Handwritten presentation notes survive.",nonpublic_text,fixed=TRUE),!grepl("<iframe|example.org/slides|github.com/example/slides",nonpublic_text))
  conflicting<-store;conflicting$records$presentations[[1]]$materials_status<-"not-public"
  conflicting$records$presentations[[1]]$materials_url<-"https://example.org/slides"
  error<-tryCatch({cv_validate_store(conflicting,quiet=TRUE);NULL},error=identity)
  stopifnot(inherits(error,"error"),grepl("not-public materials",conditionMessage(error),fixed=TRUE))
  # The shared activity feed spans categories, excludes future/draft events,
  # and displays partial dates at their recorded precision.
  catalog<-store
  event<-future_record;event$id<-"test-recent-event";event$date<-"2027-06-11"
  upcoming<-event;upcoming$id<-"test-upcoming";upcoming$date<-"2027-07-01"
  draft<-event;draft$id<-"test-draft";draft$date<-"2027-06-12";draft$draft<-TRUE
  catalog$records$presentations<-list(event,upcoming,draft)
  paper<-list(id="test-paper",title="Synthetic paper",date="2027-06-09",year="2027",status="published",journal="Synthetic journal",doi="10.1234/synthetic")
  year_only<-paper;year_only$id<-"test-year-only";year_only$date<-NULL
  catalog$records$publications<-list(paper,year_only)
  catalog$records$software[[1]]$release_date<-"2027-06-10"
  entries<-site_activity_records(catalog,as.Date("2027-06-12"))
  stopifnot(identical(vapply(head(entries,3),function(a)a[["activity-type"]],""),c("Talk","Software","Paper")))
  stopifnot(!any(grepl("test-upcoming|test-draft",vapply(entries,function(a)a$path,""))))
  stopifnot(any(vapply(entries,function(a)identical(a[["date-label"]],"2027"),TRUE)))
  # Online dates outrank issue years; appointments and honors share the same feed.
  catalog$records$publications[[1]]$publication_date<-"2027-06-12"
  catalog$records$publications[[1]]$year<-"2028"
  catalog$records$appointments<-list(list(id="test-appointment",title="Professor",appointment_type="academic",start_date="2027-06-12",institution="Synthetic university"))
  catalog$records$honors<-list(list(id="test-award",title="Synthetic award",award_date="2027-06-12",organization="Synthetic society"))
  mixed<-site_activity_records(catalog,as.Date("2027-06-12"))
  stopifnot(all(c("Paper","Appointment","Award") %in% vapply(head(mixed,3),function(a)a[["activity-type"]],"")))
  stopifnot(all(vapply(head(mixed,3),function(a)a$date," ")=="2027-06-12"))
  owner<-site_author_html(person("Stephen","Salerno"),store$person$profile)
  other<-site_author_html(person("Yi","Li"),store$person$profile)
  stopifnot(grepl('<strong class="owner-name">Stephen Salerno</strong>',owner,fixed=TRUE),!grepl("<strong",other,fixed=TRUE))
  stopifnot(length(xml2::xml_find_all(bibliography,"//strong[@class='owner-name']"))>0L)
  markers<-xml2::xml_find_all(bibliography,"//span[@class='lab-star']")
  stopifnot(length(markers)>0L,all(xml2::xml_text(markers)=="*"),
    all(vapply(markers,function(m)xml2::xml_name(xml2::xml_parent(m))=="div" &&
      xml2::xml_attr(xml2::xml_find_first(m,"preceding-sibling::*[1]"),"class")=="owner-name",TRUE)),
    length(xml2::xml_find_all(bibliography,"//div[@class='pub-actions']//span[@class='lab-star']"))==0L)
  stopifnot(grepl('author-html:',future_page$text %or% paste(readLines(renamed),collapse="\n"),fixed=TRUE))
  pages<-list.files(file.path(fixture,"content/software"),pattern="[.]qmd$",full.names=TRUE)
  stopifnot(length(pages)==length(store$records$software))
  for(r in store$records$software) {
    page<-software_page_read(file.path(fixture,"content/software",paste0(software_slug(r),".qmd")))
    stopifnot(identical(page$meta$title,r$title),identical(as.character(page$meta$version),as.character(r$version)),identical(unname(unlist(page$meta$categories)),unname(vapply(unlist(r$topics),software_topic_label,""))))
    for(link in cv_software_resources(r,store))stopifnot(identical(page$meta[[link$key]],link$url),grepl(link$url,page$body,fixed=TRUE))
    stopifnot(grepl('Authors and contributors',page$body,fixed=TRUE),!grepl('Status:</',page$body,fixed=TRUE),!grepl('### Overview',page$body,fixed=TRUE))
    if(cv_empty(r$release_date))stopifnot(is.null(page$meta[["date"]]))
  }
  ipd_path<-file.path(fixture,"content/software/ipd.qmd")
  page<-software_page_read(ipd_path)
  stopifnot(grepl("Handwritten overview survives.",page$body,fixed=TRUE),!grepl("example.invalid/obsolete",page$body,fixed=TRUE),is.list(page$meta$aliases)||is.character(page$meta$aliases))
  outputs<-c(pages,file.path(fixture,"content/activity/listing.yml"))
  first_hash<-tools::md5sum(outputs)
  software_write_outputs(store)
  stopifnot(identical(first_hash,tools::md5sum(outputs)))
  activity<-yaml::read_yaml(file.path(fixture,"content/activity/listing.yml"))
  stopifnot(length(activity)==5L,identical(vapply(activity,function(a)a$title,""),vapply(head(site_activity_records(store),5),function(a)a$title,"")))
  event<-Filter(function(a)identical(a$path,"/content/software/scorcher.html"),software_activity_records(store))[[1]]
  stopifnot(identical(as.character(event$date),"2025-12-01"))
  # RSS must not turn a year-only citation into the date of the website build.
  feed_path<-file.path(fixture,"_site/content/software.xml")
  dir.create(dirname(feed_path),recursive=TRUE,showWarnings=FALSE)
  writeLines('<rss xmlns:dc="http://purl.org/dc/elements/1.1/"><channel><item><link>https://example.org/content/software/ipd.html</link><pubDate>Wed, 11 Mar 2026 00:00:00 GMT</pubDate></item><item><link>https://example.org/content/software/scorcher.html</link><pubDate>Wed, 18 Nov 2026 00:00:00 GMT</pubDate></item></channel></rss>',feed_path)
  site_build("finalize",fixture)
  feed<-xml2::read_xml(feed_path)
  items<-xml2::xml_find_all(feed,".//item")
  stopifnot(length(xml2::xml_find_all(items[[1]],"./pubDate"))==1L,length(xml2::xml_find_all(items[[2]],"./pubDate"))==0L,xml2::xml_text(xml2::xml_find_first(items[[2]],"./dc:date",xml2::xml_ns(feed)))=="2024")
  # A metadata edit must reach the web page, listing metadata and activity.
  changed<-store
  i<-which(vapply(changed$records$software,function(r)r$id=="software-ipd",TRUE))
  changed$records$software[[i]]$title<-"Updated software title"
  changed$records$software[[i]]$version<-"9.9.9"
  changed$records$software[[i]]$documentation_url<-"https://example.org/new-documentation"
  changed$records$software[[i]]$registry_url<-"https://pypi.org/project/synthetic-test/"
  software_write_outputs(changed)
  page<-software_page_read(ipd_path)
  stopifnot(page$meta$title=="Updated software title",page$meta$version=="9.9.9",page$meta$"registry-label"=="PyPI",grepl("Handwritten overview survives.",page$body,fixed=TRUE))
  j<-which(vapply(changed$records$software,function(r)r$id=="software-scorcher",TRUE))
  changed$records$software[[j]]$title<-"New activity title"
  changed$records$software[[j]]$description<-"New activity description"
  event<-Filter(function(a)identical(a$path,"/content/software/scorcher.html"),software_activity_records(changed))[[1]]
  stopifnot(event$title=="New activity title",event$description=="New activity description",as.character(event$date)=="2025-12-01")
  # Generated stale pages cannot silently outlive their canonical record.
  writeLines(c("---","software-id: software-obsolete","title: Obsolete","---"),file.path(fixture,"content/software/obsolete.qmd"))
  error<-tryCatch({software_write_outputs(changed);NULL},error=identity)
  stopifnot(inherits(error,"error"),grepl("obsolete generated software page",conditionMessage(error)))
  cat("Site tests passed: prepare/finalize phases, shared metadata/resources, preserved prose, exact-date handling, idempotence, activity chronology, registry labels and stale-page protection.\n")
},finally=on.exit_cleanup())
