# Website metadata, activity listing and RSS generation. No private files are inputs.
source("scripts/records.R")

# Website-only display text; PDF citations belong to BibLaTeX, not these helpers.
bib_text_to_plain <- function(x) {
  x <- as.character(x %or% "")
  if (!grepl("[\\\\{}$~]",x)) return(x)
  output <- tempfile(); errors <- tempfile()
  on.exit(unlink(c(output,errors)))
  pandoc <- file.path(dirname(normalizePath(Sys.which("quarto"))),"tools","pandoc")
  code <- system2(pandoc,c("--sandbox","--from=latex","--to=plain","--wrap=none"),input=x,stdout=output,stderr=errors)
  if(code != 0L)stop("Could not normalize public bibliography text.",call.=FALSE)
  trimws(gsub("\u00a0"," ",paste(readLines(output,warn=FALSE),collapse=" "),fixed=TRUE))
}
cv_label <- function(x) {
  x <- gsub("-"," ",as.character(x %or% ""),fixed=TRUE)
  paste0(toupper(substr(x,1,1)),substring(x,2))
}

# Website display helpers keep full/partial dates honest without changing CV rules.
site_date_label <- function(date) {
  date<-as.character(date %or% "")
  if(!valid_academic_date(date))return(date)
  if(nchar(date)==4)return(date)
  if(nchar(date)==7)return(format(as.Date(paste0(date,"-01")),"%b %Y"))
  sub(" 0"," ",format(as.Date(date),"%b %d, %Y"),fixed=TRUE)
}
# Shared, escaped website author markup; identity follows the CV's owner matcher.
# Display emphasis never changes the canonical names or exported citations.
site_author_html <- function(authors,profile,style="full",primary=FALSE) {
  if(is.null(authors)||!length(authors))return("")
  if(!inherits(authors,"person"))authors<-do.call(c,lapply(unlist(authors,use.names=FALSE),as.person))
  owner<-strsplit(sub("[[:space:]]+(Jr[.]?|Sr[.]?|II|III|IV)$","",profile$name),"[[:space:]]+")[[1]]
  paste(vapply(seq_along(authors),function(i) {
    owned<-identical(sub("[*]$","",paste(authors[i]$family,collapse=" ")),tail(owner,1)) &&
      startsWith(paste(authors[i]$given,collapse=" "),substr(owner[1],1,1))
    label<-if(style=="family") {if(owned)tail(owner,1)else paste(authors[i]$family,collapse=" ")}else format(authors[i],include=c("given","family"))
    if(owned && primary)label<-sub("[*]$","",label)
    label<-htmltools::htmlEscape(bib_text_to_plain(label))
    if(owned)paste0('<strong class="owner-name">',label,'</strong>',if(primary)'<span class="lab-star" aria-label="First or co-first author" title="First or co-first author">*</span>' else '')else label
  },""),collapse=", ")
}
# Public website eligibility is separate from inclusion in a complete local CV.
site_publication_visible <- function(r) {
  status<-as.character(r$status %or% "")
  !cv_true(r$draft)&&!cv_false(r$cv)&&
    (status %in% c("published","accepted","in-press")||
      (status=="preprint"&&!cv_empty(r$preprint)))
}
site_selected_work <- function(ids,store) {
  rows<-lapply(ids,function(id) {
    matches<-Filter(function(r)identical(r$id,id),store$records$publications)
    if(length(matches)!=1)stop("Selected research output not found: ",id,call.=FALSE)
    r<-matches[[1]]
    if(!site_publication_visible(r))stop("Selected output is not eligible for the public website: ",id,call.=FALSE)
    url<-cv_publication_url(r)
    if(!nzchar(url))stop("Selected output has no public destination: ",id,call.=FALSE)
    htmltools::tags$li(htmltools::tags$a(bib_text_to_plain(r$title),href=url),htmltools::tags$span(class="selected-work-venue",paste(bib_text_to_plain(r$journal %or% r$booktitle %or% ""),r$year,sep=" · ")))
  })
  # Quarto interprets an <aside> as margin content and changes every ancestor's
  # grid. A named complementary region stays inside the editorial column.
  as.character(htmltools::tags$div(class="research-outputs",role="complementary",`aria-label`="Selected publications",htmltools::tags$p(class="selected-work-heading","Selected publications"),htmltools::tags$ul(rows)))
}
site_video <- function(id,title) {
  stopifnot(grepl("^[A-Za-z0-9_-]{11}$",id))
  t<-htmltools::tags
  markup<-as.character(t$figure(class="case-video",
    t$div(class="video-preview",t$button(type="button",`data-video-id`=id,`data-video-title`=title,`aria-label`=paste("Play",title),
      t$img(src=paste0("https://i.ytimg.com/vi/",id,"/hqdefault.jpg"),width=480,height=360,alt="",loading="lazy",decoding="async"),t$span(class="video-play","Play video"))),
    t$figcaption(title),t$a("Watch on YouTube ↗",href=paste0("https://www.youtube.com/watch?v=",id),`aria-label`=paste("Watch",title,"on YouTube"),class="media-watch action-link")))
  # Inline R output is parsed as Markdown: indentation inside raw HTML would
  # otherwise turn the button into a printed code block.
  gsub("\n[[:blank:]]*","",markup)
}

# Workshop projects have a life beyond any one delivery. The presentation
# bibliography continues to own the dated history below this collection.
site_workshops <- function(root=academic_root()) {
  records<-cv_read_yaml("data/workshops.yml",root)$records
  ids<-vapply(records,function(r)r$id,"")
  if(anyDuplicated(ids))stop("Workshop project IDs must be unique.",call.=FALSE)
  t<-htmltools::tags
  cards<-lapply(records,function(r) {
    if(!r$status %in% c("available","coming-soon"))stop("Unknown workshop project status: ",r$status,call.=FALSE)
    available<-r$status=="available"
    if(available&&(cv_empty(r$website_url)||!grepl("^https://",r$website_url)))stop("Available workshops need a public website.",call.=FALSE)
    image<-if(!cv_empty(r$image)&&file.exists(public_path(sub("^/","",r$image),root,must_exist=FALSE)))t$img(src=r$image,alt=paste(r$title,"software sticker"),width=160,height=160,decoding="async")
    t$article(class=paste("workshop-project",if(available)"workshop-project--available"else "workshop-project--soon"),
      t$div(class="workshop-identity",image %or% t$span(class="workshop-topic-mark",`aria-hidden`="true",r$mark %or% substr(r$title,1,1))),
      t$div(class="workshop-project-copy",t$p(class="workshop-state",if(available)"Materials available"else "In development"),
        t$h3(if(available)t$a(r$title,href=r$website_url)else if(identical(r$id,"scorcher"))"Deep Learning in R with scorcher" else r$title),t$div(class="workshop-description",if(!cv_empty(r$description))t$p(r$description)),
        if(available)t$div(class="workshop-actions",t$a("Workshop site ↗",href=r$website_url,class="editorial-link action-link"),
          if(!cv_empty(r$repository_url))t$a("Source repository ↗",href=r$repository_url,class="action-link"))))
  })
  htmltools::browsable(t$div(class="workshop-projects",cards))
}

# One HTML bibliography renderer; canonical BibTeX and Pandoc's APA references
# remain authoritative. This layer decodes LaTeX text, never recases titles.
site_bibliography <- function(collection,search=FALSE,root=academic_root()) {
  stopifnot(collection %in% c("publications","conference","editorials"))
  require_academic_packages()
  t<-htmltools::tags;tl<-htmltools::tagList
  profile<-cv_read_yaml("data/profile.yml",root)$profile
  bib<-RefManageR::ReadBib(public_path(paste0("data/",collection,".bib"),root),check=FALSE)
  keys<-names(bib)
  keys<-keys[vapply(keys,function(k)site_publication_visible(bib[k]),TRUE)]
  # The publications page is an article index; other scholarly records remain
  # in the canonical bibliography for their respective uses.
  if(collection=="publications")keys<-keys[vapply(keys,function(k)
    as.character(bib[k]$bibliography_category %or% "") %in% c("original-research","other-peer-reviewed"),TRUE)]
  scalar<-function(x)if(is.null(x)||!length(x)||is.na(as.character(x)[1]))""else as.character(x)[1]
  plain<-function(x)bib_text_to_plain(scalar(x))
  url<-function(x) {
    x<-trimws(scalar(x));if(!nzchar(x)||tolower(x)=="na")return("")
    x<-sub("^doi:[[:space:]]*","",x,ignore.case=TRUE)
    if(grepl("^10[.]",x))return(paste0("https://doi.org/",x))
    if(grepl("^arxiv:",x,ignore.case=TRUE))return(paste0("https://arxiv.org/abs/",sub("^arxiv:[[:space:]]*","",x,ignore.case=TRUE)))
    if(!grepl("^https?://",x)&&grepl("^(www[.]|[A-Za-z0-9.-]+[.][A-Za-z]{2,})(/|$)",x))x<-paste0("https://",x)
    if(grepl("^https?://",x))x else ""
  }
  serialize<-function(entry) {
    e<-unclass(entry)[[1]];type<-attr(e,"bibtype");key<-attr(e,"key")
    internal<-c("approved_public","visibility","approval_source","source","sourcekey","source_section","metadata_review","cv","public_display","publication_type","bibliography_category","previous_year","previous_volume","previous_number","previous_pages","note","Note")
    e[intersect(names(e),internal)]<-NULL
    if(identical(scalar(e$status),"submitted"))e$note<-"Submitted manuscript; not accepted for publication"
    attributes(e)<-list(names=names(e),bibtype="Misc",key=key)
    lines<-as.character(utils::toBibtex(structure(list(e),class="bibentry")))
    lines[1]<-paste0("@",type,"{",key,",")
    paste(lines,collapse="\n")
  }
  rows<-lapply(keys,function(key) {
    e<-bib[key];year<-substr(scalar(e$year %or% e$date),1,4)
    authors<-paste(vapply(seq_along(e$author),function(i)plain(paste(e$author[i]$family,collapse=" ")),""),collapse=", ")
    status<-switch(scalar(e$status),submitted="Submitted manuscript; not accepted",`in-preparation`="In preparation",preprint="Preprint","")
    venue<-plain(e$journal %or% e$booktitle %or% e$publisher)
    category<-scalar(e$bibliography_category)
    type_label<-switch(category,`published-abstract`="Published abstract",`educational-materials`="Educational material",`unclassified`="Other scholarly record","")
    list(key=key,title=plain(e$title),authors=authors,authors_html=site_author_html(e$author,profile,primary=cv_true(e$primary)),year=year,venue=paste(Filter(nzchar,c(venue,status)),collapse=" · "),type_label=type_label,
      abstract=plain(e$abstract %or% e$annotation),bibtex=serialize(e),primary=cv_true(e$primary),
      title_url=url(if(nzchar(scalar(e$doi)))paste0("https://doi.org/",scalar(e$doi))else e$url %or% e$preprint %or% e$materials),
      fulltext=url(e$preprint),materials=url(e$materials))
  })
  chronological<-order(vapply(rows,function(r)r$year,""),seq_along(rows))
  for(i in seq_along(chronological))rows[[chronological[i]]]$number<-i
  rows<-rows[rev(chronological)]
  years<-unique(vapply(rows,function(r)r$year,""))
  card<-function(r) {
    panel<-paste0("panel-",r$key)
    action<-function(label,mode)t$button(label,type="button",`data-action`=mode,`aria-expanded`="false",`aria-controls`=panel)
    link<-function(label,u)if(nzchar(u))t$a(label,href=u,target="_blank",rel="noopener")
    t$article(class="pub-card publication-entry",id=paste0("paper-",r$key),`data-key`=r$key,`data-publication-number`=if(search)r$number else r$year,
      `data-index-search`=paste(r$title,r$authors,r$venue,r$year),
      t$div(class="pub-copy",t$div(class="pub-title",if(nzchar(r$title_url))t$a(r$title,href=r$title_url,target="_blank",rel="noopener")else r$title),
        t$div(class="pub-meta",if(nzchar(r$type_label))t$span(class="publication-type",r$type_label),t$div(class="author-list",htmltools::HTML(r$authors_html)),tl(if(nzchar(r$venue))t$em(r$venue),paste0(" · ",r$year)))),
      t$div(class="pub-actions",
        if(collection=="editorials")link("Read the article ↗",r$title_url),if(nzchar(r$abstract)&&r$abstract!="NA")action("Abstract","abstract"),action("Citation","citation"),action("BibTeX","bib"),link("Full text",r$fulltext),link("Materials",r$materials)),
      t$div(class="toggle-area",id=panel,role="region",`aria-label`=paste("Details for",r$title),`data-current`="",
        t$button(class="copy-btn",type="button","Copy"),t$span(class="copy-toast",role="status"),t$div(class="panel-label"),t$div(class="content")),
      t$div(hidden=NA,t$div(class="payload-abstract",r$abstract),t$div(class="payload-bibtex",r$bibtex)))
  }
  year_nav<-t$nav(class="year-index",`aria-label`="Browse by year",lapply(years,function(y)t$a(y,href=paste0("#y-",y),class="no-external")))
  controls<-if(search)t$div(class="index-controls",t$label(`for`="publication-search","Find a publication"),t$input(id="publication-search",type="search",`data-index-query`="",placeholder="Title, author, journal, or year"),t$p(class="index-count",role="status",`aria-live`="polite",paste(length(rows),"records")))
  groups<-lapply(seq_along(years),function(i) {
    y<-years[i];rr<-Filter(function(r)r$year==y,rows)
    t$details(class="year-group",open=if(i<=if(length(years)>3)2 else 3)NA else NULL,
      t$summary(class="pub-year-heading",id=paste0("y-",y),t$h2(class="year-title",y),t$span(class="year-rule",`aria-hidden`="true"),t$span(class="year-disclosure",`aria-hidden`="true")),
      t$div(class="year-publications",lapply(rr,card)))
  })
  result<-htmltools::browsable(t$div(class=if(search)"publication-years filterable-index"else "publication-years compact-archive",`data-index-item`=".publication-entry",`data-owner-name`=profile$name,
    if(search)t$div(class="archive-toolbar",controls,year_nav,if(length(years)>3)t$div(class="year-tools",t$button(type="button",class="expand-years","Expand all years"))),
    if(search)groups else lapply(rows,card),
    if(search)t$p(class="index-empty",hidden=NA,"No records match. Try another title, author, or year.")))
  attr(result,"public-citation-keys")<-keys
  result
}

# Citeproc receives only the same eligible keys as the visible index. Its hidden
# reference payload supports the APA controls without nocite: @* exposing drafts.
site_bibliography_page <- function(collection,search=FALSE,root=academic_root()) {
  markup<-site_bibliography(collection,search,root)
  keys<-attr(markup,"public-citation-keys")
  citations<-if(length(keys))paste0("\n\n::: {.citation-seed aria-hidden=\"true\"}\n[@",paste(keys,collapse="; @"),"]\n:::\n")else ""
  knitr::asis_output(paste0("\n```{=html}\n",as.character(markup),"\n```\n",citations))
}

site_build <- function(phase,root=academic_root()) {
  if(length(phase)!=1L||!phase %in% c("prepare","finalize"))
    stop("Choose the prepare or finalize site-build phase.",call.=FALSE)
  store<-cv_read_store(root)
  if(phase=="prepare") {
    cv_validate_store(store)
    invisible(cv_downloads(root))
    software_write_outputs(store)
    presentation_write_outputs(store)
  } else {
    software_finalize_feed(store)
    presentation_finalize_feeds(store)
  }
  invisible(TRUE)
}

software_slug <- function(record) {
  slug<-sub("^software-","",record$id)
  if(!grepl("^[a-z0-9][a-z0-9-]*$",slug))stop("Software IDs need a lowercase URL-safe slug: ",record$id,call.=FALSE)
  slug
}
software_topic_label <- function(value) {
  words<-strsplit(value,"-",fixed=TRUE)[[1]]
  paste(vapply(words,function(w)if(w=="ai")"AI"else if(w %in% c("with","of","and","for"))w else paste0(toupper(substr(w,1,1)),substring(w,2)),""),collapse=" ")
}
software_page_read <- function(path) {
  if(!file.exists(path))return(list(meta=list(),body=""))
  lines<-readLines(path,warn=FALSE,encoding="UTF-8")
  boundaries<-which(lines=="---")
  if(length(boundaries)<2||boundaries[1]!=1)stop("Software page requires YAML front matter: ",path,call.=FALSE)
  end<-boundaries[2]
  meta<-yaml::yaml.load(paste(lines[2:(end-1)],collapse="\n"),eval.expr=FALSE)
  list(meta=meta,body=if(end<length(lines))paste(lines[seq.int(end+1,length(lines))],collapse="\n")else "")
}
software_write_if_changed <- function(text,path) {
  text<-paste0(sub("\n*$","",text),"\n")
  existing<-if(file.exists(path))paste0(paste(readLines(path,warn=FALSE,encoding="UTF-8"),collapse="\n"),"\n")else ""
  if(!identical(text,existing)) {
    dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
    writeLines(sub("\n$","",text),path,useBytes=TRUE)
  }
}
software_page_text <- function(record,store,existing=list(meta=list(),body="")) {
  slug<-software_slug(record)
  resources<-cv_software_resources(record,store)
  # CV resource selection is broader than the website's publication policy.
  paper<-cv_software_publication(record,store)
  if(!is.null(paper) && !site_publication_visible(paper))
    resources<-Filter(function(link)link$key!="related_publication_url",resources)
  generated<-c("title","description","date","date-format","categories","github","cran","paper","software-id","software-date","version","repository_url","documentation_url","registry_url","software_doi_url","related_publication_url","registry-label","repository-label")
  meta<-existing$meta[setdiff(names(existing$meta),generated)]
  meta$title<-record$title
  meta$description<-trimws(gsub("[[:space:]]+"," ",record$description))
  meta$"software-id"<-record$id
  meta$"body-classes"<-"software-detail-page"
  meta$"parent-title"<-"Software"
  meta$"parent-url"<-"/content/software.html"
  meta$"breadcrumb-label"<-record$title
  meta$version<-record$version
  meta$"software-date"<-site_date_label(record$release_date %or% record$citation_year)
  # A year-only citation is never promoted to a made-up publication day.
  if(!cv_empty(record$release_date)&&nchar(record$release_date)==10)meta$date<-record$release_date
  meta$categories<-vapply(unlist(record$topics,use.names=FALSE),software_topic_label,"")
  if(is.null(meta$aliases))meta$aliases<-paste0("/pages/software/",slug,".html")
  meta$aliases<-as.list(meta$aliases)
  image<-paste0("/content/images/software/",slug,".png")
  if(is.null(meta$image)&&file.exists(file.path(store$root,substring(image,2))))meta$image<-image
  for(link in resources) {
    meta[[link$key]]<-link$url
    if(link$key=="registry_url")meta$"registry-label"<-link$label
    if(link$key=="repository_url")meta$"repository-label"<-link$label
  }
  order<-c("title","aliases","image","description","software-id","version","software-date","date","categories","repository_url","repository-label","documentation_url","registry_url","registry-label","software_doi_url","related_publication_url")
  meta<-meta[c(intersect(order,names(meta)),setdiff(names(meta),order))]
  body<-existing$body
  body<-gsub("(?s)<!-- software-metadata:start -->.*?<!-- software-metadata:end -->","",body,perl=TRUE)
  body<-gsub("(?s)<!-- software-header:start -->.*?<!-- software-header:end -->","",body,perl=TRUE)
  body<-sub("(?s)\\n::: \\{[.]software-links\\}\\n.*?\\n:::[[:space:]]*$","",body,perl=TRUE)
  body<-trimws(body)
  body<-sub("^### Overview","## About the project",body)
  if(!nzchar(body))body<-"## About the project"
  h<-htmltools::htmlEscape
  topics<-vapply(unlist(record$topics,use.names=FALSE),software_topic_label,"")
  date_line<-paste(Filter(nzchar,c(if(!cv_empty(record$version))paste0("v",record$version),if(!cv_empty(record$release_date))paste("Released",site_date_label(record$release_date))else if(!cv_empty(record$citation_year))paste("Citation year",record$citation_year))),collapse=" · ")
  if(!cv_empty(record$status)&&record$status!="public")date_line<-paste(date_line,cv_label(record$status),sep=" · ")
  artwork<-if(!cv_empty(meta$image)&&file.exists(public_path(sub("^/","",meta$image),store$root,must_exist=FALSE)))paste0('<figure class="project-artwork"><a href="',h(meta$image,attribute=TRUE),'" target="_blank" aria-label="Enlarge ',h(record$title,attribute=TRUE),' project image"><img src="',h(meta$image,attribute=TRUE),'" alt="',h(paste(record$title,"project image"),attribute=TRUE),'" width="320" height="240" decoding="async"/></a><figcaption><a href="',h(meta$image,attribute=TRUE),'" target="_blank">Enlarge image ↗</a></figcaption></figure>')
  header<-c("<!-- software-header:start -->","", "::::: {.project-masthead}",":::: {.project-summary}",meta$description,"",paste0('<p class="project-release">',h(date_line),'</p>'),"",
    "::: {.project-resources}",vapply(resources,function(link)paste0("- [",link$label," ↗](<",link$url,">)"),""),":::","",
    if(length(topics))paste0('<p class="project-topic-preview">',h(paste(head(topics,3),collapse=" · ")),"</p>"),
    if(length(topics)>3)paste0('<details class="project-topics"><summary>All ',length(topics),' research topics</summary><p>',h(paste(topics,collapse=" · ")),"</p></details>"),"::::",artwork,":::::","", "<!-- software-header:end -->")
  credits<-cv_software_authors(record,FALSE)
  labels<-store$schema$collections$software$author_role_labels
  people<-vapply(credits,function(a)paste0('<li><span>',site_author_html(a$name,store$person$profile),'</span><span>',h(paste(unlist(labels[unlist(a$roles)]),collapse=" · ")),"</span></li>"),"")
  block<-c("<!-- software-metadata:start -->","",paste0('<details class="project-credits"><summary>Authors and contributors (',length(credits),')</summary><ul>',paste(people,collapse=""),'</ul></details>'),"", "[All software →](/content/software.qmd){.return-link .no-external}","", "<!-- software-metadata:end -->")
  paste(c("---","# Generated metadata: edit data/software.yml; overview prose below stays editable.",yaml::as.yaml(meta,indent=2,line.sep="\n"),"---","",header,"",body,"",block),collapse="\n")
}
software_activity_records <- function(store) {
  records<-read_academic_yaml("data/activity.yml",store$root)
  lapply(records,function(activity) {
    if(cv_empty(activity$software_id))return(activity)
    matches<-Filter(function(r)identical(r$id,activity$software_id),store$records$software)
    if(length(matches)!=1)stop("Activity software_id must refer to one public software record.",call.=FALSE)
    record<-matches[[1]]
    activity$title<-record$title
    activity$description<-trimws(gsub("[[:space:]]+"," ",record$description))
    activity$path<-paste0("/content/software/",software_slug(record),".html")
    activity$"activity-type"<-"Software"
    activity$software_id<-NULL
    activity
  })
}

# Build recent-activity candidates from the academic records. Filled date
# components are sorting keys only; date-label always preserves source precision.
site_activity_records <- function(store,today=Sys.Date()) {
  rows<-list()
  add<-function(id,date,title,description,path,type,action=NULL,action_url=NULL) {
    date<-as.character(date %or% "")
    if(!valid_academic_date(date))return(invisible(NULL))
    key<-cv_date_bound(date)
    if(key>as.character(today))return(invisible(NULL))
    label<-site_date_label(date)
    if(cv_empty(path))path<-"/content/cv/SSalerno_CV_Standardized.pdf"
    rows[[id]]<<-list(path=path,title=bib_text_to_plain(title),description=bib_text_to_plain(description %or% ""),date=key,"date-label"=label,"activity-type"=type,"action-label"=action %or% paste(type,"details"),"action-url"=action_url %or% path)
  }
  for(r in store$records$presentations) {
    if(cv_true(r$draft)||r$status %or% "" %in% c("private","draft","unpublished"))next
    path<-paste0("/",sub("[.]qmd$",".html",presentation_page_path(r)))
    type<-switch(r$presentation_type,poster="Poster",workshop="Workshop","Talk")
    material<-r[["materials_url"]] %or% r[["materials"]] %or% ""
    action<-if(!nzchar(material))paste(type,"details")else if(grepl("youtube[.]com|youtu[.]be|vimeo[.]com",material))"Watch recording"else switch(type,Poster="View poster",Workshop="Workshop materials","View slides")
    add(r$id,r$date,r$title,r$venue %or% r$booktitle,path,type,action,if(nzchar(material))material else path)
  }
  for(r in store$records$publications) {
    status<-r$status %or% ""
    public_preprint<-status=="preprint"&&!cv_empty(r$preprint)
    if(!site_publication_visible(r))next
    add(r$id,r$publication_date %or% r$date %or% r$year,r$title,r$journal %or% r$booktitle,cv_publication_url(r),if(public_preprint)"Preprint"else "Paper",if(public_preprint)"Read preprint"else "Read paper")
  }
  for(r in store$records$software)if(!cv_empty(r$release_date))
    add(r$id,r$release_date,r$title,r$description,paste0("/content/software/",software_slug(r),".html"),"Software","Software details")
  organization<-function(id) {
    found<-Filter(function(r)identical(r$id,id),store$records$organizations)
    if(length(found)==1L)found[[1]]$name else id %or% ""
  }
  for(r in store$records$appointments) {
    if(cv_true(r$draft)||r$status %or% "" %in% c("private","draft","unpublished"))next
    add(r$id,r$start_date,r$title,paste(Filter(nzchar,c(r$school %or% "",organization(r$institution))),collapse=" · "),r$url %or% "/content/cv/SSalerno_CV_Standardized.pdf","Appointment","View CV")
  }
  for(r in store$records$honors) {
    if(cv_true(r$draft)||r$status %or% "" %in% c("private","draft","unpublished"))next
    add(r$id,r$award_date,r$title,organization(r$organization),r$url %or% "/content/cv/SSalerno_CV_Standardized.pdf","Award",if(cv_empty(r$url))"View CV"else "Award details")
  }
  for(a in software_activity_records(store)) {
    if(cv_false(a$public)||cv_true(a$draft)||cv_false(a$published)||a$status %or% "" %in% c("private","draft","unpublished"))next
    id<-paste(a$path,as.character(a$date),sep="|")
    add(id,a$date,a$title,a$description,a$path,a[["activity-type"]],a[["action-label"]],a[["action-url"]])
  }
  rows<-unname(rows)
  # A dated announcement can coincide with a release; show an identical event once.
  signature<-vapply(rows,function(r)paste(r$path,r$date,r$title,r$description,r[["activity-type"]],sep="|"),"")
  rows<-rows[!duplicated(signature)]
  rows[order(vapply(rows,function(r)r$date,""),decreasing=TRUE)]
}
software_write_outputs <- function(store=cv_read_store()) {
  directory<-public_path("content/software",store$root,must_exist=FALSE)
  ids<-vapply(store$records$software,function(r)r$id,"")
  if(dir.exists(directory))for(path in list.files(directory,pattern="[.]qmd$",full.names=TRUE)) {
    id<-software_page_read(path)$meta$"software-id"
    if(!is.null(id)&&!id %in% ids)stop("Remove or relocate the obsolete generated software page before rendering: ",basename(path),call.=FALSE)
  }
  for(record in store$records$software) {
    path<-public_path(paste0("content/software/",software_slug(record),".qmd"),store$root,must_exist=FALSE)
    software_write_if_changed(software_page_text(record,store,software_page_read(path)),path)
  }
  activity<-public_path("content/activity/listing.yml",store$root,must_exist=FALSE)
  software_write_if_changed(yaml::as.yaml(head(site_activity_records(store),5)),activity)
  invisible(TRUE)
}
software_finalize_feed <- function(store=cv_read_store()) {
  config<-read_academic_yaml("_quarto.yml",store$root)
  output<-config$project$"output-dir" %or% "_site"
  path<-public_path(paste0(output,"/content/software.xml"),store$root,must_exist=FALSE)
  if(!file.exists(path))return(invisible(FALSE))
  if(!requireNamespace("xml2",quietly=TRUE))stop("RSS finalization requires xml2, already used by the site's R toolchain.",call.=FALSE)
  feed<-xml2::read_xml(path)
  for(item in xml2::xml_find_all(feed,".//item")) {
    link<-xml2::xml_text(xml2::xml_find_first(item,"./link"))
    slug<-sub("^.*/([^/]+)[.]html$","\\1",link)
    records<-Filter(function(r)software_slug(r)==slug,store$records$software)
    if(length(records)!=1)next
    record<-records[[1]]
    if(cv_empty(record$release_date)||nchar(record$release_date)<10) {
      xml2::xml_remove(xml2::xml_find_all(item,"./pubDate"))
      xml2::xml_remove(xml2::xml_find_all(item,"./dc:date",xml2::xml_ns(feed)))
      year<-record$release_date %or% record$citation_year
      if(!cv_empty(year))xml2::xml_add_child(item,"dc:date",as.character(year))
    }
  }
  xml2::write_xml(feed,path)
  invisible(TRUE)
}

presentation_page_text <- function(record,store,path,existing=list(meta=list(),body="")) {
  meta<-existing$meta
  meta$"presentation-id"<-record$id
  meta$"body-classes"<-"presentation-page"
  parent<-switch(record$presentation_type,poster="Posters",workshop="Workshops","Talks")
  meta$"parent-title"<-parent
  meta$"parent-url"<-paste0("/content/presentations/",tolower(parent),".html")
  meta$"breadcrumb-label"<-"Presentation"
  meta$"date-title"<-NULL
  meta$language<-modifyList(meta$language %or% list(),list("title-block-published"="Presented"))
  meta$"date-format"<-"long"
  meta$title<-bib_text_to_plain(record$title)
  meta$subtitle<-NULL
  meta$author<-as.list(vapply(seq_along(record$author),function(i)
    bib_text_to_plain(format(record$author[i],include=c("given","family"))),""))
  meta$"author-html"<-site_author_html(record$author,store$person$profile)
  meta$description<-bib_text_to_plain(record$venue %or% record$booktitle %or% "")
  known_date<-as.character(record$date %or% record$year)
  old_date<-as.character(meta[["date"]] %or% "")
  # Retain exact website dates already known within the bibliography's month/year.
  meta$date<-if(nchar(known_date)==10)known_date else if(nchar(old_date)==10&&startsWith(old_date,known_date))old_date else NULL
  meta$"presentation-sort"<-meta[["date"]] %or% known_date
  meta$"presentation-year"<-as.integer(substr(known_date,1,4))
  meta$"presentation-date"<-site_date_label(meta[["date"]] %or% known_date)
  if(cv_empty(meta$categories))meta$categories<-cv_label(record$presentation_type)
  meta$categories<-as.list(meta$categories)
  if(!is.null(meta$aliases))meta$aliases<-as.list(meta$aliases)
  meta$editor<-"source"
  body<-gsub("(?s)<!-- presentation-materials:start -->.*?<!-- presentation-materials:end -->","",existing$body,perl=TRUE)
  materials_status<-record$materials_status %or% ""
  materials<-record[["materials_url"]] %or% record[["materials"]] %or% record[["file"]] %or% ""
  if(!nzchar(materials)&&materials_status!="not-public") {
    pdfs<-list.files(dirname(public_path(path,store$root,must_exist=FALSE)),pattern="[.]pdf$",full.names=FALSE)
    if(length(pdfs)==1L)materials<-paste0("/",dirname(path),"/",pdfs)
  }
  if(nzchar(materials)&&!grepl("^(https?://|/)",materials))materials<-paste0("/",materials)
  if(grepl("^https?://salernos[.]github[.]io/content/presentations/",materials))
    materials<-sub("^https?://[^/]+","",materials)
  meta$"materials-link"<-if(materials_status=="not-public")NULL else if(nzchar(materials))materials else NULL
  meta$"materials-label"<-if(materials_status=="not-public"||!nzchar(materials))"Details"else if(grepl("youtube[.]com|youtu[.]be|vimeo[.]com",materials))"Recording"else if(record$presentation_type=="workshop")"Workshop materials"else if(record$presentation_type=="poster")if(grepl("[.]pdf($|[?#])",materials))"Poster · PDF"else "Poster" else if(grepl("[.]pdf($|[?#])",materials))"Slides · PDF"else "Web slides"
  html_escape<-function(x){for(pair in list(c("&","&amp;"),c('"',"&quot;"),c("<","&lt;"),c(">","&gt;")))x<-gsub(pair[1],pair[2],x,fixed=TRUE);x}
  block<-c("<!-- presentation-materials:start -->","")
  if(is.null(meta[["date"]]))block<-c(block,paste0("<p class=\"pub-meta presentation-date\">",html_escape(meta$"presentation-date"),"</p>"),"")
  if(materials_status=="not-public") {
    block<-c(block,'<p class="pub-meta presentation-materials-note">Materials for this presentation are not publicly available.</p>',"")
  } else if(nzchar(materials)) {
    label<-switch(record$presentation_type,poster="View poster",workshop="Workshop materials","View slides")
    if(grepl("^https?://(www[.])?(youtube[.]com|youtu[.]be|vimeo[.]com)(/|$)",materials,ignore.case=TRUE))label<-"Watch recording"
    block<-c(block,paste0("[",label," ↗](<",materials,">){.action-link target=\"_blank\"}"),"")
    if(grepl("[.]pdf($|[?#])",materials,ignore.case=TRUE))block<-c(block,paste0('<details class="presentation-preview"><summary>Preview ',if(record$presentation_type=="poster")"poster"else "slides",' · PDF</summary><iframe title="',html_escape(meta$title),'" data-pdf-src="',html_escape(materials),'" loading="lazy"></iframe><p>For the full-size document, use the direct PDF link above.</p></details>'),"")
  } else {
    note<-if(materials_status=="pending")"Presentation materials will be added when available."else "No presentation materials are posted here."
    block<-c(block,paste0('<p class="pub-meta presentation-materials-note">',note,'</p>'),"")
  }
  if(materials_status!="not-public"&&!cv_empty(record$repository_url))block<-c(block,paste0("[GitHub repository ↗](<",record$repository_url,">){.action-link target=\"_blank\"}"),"")
  block<-c(block,paste0("[All ",tolower(parent)," →](",meta$"parent-url","){.return-link .no-external}"),"")
  block<-c(block,"<!-- presentation-materials:end -->")
  paste(c("---","# Metadata and materials links come from data/presentations.bib.",yaml::as.yaml(meta,indent=2,line.sep="\n"),"---","",trimws(body),"",block),collapse="\n")
}

presentation_write_outputs <- function(store=cv_read_store()) {
  records<-store$records$presentations
  # The site renders every generated presentation page and indexes it in search.
  # Refuse restricted records rather than relying on an activity-feed filter.
  restricted<-vapply(records,function(r)cv_true(r$draft) || cv_false(r$public) || cv_false(r$published) ||
    tolower(as.character(r$status %or% "")) %in% c("private","draft","unpublished","submitted","in-preparation","under-review"),TRUE)
  if(any(restricted))stop("Restricted presentation records cannot be rendered from the public catalog; keep them in private/.",call.=FALSE)
  paths<-list.files(public_path("content/presentations",store$root,must_exist=FALSE),pattern="^index[.]qmd$",recursive=TRUE,full.names=TRUE)
  registered<-list()
  existing_pages<-list()
  ids<-vapply(records,function(r)r$id,"")
  for(path in paths) {
    existing<-software_page_read(path)
    id<-existing$meta$"presentation-id"
    if(cv_empty(id))stop("Presentation page needs a presentation-id: ",basename(dirname(path)),call.=FALSE)
    if(!id %in% ids)stop("Presentation page has no bibliography entry: ",id,call.=FALSE)
    if(!is.null(registered[[id]]))stop("Duplicate presentation-id: ",id,call.=FALSE)
    registered[[id]]<-substring(path,nchar(store$root)+2L)
    existing_pages[[id]]<-existing
  }
  targets<-vapply(records,function(r)if(nchar(as.character(r$date %or% ""))==10)presentation_page_path(r)else registered[[r$id]] %or% presentation_page_path(r),"")
  if(anyDuplicated(targets))stop("Presentation records resolve to the same website page.",call.=FALSE)
  for(i in seq_along(records)) {
    path<-public_path(targets[i],store$root,must_exist=FALSE)
    previous<-registered[[records[[i]]$id]] %or% targets[i]
    original<-public_path(previous,store$root,must_exist=FALSE)
    existing<-existing_pages[[records[[i]]$id]] %or% list(meta=list(),body="")
    if(previous!=targets[i]&&dir.exists(dirname(original))) {
      if(dir.exists(dirname(path)))stop("Refusing to overwrite presentation folder: ",targets[i],call.=FALSE)
      dir.create(dirname(dirname(path)),recursive=TRUE,showWarnings=FALSE)
      if(!file.rename(dirname(original),dirname(path)))stop("Could not rename presentation folder: ",previous,call.=FALSE)
      existing$meta$aliases<-as.list(unique(c(unlist(existing$meta$aliases),paste0("/",sub("[.]qmd$",".html",previous)))))
    }
    aliases<-setdiff(unlist(existing$meta$aliases),paste0("/",sub("[.]qmd$",".html",targets[i])))
    existing$meta$aliases<-if(length(aliases))as.list(aliases)else NULL
    software_write_if_changed(presentation_page_text(records[[i]],store,targets[i],existing),path)
  }
  invisible(TRUE)
}

presentation_finalize_feeds <- function(store=cv_read_store()) {
  output<-read_academic_yaml("_quarto.yml",store$root)$project$"output-dir" %or% "_site"
  for(section in c("talks","posters","workshops")) {
    path<-public_path(paste0(output,"/content/presentations/",section,".xml"),store$root,must_exist=FALSE)
    if(!file.exists(path))next
    feed<-xml2::read_xml(path)
    items<-xml2::xml_find_all(feed,".//item")
    keys<-character(length(items))
    listing<-public_path(paste0("content/presentations/",section,".qmd"),store$root,must_exist=FALSE)
    external<-if(file.exists(listing))Filter(function(x)is.list(x)&&grepl("^https?://",x$path %or% ""),software_page_read(listing)$meta$listing$contents %or% list())else list()
    for(i in seq_along(items)) {
      item<-items[[i]]
      title<-xml2::xml_text(xml2::xml_find_first(item,"./title"))
      matches<-Filter(function(x)identical(x$title,title),external)
      if(length(matches)==1L) {
        for(field in c("link","guid"))xml2::xml_set_text(xml2::xml_find_first(item,paste0("./",field)),matches[[1]]$path)
        keys[i]<-as.character(matches[[1]]$date)
        next
      }
      link<-xml2::xml_text(xml2::xml_find_first(item,"./link"))
      relative<-sub("^https?://[^/]+/","",sub("[?#].*$","",link))
      if(grepl("^content/presentations/(talks|posters|workshops)/[^/]+/$",relative))relative<-paste0(relative,"index.html")
      if(!grepl("^content/presentations/.+/index[.]html$",relative))next
      page<-public_path(sub("[.]html$",".qmd",relative),store$root,must_exist=FALSE)
      if(!file.exists(page))next
      meta<-software_page_read(page)$meta
      keys[i]<-as.character(meta$"presentation-sort")
      if(!is.null(meta[["date"]])&&nchar(as.character(meta[["date"]]))==10)next
      xml2::xml_remove(xml2::xml_find_all(item,"./pubDate"))
      xml2::xml_remove(xml2::xml_find_all(item,"./dc:date",xml2::xml_ns(feed)))
      xml2::xml_add_child(item,"dc:date",as.character(meta$"presentation-sort"))
    }
    # Quarto's RSS date sorting cannot represent month-only records accurately.
    # Put items back into the same known-precision order used by the web listing.
    for(i in seq_along(items))if(!nzchar(keys[i])) {
      raw<-xml2::xml_text(xml2::xml_find_first(items[[i]],"./pubDate"))
      date<-as.Date(strptime(raw,"%a, %d %b %Y %H:%M:%S",tz="UTC"))
      if(!is.na(date))keys[i]<-as.character(date)
    }
    channel<-xml2::xml_find_first(feed,"./channel")
    xml2::xml_remove(items)
    for(i in order(keys,decreasing=TRUE))xml2::xml_add_child(channel,items[[i]])
    xml2::write_xml(feed,path)
  }
  invisible(TRUE)
}
