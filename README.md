# Stephen Salerno academic website

This Quarto website and its CVs use the shared public academic records in `data/`.
Website pages and media live in `content/`; the CV project is in
`content/cv/source/`. The generated site is written to `docs/`. Many former
`/pages/` URLs are retained as redirects; the old CV page URL is no longer used.

## Structure

- `_quarto.yml` configures the website, navigation, resources and build hooks;
  `_brand.yml` defines the palette and typefaces.
- `theme.scss` defines the visual design and layout.
  `assets/` contains sidebar behavior, listing templates and supporting assets.
- `scripts/records.R` reads and validates the catalog; `scripts/site.R` builds
  public listings and generated page metadata. `scripts/build-site.R` runs the
  site preparation and finalization steps.
- `content/cv/source/` contains the Full and Standardized CV Quarto documents,
  shared helpers, styling and the Quarto Vitae extension. `content/cv/_build/`
  contains local review PDFs and reports; it is not published or tracked.
- `docs/` is generated website output; `.quarto/` contains local build cache files.

## Build and check

Run these commands from the repository root:

```sh
quarto preview
quarto render
Rscript scripts/validate-records.R --details
Rscript scripts/test-site.R
Rscript scripts/check-public-output.R docs
```

Rendering the website generates presentation and software metadata, the activity
listing and `docs/`. It does not replace the released CV. The site tests use a
temporary public catalog; the output check looks for excluded development and
private files, but does not decide whether every public record is appropriate to
release.

## Academic records

| Files in `data/` | Contents |
| --- | --- |
| `profile.yml`, `education.yml`, `training.yml`, `appointments.yml` | Identity, organizations, degrees, training and appointments |
| `honors.yml`, `service.yml`, `mentoring.yml` | Honors, service, journal review and mentoring |
| `grants.yml`, `teaching.yml`, `software.yml`, `projects.yml` | Funding, teaching, software and projects |
| `publications.bib`, `conference.bib`, `editorials.bib` | Publications and other scholarly records |
| `presentations.bib`, `workshops.yml` | Individual presentations and reusable workshop projects |
| `activity.yml` | Explicit dated public announcements |
| `cv-schema.yml`, `cv-releases.yml`, `apa.csl` | Record schema, generated release checksums and website citation style |

Use stable IDs, preserve author order and source dates, and consult the commented
examples and `cv-schema.yml` for fields and allowed values. Quote dates and retain
their known precision; do not invent an exact day. Protect capitalization in
BibTeX titles with braces, and do not insert bold formatting into author names.

All records in `data/` are public by placement. Keep private research notes and
private bibliography records in `private/`. The `cv: false` flag excludes a
public record from CVs; it is not a privacy setting. Submitted, draft and private
records must not enter the public website or released CVs.

For grants, keep the official award dates, use USD amounts and record a separate
`participation_end_date` when participation ended before the award. Use
`status: past-support` for that case. For mentoring, use one record per trainee,
require confirmed `public_cv: true`, and keep roles and their statuses distinct.
Do not represent pending credit, submitted applications or planned study as
completed achievements.

Software records use an ordered `authors` list with CRAN role codes such as
`aut` (author), `cre` (maintainer) and `cph` (copyright holder). Keep verified
credits, repository and registry links in `software.yml`; longer project prose
belongs outside generated markers in `content/software/*.qmd`.

### Presentations and activity

Add or update presentations in `data/presentations.bib` with one presentation
type, the recorded date and venue, and a stable citation key. Set
`invited = {true}` when confirmed. `materials_url` links public slides, posters or recordings;
`repository_url` links supporting code. Use `materials_status = {not-public}`
when materials are not public, or `{pending}` for a confirmed forthcoming file.
Remove that status before adding public materials. Put a local presentation PDF
beside its page and name it after the containing `YYYY-MM-DD_Venue` folder.

New records receive pages during `quarto render`; generated metadata and marked
materials blocks refresh while other page prose remains editable. Existing aliases
preserve older URLs. Six presentation dates remain at month/year precision because
their exact days have not been confirmed: `afiaz2026thsnea`, `salerno2020ashe`,
`salerno2019ah`, `salerno2018asn`, `salerno2018ah` and `harvey2016asn`.

The homepage shows the three latest eligible public activities, combining canonical
records with `activity.yml`. Future-dated, draft and unpublished items are held
back. `content/activity/listing.yml` is generated; do not edit it directly.

## CVs and release

The CVs use Quarto Vitae's Bill Ryan template with TeX Gyre Termes and shared
academic records. Full uses full names and separate presentation categories;
Standardized uses initials, a combined presentation list and a Software subsection.
Both retain clickable resource links. Source is in `content/cv/source/`; review
PDFs and JSON reports are in `content/cv/_build/`.

```sh
quarto render content/cv/source                    # both review copies
quarto render content/cv/source/standardized.qmd # standardized only
quarto render content/cv/source/full.qmd         # full only
Rscript scripts/test-cv.R Standardized
```

The CV build requires Quarto, R packages `yaml`, `RefManageR`, `dplyr`, `purrr`,
`knitr` and `jsonlite`, XeLaTeX, BibLaTeX/Biber, `biblatex-vancouver`, and the
template's TeX dependencies and fonts. The PDF checks use macOS Swift/PDFKit.
`Rscript scripts/test-cv.R` checks both review copies after both are rendered.

The website currently links the approved standardized PDF at
`content/cv/SSalerno_CV_Standardized.pdf`. Rendering a review copy does not replace
it. After the owner reviews and explicitly approves a new standardized PDF, release
that reviewed copy and rebuild the website:

```sh
Rscript -e 'source("scripts/records.R"); cv_release(approved = TRUE, profile = "standardized")'
quarto render
```

The release records checksums in `data/cv-releases.yml`; do not edit those checksums
by hand. The checks guard against publishing a stale or unreviewed PDF. Rendering
or releasing locally does not commit, push or deploy the website.
