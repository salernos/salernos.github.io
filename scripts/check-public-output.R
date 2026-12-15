# Check a rendered site for source and development paths that must stay local.
args <- commandArgs(trailingOnly = TRUE)
output <- if (length(args)) args[[1]] else "docs"
if (!dir.exists(output)) stop("Rendered site directory not found: ", output)

files <- list.files(output, recursive = TRUE, all.files = TRUE,
                    include.dirs = FALSE, no.. = TRUE)
forbidden <- grepl(
  "(^|/)(private|data|scripts|screenshots|design-review|_build|docs)(/|$)|(^|/)content/cv/source(/|$)|[.]bib$",
  files, ignore.case = TRUE
)
if (any(forbidden)) {
  stop("Nonpublic or development paths found in rendered output:\n",
       paste(files[forbidden], collapse = "\n"), call. = FALSE)
}
cat("Public output path check passed:", output, "\n")
