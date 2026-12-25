## Post-render script (see _quarto.yml): writes the Netlify _redirects file, so
## that /<slug> goes to /posts/<date>_<slug>/. Runs on every render, so it does
## not depend on frozen output.
out <- Sys.getenv("QUARTO_PROJECT_OUTPUT_DIR", "_site")
posts <- list.dirs("posts", full.names = FALSE, recursive = FALSE)
posts <- posts[grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}_", posts)]

## a post's page is index.html, or is named for its only .qmd file
## (Quarto does not render files that start with "_")
target <- vapply(posts, function(p) {
  qmd <- list.files(file.path("posts", p), pattern = "^[^_].*\\.qmd$")
  if ("index.qmd" %in% qmd) return(paste0("/posts/", p, "/"))
  if (length(qmd) != 1) return(NA_character_)
  paste0("/posts/", p, "/", sub("\\.qmd$", ".html", qmd))
}, "")

slug <- sub("^[^_]*_", "", posts)
keep <- !is.na(target) & !duplicated(slug)
if (dir.exists(out)) {
  writeLines(paste0("/", slug[keep], " ", target[keep]),
             file.path(out, "_redirects"))
}
