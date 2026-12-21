# Build the finished site into docs/, the folder GitHub Pages serves.
#
#   Rscript site/render.R
#
# Quarto deletes and recreates folders while it renders, and Dropbox often has them locked, which stops the render with
# "The process cannot access the file". So this builds a copy outside Dropbox and brings back only the result.
# While editing, use site/preview.ts, which doesn't touch docs/.
site <- if (file.exists("_quarto.yml")) "." else "site"
stopifnot("Run this from the project root or from site/" = file.exists(file.path(site, "_quarto.yml")))
site <- normalizePath(site, "/")
docs <- file.path(dirname(site), "docs")

build <- file.path(tempdir(), "site")
dir.create(build)
sources <- grep("^_site$|^site_libs$|_files$|[.]html$", list.files(site), value = TRUE, invert = TRUE)
stopifnot(file.copy(file.path(site, sources), build, recursive = TRUE, copy.date = TRUE))

# Your own .Rprofile may load packages that this project's renv library lacks, and prepare.R doesn't need it
no_profile <- tempfile()
invisible(file.create(no_profile))
Sys.setenv(SITE_DATA = file.path(dirname(site), "data"), R_PROFILE_USER = no_profile)
old <- setwd(build)
status <- system2("quarto", c("render", "."))
setwd(old)
if (status != 0) stop("Quarto did not finish, so docs/ is unchanged. See the messages above.")

from <- file.path(build, "_site")
files <- list.files(from, recursive = TRUE)
stopifnot("index.html" %in% files)
for (d in unique(dirname(file.path(docs, files)))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
stopifnot(file.copy(file.path(from, files), file.path(docs, files), overwrite = TRUE))

# Drop files left by earlier builds, and stop GitHub Pages from running Jekyll
unlink(file.path(docs, setdiff(list.files(docs, recursive = TRUE), files)))
invisible(file.create(file.path(docs, ".nojekyll")))
message("Copied ", length(files), " files to ", docs)
