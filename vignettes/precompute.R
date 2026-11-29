# Precompute the pkgdown articles (vignettes/articles/) that need the NHTS unit-level data, which is not
# distributed with the package. Run from the package root:
#   NHTS_PATH=/path/to/Data_NHTS_2025_2026.zip Rscript vignettes/precompute.R [name ...]
# With no names, every vignettes/articles/*.Rmd.orig is knitted.
#
# The vignettes run on the package source (pkgload::load_all), not on an
# installed copy, so you do not need to install the package first. Each knitted
# .Rmd gets the md5 of its .Rmd.orig after the YAML header; the test
# test-vignettes.R fails when a .Rmd.orig changes and is not knitted again.
stopifnot(nzchar(Sys.getenv("NHTS_PATH")))
pkgload::load_all(".", quiet = TRUE)
args <- commandArgs(trailingOnly = TRUE)
old <- setwd("vignettes/articles")
on.exit(setwd(old))
src <- if (length(args)) paste0(args, ".Rmd.orig") else list.files(pattern = "[.]Rmd[.]orig$")
for (f in src) {
  out <- sub("[.]orig$", "", f)
  knitr::knit(f, out)
  md <- readLines(out)
  yaml_end <- which(md == "---")[2]
  stamp <- sprintf("<!-- source md5: %s -->", unname(tools::md5sum(f)))
  writeLines(append(md, c("", stamp), after = yaml_end), out)
}
