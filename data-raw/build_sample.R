# Builds inst/extdata/sample/: all records of 30 first-stage units (15 rural,
# 15 urban, from 15 states) of the NHTS data, for examples and tests.
#
# Usage: Rscript data-raw/build_sample.R <folder with the NHTS80*.TXT files>

args <- commandArgs(trailingOnly = TRUE)
src <- args[[1]]
files <- list.files(src, pattern = "^NHTS80.*\\.TXT$", full.names = TRUE)
stopifnot(length(files) == 7)

hh <- sub("\r$", "", readLines(file.path(src, "NHTS80HH.TXT")))
fsu <- data.frame(fsu = substr(hh, 29, 33), sector = substr(hh, 17, 17), state = substr(hh, 18, 19))
fsu <- unique(fsu)
set.seed(80)
states <- sample(unique(fsu$state), 15)
pick <- do.call(rbind, lapply(states, function(s) {
  do.call(rbind, lapply(c("1", "2"), function(sec) {
    x <- fsu[fsu$state == s & fsu$sector == sec, ]
    if (nrow(x)) x[sample(nrow(x), 1), ] else NULL
  }))
}))
pick <- pick[order(pick$sector), ]
pick <- rbind(utils::head(pick[pick$sector == "1", ], 15), utils::head(pick[pick$sector == "2", ], 15))

out <- "inst/extdata/sample"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
for (f in files) {
  x <- sub("\r$", "", readLines(f))
  # FSU serial number: bytes 29-33 in NHTS80HH and NHTS80PER, 28-32 in the blocks.
  start <- if (grepl("HH|PER", basename(f))) 29 else 28
  keep <- substr(x, start, start + 4) %in% pick$fsu
  writeLines(x[keep], file.path(out, basename(f)))
  message(basename(f), ": ", sum(keep), " records")
}
