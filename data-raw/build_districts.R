# Builds inst/extdata/nhts_districts.csv: the NSS 80th round district codes and
# names, from Appendix I (List of NSS regions) of the NHTS instructions manual,
# "NHTS_80th Round_V_I.pdf". lgd_name is the NSS name or a respelling from
# data-raw/lgd_aliases.csv, checked against the geo.bharatviz.org boundaries.
#
# Usage: Rscript data-raw/build_districts.R [NHTS_80th Round_V_I.pdf] [NHTS80HH.TXT]

args <- commandArgs(trailingOnly = TRUE)
pdf <- if (length(args) >= 1) args[[1]] else "data/nhts/NHTS_80th Round_V_I.pdf"
txt <- system2("pdftotext", c("-layout", shQuote(pdf), "-"), stdout = TRUE)
txt <- txt[seq(grep("APPENDIX - I$", txt)[1], grep("APPENDIX - II", txt)[1])]

# region code can print below an entry's first districts, so read whole entries
# an entry with no region code continues the previous one across a page break
entry <- cumsum(!nzchar(trimws(txt)))
region <- NA_character_
rows <- list()
for (e in unique(entry)) {
  lines <- txt[entry == e]
  r <- regmatches(lines, regexec("^\\s*(?:\\d+\\.)?\\s+(?:[A-Za-z&.() ]+?)?\\s*(\\d{3})\\s{2,}", lines, perl = TRUE))
  r <- unique(vapply(r[lengths(r) > 0], `[`, "", 2))
  r <- r[as.integer(r) >= 11]
  stopifnot("more than one region code in an entry" = length(r) <= 1)
  if (length(r)) region <- r
  for (i in seq_along(lines)) {
    d <- regmatches(lines[i], regexec(".*\\s(\\d+)\\.\\s+(.*?)\\s*\\((\\d{2})\\)\\s*$", lines[i], perl = TRUE))[[1]]
    if (!length(d)) next
    name <- trimws(d[3])
    if (!nzchar(name)) {
      # long names wrap onto the lines above and below
      name <- paste0(trimws(lines[i - 1]), trimws(lines[i + 1]))
    }
    rows[[length(rows) + 1]] <- data.frame(
      state_code = substr(region, 1, 2), nss_region = region, district = d[4], district_name = name
    )
  }
}
nss <- do.call(rbind, rows)
# A district split between two NSS regions is listed under both.
names_per_code <- tapply(nss$district_name, paste(nss$state_code, nss$district), function(x) length(unique(x)))
stopifnot("one name per (state, district) code" = all(names_per_code == 1))

if (length(args) >= 2) {
  x <- readLines(args[[2]])
  seen <- unique(data.frame(nss_region = substr(x, 18, 20), district = substr(x, 21, 22)))
  seen$state_code <- substr(seen$nss_region, 1, 2)
  ok <- paste(seen$state_code, seen$district) %in% paste(nss$state_code, nss$district)
  if (!all(ok)) {
    stop(
      "(state, district) codes in the data but not in Appendix I: ",
      paste(seen$state_code[!ok], seen$district[!ok], collapse = ", ")
    )
  }
  # codes are unique within a state, so a moved district is still named; report it
  moved <- !paste(seen$nss_region, seen$district) %in% paste(nss$nss_region, nss$district)
  if (any(moved)) {
    message(
      "In the data under another region than in Appendix I: ",
      paste(seen$nss_region[moved], seen$district[moved], collapse = ", ")
    )
  }
  message("All ", nrow(seen), " (region, district) codes in the data are in Appendix I.")
}

out <- unique(nss[c("state_code", "district", "district_name")])
alias <- utils::read.csv("data-raw/lgd_aliases.csv", colClasses = "character")
stopifnot(
  "alias source names must exist in Appendix I" =
    all(paste(alias$state_code, alias$district_name) %in% paste(out$state_code, out$district_name))
)
hit <- match(paste(out$state_code, out$district_name), paste(alias$state_code, alias$district_name))
out$lgd_name <- ifelse(is.na(hit), out$district_name, alias$lgd_name[hit])

geo <- sf::st_drop_geometry(sf::read_sf("https://geo.bharatviz.org/geojsons/districts/India_LGD_districts.geojson"))
codes <- utils::read.csv("inst/extdata/nhts_codes.csv")
codes <- codes[codes$var == "state", ]
bv <- utils::read.csv("data-raw/bharatviz_states.csv", colClasses = "character")
st <- codes$label[match(as.integer(out$state_code), codes$code)]
st <- ifelse(st %in% bv$nss, bv$bharatviz[match(st, bv$nss)], st)
norm <- function(x) gsub("[^a-z]", "", gsub("&", "and", tolower(x)))
found <- paste(st, norm(out$lgd_name)) %in% paste(geo$state_name, norm(geo$district_name))
stopifnot("every alias target must exist in the bharatviz boundaries" = all(found[!is.na(hit)]))
if (any(!found)) message("No boundary for: ", paste(st[!found], out$lgd_name[!found], sep = ": ", collapse = "; "))
out$lgd_name[!found] <- NA
out <- out[order(out$state_code, out$district), ]
write.csv(out, "inst/extdata/nhts_districts.csv", row.names = FALSE)
message(nrow(out), " districts; ", sum(!is.na(out$lgd_name)), " matched to bharatviz boundaries.")
