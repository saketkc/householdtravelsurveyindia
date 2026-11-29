# Builds inst/extdata/nhts_layout.csv and inst/extdata/nhts_codes.csv from the
# official NSO files Data_Layout_NHTS_202526.xlsx and
# "CODEs for Blocks of Sch - NHTS25.xlsx".
#
# Readable names are keyed by NSO field name, so a reordered layout fails loudly.
# Positions are cumulative widths, checked against xlsx byte positions and README record lengths.
#
# Usage: Rscript data-raw/build_dictionary.R [dir containing the two xlsx files]

args <- commandArgs(trailingOnly = TRUE)
src <- if (length(args)) args[[1]] else "data/nhts"

files <- c(households = "NHTS80HH", persons = "NHTS80PER", school_commute = "NHTS80BL05",
           work_commute = "NHTS80BL06", work_trips = "NHTS80BL07",
           other_trips = "NHTS80BL08", overnight_trips = "NHTS80BL09")
record_length <- c(NHTS80HH = 146, NHTS80PER = 63, NHTS80BL05 = 84, NHTS80BL06 = 87,
                   NHTS80BL07 = 68, NHTS80BL08 = 76, NHTS80BL09 = 88)  # README_NHTS_202526

veh <- c("1" = "bicycle", "2" = "two_wheeler", "3" = "rickshaw", "4" = "auto",
         "5" = "car", "6" = "tractor", "7" = "boat", "8" = "other")
veh_com <- c("1" = "bicycle", "2" = "two_wheeler", "3" = "rickshaw", "4" = "auto",
             "5" = "car", "6" = "tractor", "7" = "bus", "8" = "heavy", "9" = "boat", "a" = "other")
hh_vehicles <- c(
  setNames(paste0("has_", veh), paste0("b04i5", names(veh), "w")),
  setNames(paste0("n_", veh), paste0("b04i5", names(veh), "n")),
  setNames(paste0("has_com_", veh_com), paste0("b04i6", names(veh_com), "w")),
  setNames(paste0("n_com_", veh_com), paste0("b04i6", names(veh_com), "n"))
)
commute <- function(b) setNames(
  c("leave_time", "minutes", "cost_rs", "mode", "mode_secondary", "return_leave_time",
    "return_minutes", "return_cost_rs", "return_mode", "return_mode_secondary"),
  sprintf("b%sc%02d", b, 2:11))

names_map <- c(
  sch = "schedule", syear = "survey_year", round = "round", sr = "sub_round",
  sec = "sector", nssr = "nss_region", dc = "district", strm = "stratum",
  sstrm = "sub_stratum", fsu = "fsu", ssu = "hh_no", psn = "person_no", mult = "multiplier",
  # households
  time_nhts = "canvass_minutes", svc = "survey_code", rsubs = "substitution_reason",
  inf_srl = "informant_no", resp = "response_code", hhsz = "hh_size", hhty = "hh_type",
  relg = "religion", socg = "social_group", hh_vehicles,
  b41i01 = "monthly_consumption_rs", b09i01 = "n_overnight_trips_28d",
  # persons
  b03c03 = "gender", b03c04 = "age", b03c05 = "marital_status", b03c06 = "education",
  b03c07 = "driving_licence", b03c08 = "activity_status", b03c09 = "distance_learning",
  b03c10 = "fixed_workplace", b03c11 = "season_pass", b03c12 = "pass_type",
  b03c13 = "work_from_home", b03c14 = "wfh_internet",
  # 5.1 and 6.1
  commute("51"), b51c12 = "travelled", b51c13 = "online_days",
  commute("61"), b61c12 = "work_hours", b61c13 = "travelled",
  # 7
  b07c02 = "trip_no", b07c09 = "return_trip", b07c10 = "distance_km",
  b07c11 = "leave_time", b07c12 = "minutes", b07c13 = "mode", b07c14 = "cost_rs",
  # 8 and 8.1
  b08c01 = "trip_no", b08c02 = "n_members", b08c09 = "return_trip", b08c10 = "distance_km",
  b08c11 = "leave_time", b08c12 = "minutes", b08c13 = "mode", b08c14 = "cost_rs",
  b81c03 = "purpose",
  # 9 and 9.1
  b09c01 = "trip_no", b09c02 = "n_members", b09c03 = "purpose", b09c10 = "return_trip",
  b91c02 = "start_date", b91c03 = "end_date", b91c04 = "multimodal", b91c05 = "mode",
  b91c06 = "travel_class", b91c07 = "hours", b91c08 = "station", b91c09 = "mode_secondary"
)

numeric_fields <- c("canvass_minutes", "hh_size", grep("^n_", names_map, value = TRUE),
                    "monthly_consumption_rs", "multiplier", "age", "minutes", "cost_rs",
                    "return_minutes", "return_cost_rs", "online_days", "work_hours",
                    "distance_km", "hours")

layout <- do.call(rbind, lapply(names(files), function(tb) {
  x <- as.data.frame(readxl::read_excel(file.path(src, "Data_Layout_NHTS_202526.xlsx"),
                                        sheet = files[[tb]], col_names = FALSE,
                                        .name_repair = "minimal"))[-(1:4), ]
  x <- x[!is.na(x[[10]]), ]
  width <- as.integer(x[[6]])
  end <- cumsum(width)
  start <- end - width + 1L
  nso <- x[[10]]
  stopifnot(
    "unnamed NSO field" = all(nso %in% names(names_map)),
    "positions differ from the xlsx" = all(start == as.integer(x[[7]])),
    "record length differs from the README" = sum(width) == record_length[[files[[tb]]]],
    "last field is not the multiplier" = nso[length(nso)] == "mult"
  )
  nm <- unname(names_map[nso])
  data.frame(table = tb, file = paste0(files[[tb]], ".TXT"), name = nm, nso_name = nso,
             start = start, end = end, type = ifelse(nm %in% numeric_fields, "num", "chr"),
             label = trimws(gsub("\\s+", " ", x[[2]])))
}))
stopifnot(!anyDuplicated(layout[c("table", "name")]))
write.csv(layout, "inst/extdata/nhts_layout.csv", row.names = FALSE)

cf <- file.path(src, "CODEs for Blocks of Sch - NHTS25.xlsx")
codes <- do.call(rbind, lapply(readxl::excel_sheets(cf), function(s) {
  x <- as.data.frame(readxl::read_excel(cf, sheet = s, skip = 1, col_types = "text"))
  names(x) <- c("block", "item", "variable", "code", "label")
  x[!is.na(x$code), ]
}))
pick <- function(var, sheet_block, item, pattern = NULL) {
  x <- codes[codes$block == sheet_block & codes$item == item, ]
  if (!is.null(pattern)) x <- x[grepl(pattern, x$variable, ignore.case = TRUE), ]
  stopifnot(nrow(x) > 0)
  data.frame(var = var, code = as.integer(x$code), label = trimws(gsub("\\s+", " ", x$label)))
}
yes_no <- c(grep("^has_", names_map, value = TRUE), "driving_licence", "distance_learning",
            "fixed_workplace", "season_pass", "work_from_home", "wfh_internet",
            "travelled", "return_trip", "multimodal")
states <- as.data.frame(readxl::read_excel(file.path(src, "Data_Layout_NHTS_202526.xlsx"),
                                           sheet = "State Code", skip = 1, col_types = "text"))
out <- rbind(
  pick("sector", "BLOCK_01", "ITM_1"),
  pick("survey_code", "BLOCK_01", "ITM_13"),
  pick("substitution_reason", "BLOCK_01", "ITM_14"),
  pick("response_code", "BLOCK 2", "ITM_9"),
  pick("gender", "BLOCK_03", "COL_03"),
  pick("marital_status", "BLOCK_03", "COL_05"),
  pick("education", "BLOCK_03", "COL_06"),
  pick("activity_status", "BLOCK_03", "COL_08"),
  pick("pass_type", "BLOCK_03", "COL_12"),
  pick("hh_type_rural", "BLOCK_04", "ITM_02", "rural"),
  pick("hh_type_urban", "BLOCK_04", "ITM_02", "urban"),
  pick("religion", "BLOCK_04", "ITM_03"),
  pick("social_group", "BLOCK_04", "ITM_04"),
  pick("mode", "BLOCK 5.1", "ITEM 5"),
  pick("purpose", "BLOCK 9", "COL_03"),
  pick("travel_class", "BLOCK 9.1", "ITM_06"),
  data.frame(var = "state", code = as.integer(states[[1]]), label = trimws(states[[2]])),
  do.call(rbind, lapply(unique(yes_no), function(v) data.frame(var = v, code = 1:2, label = c("yes", "no"))))
)
# The same mode list is printed for every mode item; check that it is identical.
for (it in list(c("BLOCK 5.1", "ITEM 10"), c("BLOCK 6.1", "ITM_05"), c("BLOCK 6.1", "ITM_10"),
                c("BLOCK 7", "ITEM 13"), c("BLOCK 8", "ITM_13"), c("BLOCK 9.1", "ITM_05"),
                c("BLOCK 9.1", "ITM_09"))) {
  m <- pick("mode", it[1], it[2])
  stopifnot("mode lists differ between blocks" =
              identical(m$code, out$code[out$var == "mode"]),
            tolower(m$label) == tolower(out$label[out$var == "mode"]))
}
out$label[out$var == "sector"] <- c("Rural", "Urban")
# code 09 "no secondary mode" is in Vol. I section 4.7.6, not in the code xlsx
sec <- out[out$var == "mode", ]
sec$var <- "mode_secondary"
out <- rbind(out, sec, data.frame(var = "mode_secondary", code = 9L, label = "no secondary mode"))
stopifnot(!anyDuplicated(out[c("var", "code")]), !anyDuplicated(out[c("var", "label")]),
          sum(out$var == "state") == 36, sum(out$var == "mode") == 29, sum(out$var == "mode_secondary") == 30)
write.csv(out[order(out$var, out$code), ], "inst/extdata/nhts_codes.csv", row.names = FALSE)
message("Wrote ", nrow(layout), " layout fields and ", nrow(out), " codes.")
