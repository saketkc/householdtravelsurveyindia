#' Download the NHTS unit-level data
#'
#' Downloads the NHTS dataset (MoSPI microdata catalogue id 310, idno
#' `DDI-IND-NSO-DTES-2025-26`; the idno says DTES, but the dataset is NHTS)
#' with the `mospiR` package and unzips `Data_NHTS_2025_2026.zip`. You need
#' a MoSPI API key in the `MOSPI_KEY` environment variable.
#'
#' @param dir Folder to save the files in. It has no default, so that
#'   nothing is written without your choice.
#' @param api_key MoSPI API key.
#' @return The path to `Data_NHTS_2025_2026.zip`, which you can give to
#'   [nhts_read()] as `path`, or `NULL` with a message if the download fails.
#' @export
#' @examples
#' \dontrun{
#' zip <- nhts_download("~/data/nhts")
#' Sys.setenv(NHTS_PATH = zip)
#' }
nhts_download <- function(dir, api_key = Sys.getenv("MOSPI_KEY")) {
  if (!requireNamespace("mospiR", quietly = TRUE)) {
    message("Install the mospiR package to download the data, or download it from https://microdata.gov.in/NADA/index.php/catalog/310")
    return(NULL)
  }
  if (!nzchar(api_key)) {
    message("Set the MOSPI_KEY environment variable to your MoSPI API key.")
    return(NULL)
  }
  files <- tryCatch(mospiR::download_dataset("DDI-IND-NSO-DTES-2025-26", dir, api_key),
                    error = function(e) {
                      message("Download failed: ", conditionMessage(e))
                      NULL
                    })
  zip <- grep("Data_NHTS_2025_2026\\.zip$", files, value = TRUE)
  if (length(zip) != 1) {
    if (!is.null(files)) message("Data_NHTS_2025_2026.zip is not among the downloaded files.")
    return(NULL)
  }
  zip
}

#' Path to the bundled sample
#'
#' The package includes a small sample of the NHTS data: every household in
#' 30 first-stage units (villages and urban blocks) from 15 states, with all
#' their records in the seven files. Use it to try the functions. Estimates
#' from the sample are not valid for any population.
#'
#' @return The path to the folder that holds the sample `NHTS80*.TXT` files.
#' @export
#' @examples
#' nhts_read("households", nhts_example())[1:3, 1:8]
nhts_example <- function() {
  system.file("extdata", "sample", package = "householdtravelsurveyindia")
}

#' Published factsheet values
#'
#' The indicators published in the NHTS factsheet (press note of 5 October
#' 2026, National Statistics Office), for comparison with estimates from
#' the unit-level data.
#'
#' @return A data frame with `indicator`, `group`, `sector`, `value` and
#'   `source` (table, figure or text of the factsheet).
#' @export
#' @examples
#' head(pib_factsheet())
pib_factsheet <- function() {
  out <- .extdata("pib_factsheet.csv")
  out$value <- as.numeric(out$value)
  out
}
