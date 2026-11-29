test_that("every knitted vignette comes from its current .Rmd.orig", {
  dir <- test_path("..", "..", "vignettes", "articles")
  origs <- list.files(dir, pattern = "[.]Rmd[.]orig$", full.names = TRUE)
  skip_if(length(origs) == 0, "no .Rmd.orig sources (built package)")
  for (orig in origs) {
    knitted <- sub("[.]orig$", "", orig)
    expect_true(file.exists(knitted), label = basename(knitted))
    stamp <- grep("^<!-- source md5: ", readLines(knitted), value = TRUE)
    expect_identical(stamp, sprintf("<!-- source md5: %s -->", unname(tools::md5sum(orig))),
                     label = paste(basename(knitted), "stamp (run vignettes/precompute.R)"))
  }
})
