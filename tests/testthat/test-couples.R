test_that("nhts_couples() pairs one married man with one married woman", {
  per <- nhts_read("persons", nhts_example())
  cp <- nhts_couples(per)
  expect_gt(nrow(cp), 0)
  expect_false(anyDuplicated(cp$hh_id) > 0)
  key <- paste(per$hh_id, per$person_no)
  h <- per[match(paste(cp$hh_id, cp$person_no_h), key), ]
  w <- per[match(paste(cp$hh_id, cp$person_no_w), key), ]
  expect_true(all(h$gender == "male" & w$gender == "female"))
  expect_true(all(h$marital_status == "Currently Married" & w$marital_status == "Currently Married"))
  married <- per[per$marital_status %in% "Currently Married" & per$age >= 18, ]
  expect_true(all(table(married$hh_id)[cp$hh_id] == 2))
})

test_that("couple_commutes() gives wife-minus-husband differences", {
  p <- nhts_example()
  cc <- couple_commutes(nhts_couples(nhts_read("persons", p)), commuters("worker", p))
  skip_if(nrow(cc) == 0, "no commuting couples in the sample")
  expect_equal(cc$d_min, cc$minutes_w - cc$minutes_h)
  expect_true(all(cc$two_wheeler_user %in% c("Both", "Husband only", "Wife only", "Neither")))
  expect_type(cc$joint, "logical")
})

test_that("state_zone() covers every state code", {
  codes <- sprintf("%02d", 1:37)
  z <- state_zone(codes)
  expect_identical(is.na(z), codes == "26")
  expect_identical(as.character(state_zone(c("09", "32", "17"))), c("Central", "South", "North-East"))
})

test_that("fay_herriot() shrinks noisy areas more and finds no variation in pure noise", {
  set.seed(42)
  truth <- rnorm(200, 3, 2)
  se <- rep(c(0.5, 5), 100)
  fh <- fay_herriot(truth + rnorm(200, 0, se), se)
  expect_true(all(fh$estimates$gamma >= 0 & fh$estimates$gamma <= 1))
  expect_gt(mean(fh$estimates$gamma[se == 0.5]), mean(fh$estimates$gamma[se == 5]))
  expect_gt(fh$A, 1.5)
  expect_lt(fh$A, 7)
  expect_lt(fh$p_value, 0.001)
  noise <- fay_herriot(rnorm(200, 1, 1), rep(1, 200))
  expect_lt(noise$A, 0.2)
  expect_gt(noise$p_value, 0.001)
  expect_equal(fay_herriot(c(1, 2, 3), c(1, 1, 1), X = cbind(1, 1:3))$estimates$eb, c(1, 2, 3))
})

test_that("domain_contrast() matches a direct difference of weighted means", {
  skip_if_not_installed("survey")
  old <- options(survey.lonely.psu = "adjust")
  on.exit(options(old))
  per <- nhts_read("persons", nhts_example())
  per$female <- as.integer(per$gender == "female")
  per$lic <- as.numeric(per$driving_licence %in% "yes")
  dc <- domain_contrast(nhts_design(per), "lic", "sector", "female")
  u <- per[per$sector == "Urban", ]
  expect_equal(dc$est[dc$sector == "Urban"],
               weighted.mean(u$lic[u$female == 1], u$weight[u$female == 1]) -
                 weighted.mean(u$lic[u$female == 0], u$weight[u$female == 0]))
  expect_true(all(dc$se > 0))
  expect_equal(dc$n0 + dc$n1, as.vector(table(per$sector)[as.character(dc$sector)]))
})

test_that("tidy_svyglm_by() equals separate fits in each level", {
  set.seed(3)
  d <- data.frame(x = rbinom(600, 1, 0.5), f = factor(rep(c("a", "b", "c"), 200)))
  d$y <- rbinom(600, 1, plogis(-0.5 + d$x * c(a = -1, b = 0, c = 1)[as.character(d$f)]))
  m <- glm(y ~ x * f, family = binomial(), data = d)
  out <- tidy_svyglm_by(m, "x", "f")
  sep <- sapply(c("a", "b", "c"), function(l) coef(glm(y ~ x, binomial(), d[d$f == l, ]))[["x"]])
  expect_equal(out$log_odds, round(unname(sep), 3))
  expect_error(tidy_svyglm_by(m, "x", "zone"), "not a factor")
})

test_that("tidy_svy_term() reports coefficients on their own scale", {
  m <- lm(mpg ~ wt + hp, data = mtcars)
  out <- tidy_svy_term(m, c("wt", "hp"), c("Weight", "Power"))
  expect_equal(out$estimate, round(unname(coef(m)[c("wt", "hp")]), 2))
  expect_equal(out$term, c("Weight", "Power"))
  expect_error(tidy_svy_term(m, "cyl"), "not in the model")
})
