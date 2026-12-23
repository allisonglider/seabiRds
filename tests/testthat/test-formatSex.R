make_sexing <- function() {
  data.frame(species = c('tbmu', 'TBMU', 'TBMU'),
             metal_band = c(123456789, 123456790, 12345678),
             sex = c('male', ' F ', 'M'),
             sex_method = c('dna', 'Behavior', 'mate dna'),
             sex_lab = c('Lab A', '', NA))
}

test_that("formatSex standardizes values and column order", {
  out <- formatSex(make_sexing())
  expect_equal(names(out), c('metal_band', 'species', 'sex', 'sex_method', 'sex_lab'))
  expect_type(out$metal_band, 'integer')
  expect_equal(out$species, rep('TBMU', 3))
  expect_equal(out$sex, c('M', 'F', 'M'))
  expect_equal(out$sex_method, c('DNA', 'Behaviour', 'Mate DNA'))
  expect_equal(out$sex_lab, c('Lab A', NA, NA))
})

test_that("formatSex finds renamed columns given as arguments", {
  s <- make_sexing()
  names(s)[names(s) == 'sex_method'] <- 'method'
  expect_error(formatSex(s), 'sex_method')
  out <- formatSex(s, sex_method = 'method')
  expect_equal(out$sex_method, c('DNA', 'Behaviour', 'Mate DNA'))
})

test_that("formatSex fills sex_lab with NA when it is missing", {
  s <- make_sexing()
  s$sex_method <- 'Plumage'
  s$sex_lab <- NULL
  out <- formatSex(s)
  expect_true(all(is.na(out$sex_lab)))
})

test_that("formatSex accepts tibbles and drops other columns", {
  skip_if_not_installed('tibble')
  s <- tibble::as_tibble(make_sexing())
  s$notes <- c('a', 'b', 'c')
  out <- formatSex(s)
  expect_s3_class(out, 'data.frame')
  expect_equal(names(out), c('metal_band', 'species', 'sex', 'sex_method', 'sex_lab'))
})

test_that("formatSex drops unknown sex with a warning", {
  s <- make_sexing()
  s$sex <- c('M', 'U', '')
  expect_warning(out <- formatSex(s), '2 row\\(s\\) with unknown sex')
  expect_equal(nrow(out), 1)
})

test_that("formatSex rejects invalid values", {
  s <- make_sexing(); s$sex[1] <- 'X'
  expect_error(formatSex(s), 'Invalid values: X')

  s <- make_sexing(); s$sex_method[2] <- 'Guess'
  expect_error(formatSex(s), 'Invalid values: Guess')

  s <- make_sexing(); s$sex_method[2] <- NA
  expect_error(formatSex(s), 'missing values in sex_method')

  s <- make_sexing(); s$metal_band[1] <- '1234-56789'
  expect_error(formatSex(s), 'without a dash')

  s <- make_sexing(); s$metal_band[1] <- 1234
  expect_error(formatSex(s), '8 or 9 digits')

  s <- make_sexing(); s$species[1] <- NA
  expect_error(formatSex(s), 'missing values in species')
})

test_that("formatSex requires sex_lab for DNA", {
  s <- make_sexing(); s$sex_lab[1] <- NA
  expect_error(formatSex(s), 'sex_lab is required.*123456789')
})

test_that("formatSex keeps the best method for duplicated bands", {
  s <- data.frame(species = 'TBMU',
                  metal_band = c(123456789, 123456789, 123456789, 123456790),
                  sex = c('M', 'F', 'F', 'F'),
                  sex_method = c('Behaviour', 'Morphology', 'DNA', 'Plumage'),
                  sex_lab = c(NA, NA, 'Lab A', NA))
  expect_message(out <- formatSex(s), 'best sex_method.*123456789')
  expect_equal(nrow(out), 2)
  expect_equal(out$sex_method[out$metal_band == 123456789], 'DNA')
  expect_equal(out$sex[out$metal_band == 123456789], 'F')
})

test_that("formatSex stops when the best method rows disagree", {
  s <- data.frame(species = 'TBMU',
                  metal_band = c(123456789, 123456789),
                  sex = c('M', 'F'),
                  sex_method = 'DNA',
                  sex_lab = 'Lab A')
  expect_error(formatSex(s), 'conflicting sex values')
})
