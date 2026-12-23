# Inputs in the formats of formatDeployments() and formatSex()
make_deps <- function() {
  data.frame(species = 'TBMU',
             metal_band = c(100000001L, 100000002L,   # N1 2023: DNA bird + new mate
                            100000003L, 100000004L,   # N2 2023: DNA bird + mate already sexed (agrees)
                            100000005L, 100000006L,   # N3 2023: DNA bird + mate sexed the same (conflict)
                            100000007L, 100000008L),  # N4: different years, no match
             site = 'Coats',
             subsite = NA_character_,
             nest = c('N1', 'N1', 'N2', 'N2', 'N3', 'N3', 'N4', 'N4'),
             time_released = as.POSIXct(c(rep('2023-07-10 10:00', 7), '2024-07-10 10:00'), tz = 'UTC'))
}

make_sex <- function() {
  data.frame(metal_band = c(100000001L, 100000003L, 100000004L, 100000005L, 100000006L, 100000007L),
             species = 'TBMU',
             sex = c('M', 'F', 'M', 'M', 'M', 'F'),
             sex_method = c('DNA', 'DNA', 'Plumage', 'DNA', 'Behaviour', 'DNA'),
             sex_lab = c('Lab A', 'Lab A', NA, 'Lab A', NA, 'Lab A'))
}

test_that("findMates proposes mates with the right status", {
  expect_message(out <- findMates(make_deps(), make_sex()), '1 new, 1 agree, 1 conflict')
  expect_equal(nrow(out), 3)
  expect_equal(names(out), c('metal_band', 'species', 'sex', 'sex_method', 'sex_lab', 'site', 'subsite', 'nest', 'year',
                             'mate_of', 'n_candidates', 'current_sex', 'current_method', 'status'))
  expect_equal(unique(out$year), 2023L)

  new <- out[out$status == 'new', ]
  expect_equal(new$metal_band, 100000002L)
  expect_equal(new$sex, 'F')
  expect_equal(new$sex_method, 'Mate DNA')
  expect_equal(new$mate_of, 100000001L)
  expect_true(is.na(new$sex_lab))

  expect_equal(out$metal_band[out$status == 'agrees'], 100000004L)
  expect_equal(out$metal_band[out$status == 'conflict'], 100000006L)
  expect_false(100000008L %in% out$metal_band)
})

test_that("findMates only uses DNA-sexed birds as partners", {
  sex <- make_sex()
  sex$sex_method[sex$metal_band == 100000001L] <- 'Morphology'
  out <- suppressMessages(findMates(make_deps(), sex))
  expect_false(100000002L %in% out$metal_band)
})

test_that("findMates requires the same species, site and nest", {
  deps <- make_deps()
  deps$species[2] <- 'COMU'
  out <- suppressMessages(findMates(deps, make_sex()))
  expect_false(100000002L %in% out$metal_band)

  deps <- make_deps()
  deps$site[2] <- 'Middleton'
  out <- suppressMessages(findMates(deps, make_sex()))
  expect_false(100000002L %in% out$metal_band)

  deps <- make_deps()
  deps$nest[1:2] <- NA
  out <- suppressMessages(findMates(deps, make_sex()))
  expect_false(100000002L %in% out$metal_band)
})

test_that("findMates requires the same subsite", {
  deps <- make_deps()
  deps$subsite <- 'West'
  out <- suppressMessages(findMates(deps, make_sex()))
  expect_true(100000002L %in% out$metal_band)

  deps$subsite[2] <- 'East'
  out <- suppressMessages(findMates(deps, make_sex()))
  expect_false(100000002L %in% out$metal_band)

  deps$subsite[2] <- NA
  out <- suppressMessages(findMates(deps, make_sex()))
  expect_false(100000002L %in% out$metal_band)
})

test_that("findMates flags nests with more than one candidate", {
  extra <- make_deps()[2, ]
  extra$metal_band <- 100000009L
  deps <- rbind(make_deps(), extra)
  expect_message(out <- findMates(deps, make_sex()), '1 nest\\(s\\) with more than one candidate')
  expect_equal(out$n_candidates[out$mate_of == 100000001L], c(2, 2))
})

test_that("findMates counts a bird deployed twice at a nest once", {
  deps <- rbind(make_deps(), make_deps()[2, ])
  out <- suppressMessages(findMates(deps, make_sex()))
  expect_equal(sum(out$metal_band == 100000002L), 1)
  expect_equal(out$n_candidates[out$metal_band == 100000002L], 1)
})

test_that("findMates warns when a band is proposed as both sexes", {
  # 100000002 is the female mate of 100000001 (M) in 2023, and the male mate of 100000010 (F) at another nest in 2024
  extra <- make_deps()[c(1, 2), ]
  extra$metal_band <- c(100000010L, 100000002L)
  extra$nest <- 'N5'
  extra$time_released <- as.POSIXct('2024-07-10 10:00', tz = 'UTC')
  deps <- rbind(make_deps(), extra)

  sex <- make_sex()
  sex <- rbind(sex, data.frame(metal_band = 100000010L, species = 'TBMU', sex = 'F', sex_method = 'DNA', sex_lab = 'Lab A'))

  expect_warning(out <- suppressMessages(findMates(deps, sex)),
                 'both sexes.*100000002 \\(F as mate of 100000001 in 2023; M as mate of 100000010 in 2024\\)')
  expect_equal(out$sex[out$metal_band == 100000002L], c('F', 'M'))
})

test_that("findMates handles no matches", {
  sex <- make_sex()
  sex$sex_method <- 'Plumage'
  expect_message(out <- findMates(make_deps(), sex), 'No possible mates found')
  expect_equal(nrow(out), 0)
})

test_that("findMates output can be passed to formatSex", {
  out <- suppressMessages(findMates(make_deps(), make_sex()))
  fs <- formatSex(out[out$status == 'new', ])
  expect_equal(names(fs), c('metal_band', 'species', 'sex', 'sex_method', 'sex_lab'))
  expect_equal(fs$sex_method, 'Mate DNA')
})
