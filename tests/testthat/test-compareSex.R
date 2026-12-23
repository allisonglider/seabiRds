# Inputs in the format of formatSex() and the sex table
make_existing <- function() {
  data.frame(metal_band = c(100000001L, 100000002L, 100000003L, 100000004L, 100000005L),
             species = 'TBMU',
             sex = c('M', 'F', 'M', 'F', 'M'),
             sex_method = c('Plumage', 'DNA', 'Behaviour', 'DNA', 'Plumage'),
             sex_lab = c(NA, 'Lab A', NA, 'Lab A', NA))
}

make_new <- function() {
  data.frame(metal_band = c(100000001L,   # same sex, better method -> upgrade
                            100000002L,   # same sex, same method -> no change
                            100000003L,   # different sex, better method -> conflict, suggested new
                            100000004L,   # different sex, old was DNA -> conflict, warning
                            100000005L,   # different sex, same method -> conflict, no suggestion
                            100000006L),  # not in table -> append
             species = 'TBMU',
             sex = c('M', 'F', 'F', 'M', 'F', 'M'),
             sex_method = c('DNA', 'DNA', 'DNA', 'Behaviour', 'Plumage', 'DNA'),
             sex_lab = c('Lab B', 'Lab B', 'Lab B', NA, NA, 'Lab B'))
}

test_that("compareSex sorts birds into the four groups", {
  expect_warning(expect_message(cmp <- compareSex(make_new(), make_existing()),
                                '1 to append, 1 to upgrade, 3 conflict\\(s\\) to decide, 1 with no change'),
                 'already sexed by DNA \\(metal_band: 100000004\\)')

  expect_equal(names(cmp), c('append', 'upgrade', 'conflicts', 'no_change'))
  expect_equal(cmp$append$metal_band, 100000006L)
  expect_equal(names(cmp$append), c('metal_band', 'species', 'sex', 'sex_method', 'sex_lab'))

  expect_equal(cmp$upgrade$metal_band, 100000001L)
  expect_equal(cmp$upgrade$sex_method, 'DNA')
  expect_equal(cmp$upgrade$old_sex_method, 'Plumage')

  expect_equal(cmp$no_change$metal_band, 100000002L)

  cf <- cmp$conflicts
  expect_equal(cf$metal_band, c(100000003L, 100000004L, 100000005L))
  expect_equal(cf$suggested, c('new', 'old', NA))
  expect_true(all(is.na(cf$decision)))
})

test_that("compareSex warns when species differs", {
  new <- make_new()[6, ]
  new$metal_band <- 100000002L
  new$species <- 'COMU'
  new$sex <- 'F'
  expect_warning(suppressMessages(compareSex(new, make_existing())), 'Species differs.*100000002')
})

test_that("compareSex handles results with nothing in the table", {
  new <- make_new()[6, ]
  cmp <- suppressMessages(compareSex(new, make_existing()))
  expect_equal(nrow(cmp$append), 1)
  expect_equal(nrow(cmp$upgrade), 0)
  expect_equal(nrow(cmp$conflicts), 0)
  expect_equal(nrow(cmp$no_change), 0)
})

# updateSex is tested on a temporary in-memory database with the same sex table as the lab database
make_db <- function() {
  # suppressMessages hides duckdb's notice about where it stores files
  con <- suppressMessages(DBI::dbConnect(duckdb::duckdb()))
  DBI::dbExecute(con, "CREATE TABLE sex(metal_band INTEGER PRIMARY KEY, species VARCHAR NOT NULL, sex VARCHAR NOT NULL,
    sex_method VARCHAR NOT NULL, sex_lab VARCHAR, CHECK((sex IN ('M', 'F'))),
    CHECK((sex_method IN ('DNA', 'Mate DNA', 'Behaviour', 'Morphology', 'Plumage'))))")
  DBI::dbAppendTable(con, 'sex', make_existing())
  con
}

get_row <- function(con, band) {
  DBI::dbGetQuery(con, 'SELECT * FROM sex WHERE metal_band = ?', params = list(band))
}

test_that("updateSex stops when a conflict has no decision", {
  skip_if_not_installed('DBI')
  skip_if_not_installed('duckdb')
  con <- make_db()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))

  cmp <- suppressWarnings(suppressMessages(compareSex(make_new(), make_existing())))
  cmp$conflicts$decision <- c('new', NA, 'maybe')
  expect_error(updateSex(con, cmp), 'needs a decision.*100000004, 100000005')
  expect_equal(nrow(DBI::dbReadTable(con, 'sex')), 5)
  expect_equal(get_row(con, 100000001L)$sex_method, 'Plumage')
})

test_that("updateSex applies upgrades, decisions and appends", {
  skip_if_not_installed('DBI')
  skip_if_not_installed('duckdb')
  con <- make_db()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))

  cmp <- suppressWarnings(suppressMessages(compareSex(make_new(), make_existing())))
  cmp$conflicts$decision <- c('new', 'old', 'new')
  expect_message(counts <- updateSex(con, cmp), '1 upgraded, 2 updated from conflicts, 1 appended')
  expect_equal(unname(counts), c(1, 2, 1))

  # upgrade: method and lab change, sex stays
  r <- get_row(con, 100000001L)
  expect_equal(c(r$sex, r$sex_method, r$sex_lab), c('M', 'DNA', 'Lab B'))

  # no change
  r <- get_row(con, 100000002L)
  expect_equal(c(r$sex, r$sex_method, r$sex_lab), c('F', 'DNA', 'Lab A'))

  # conflict decided new
  r <- get_row(con, 100000003L)
  expect_equal(c(r$sex, r$sex_method, r$sex_lab), c('F', 'DNA', 'Lab B'))

  # conflict decided old
  r <- get_row(con, 100000004L)
  expect_equal(c(r$sex, r$sex_method), c('F', 'DNA'))

  # conflict decided new with a missing lab
  r <- get_row(con, 100000005L)
  expect_equal(r$sex, 'F')
  expect_true(is.na(r$sex_lab))

  # appended
  expect_equal(get_row(con, 100000006L)$sex, 'M')
  expect_equal(nrow(DBI::dbReadTable(con, 'sex')), 6)
})

test_that("updateSex keeps no changes when a step fails", {
  skip_if_not_installed('DBI')
  skip_if_not_installed('duckdb')
  con <- make_db()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))

  cmp <- suppressWarnings(suppressMessages(compareSex(make_new(), make_existing())))
  cmp$conflicts$decision <- 'new'

  # the table changed after the comparison: the bird to append is now already there
  DBI::dbAppendTable(con, 'sex', make_new()[6, ])

  expect_error(updateSex(con, cmp))
  expect_equal(get_row(con, 100000001L)$sex_method, 'Plumage')
  expect_equal(get_row(con, 100000003L)$sex, 'M')
  expect_equal(nrow(DBI::dbReadTable(con, 'sex')), 6)
})

test_that("updateSex checks its input", {
  expect_error(updateSex(NULL, list(a = 1)), 'list returned by compareSex')
})
