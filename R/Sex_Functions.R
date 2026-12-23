# ---------------------------------------------------------------------------------------------------------------
#' Format sexing data
#'
#' @description
#' This function standardizes sexing data so they can be added to the \code{sex} table of the Arctic Ecology Lab
#' biologging database. It works like \code{formatDeployments()}: it maps your column names to the standard field names,
#' converts the values of the controlled fields to the spelling the database accepts, and stops with a clear message
#' when a value cannot be converted.
#'
#' @param sexing A data frame with sexing data, one row per bird and sexing method. Required.
#' @param species Character string with name of the field containing the 4-letter AOU species code. Required.
#' @param metal_band Character string with name of the field containing the metal band number. Values should be numeric with 8 or 9 digits, dashes are not allowed. Required.
#' @param sex Character string with name of the field containing the sex of the bird. See Controlled values. Required.
#' @param sex_method Character string with name of the field containing the method used to sex the bird. See Controlled values. Required.
#' @param sex_lab Character string with name of the field containing a free description of where the sexing was done (for example the lab that did the DNA sexing). Required for rows where sex_method is DNA.
#'
#' @details
#' Column names: if a column argument is not given, the function looks for a column in sexing
#' with the standard name (the same as the argument, e.g. sex_method). Required columns that are not
#' found give an error, and sex_lab is filled with NA if it is not found. Give the column
#' name as an argument when your data use a different name. Setting sex_lab to NA
#' leaves that column out even if it exists.
#'
#' Birds of unknown sex: the database only stores birds with a known sex. Rows where sex is blank, NA,
#' \code{U} or \code{Unknown} are dropped with a warning.
#'
#' One row per bird: metal_band is the primary key of the \code{sex} table, so each bird can only appear once.
#' If a metal band appears more than once, the row with the best method is kept, using the ranking
#' DNA > Mate DNA > Morphology > Plumage > Behaviour, and a message lists the bands that were reduced.
#' If the rows with the best method disagree about the sex of the bird, the function stops, because it
#' cannot tell which one is correct. Fix these in your data before formatting.
#'
#' @section Controlled values:
#' The database checks the values of these fields and refuses rows that do not match. Inputs are not case sensitive,
#' and leading or trailing spaces are removed.
#'
#' \strong{sex}
#' \tabular{lll}{
#'   \strong{Value} \tab \strong{Meaning} \tab \strong{Inputs converted to this value} \cr
#'   \code{M} \tab Male \tab m, male \cr
#'   \code{F} \tab Female \tab f, female \cr
#' }
#' Blank, NA, U and Unknown are dropped with a warning (see Details). Any other value gives an error.
#'
#' \strong{sex_method}
#' \tabular{lll}{
#'   \strong{Value} \tab \strong{Meaning} \tab \strong{Inputs converted to this value} \cr
#'   \code{DNA} \tab Molecular sexing from a blood or feather sample of the bird. sex_lab is required. \tab dna \cr
#'   \code{Mate DNA} \tab Sex assigned as the opposite of the bird's mate, which was sexed by DNA. \tab mate dna \cr
#'   \code{Behaviour} \tab Sex assigned from behaviour, for example copulation position. \tab behaviour, behavior \cr
#'   \code{Morphology} \tab Sex assigned from body measurements, for example a discriminant function. \tab morphology \cr
#'   \code{Plumage} \tab Sex assigned from plumage differences between males and females. \tab plumage \cr
#' }
#' A missing sex_method or any other value gives an error.
#'
#' \strong{Other fields}
#' \itemize{
#'   \item \code{metal_band}: primary key, required. Numeric with 8 or 9 digits and no dash.
#'   \item \code{species}: required. 4-letter AOU species code, converted to upper case.
#'   \item \code{sex_lab}: free text. Required when sex_method is DNA, optional otherwise.
#' }
#'
#' @seealso \code{\link{formatDeployments}} for the deployment data, and
#' \code{vignette('Biologging-database-structure', package = 'seabiRds')} for how the database is organized.
#'
#' @family sex functions
#'
#' @return A data frame with the columns metal_band, species, sex, sex_method and sex_lab,
#' with one row per bird, ready to be added to the \code{sex} table of the lab biologging database.
#'
#' @examples
#' sexing <- data.frame(species = c('tbmu', 'TBMU', 'TBMU', 'TBMU'),
#'                      metal_band = c(123456789, 123456790, 123456790, 123456791),
#'                      sex = c('male', 'F', 'F', 'U'),
#'                      sex_method = c('dna', 'Behavior', 'DNA', 'Plumage'),
#'                      sex_lab = c('Lab A', NA, 'Lab A', NA))
#'
#' # band 123456790 is kept once, with the DNA result, and band 123456791 is dropped
#' formatSex(sexing)
#'
#' # if a column has a different name, give the name as an argument
#' names(sexing)[names(sexing) == 'sex_method'] <- 'method'
#' formatSex(sexing, sex_method = 'method')
#'
#' @export

formatSex <- function(sexing,
                      species,
                      metal_band,
                      sex,
                      sex_method,
                      sex_lab = NA)
{

  # [[ ]] and [ , ] behave the same for data frames and tibbles after this
  sexing <- as.data.frame(sexing)

  # Use the standard column name for any column argument that was not supplied
  supplied <- names(as.list(match.call())[-1])

  required_cols <- c('species', 'metal_band', 'sex', 'sex_method')
  optional_cols <- c('sex_lab')

  not_found <- required_cols[!(required_cols %in% supplied) & !(required_cols %in% names(sexing))]
  if (length(not_found) > 0) {
    stop('Column(s) not found in sexing: ', paste(not_found, collapse = ', '),
         '. Add the column(s) or give the column name(s) as arguments.', call. = FALSE)
  }

  for (nm in c(required_cols, optional_cols)) {
    if (!(nm %in% supplied) && nm %in% names(sexing)) assign(nm, nm, envir = environment())
  }

  if (is.na(sex_lab)) {
    sexing$sex_lab <- NA
    sex_lab <- 'sex_lab'
  }

  # Extract key variables and standardize names
  dat <- sexing[, c(metal_band, species, sex, sex_method, sex_lab), drop = FALSE]
  names(dat) <- c('metal_band', 'species', 'sex', 'sex_method', 'sex_lab')

  # Trim spaces and convert empty characters to NA
  for (v in c('species', 'sex', 'sex_method', 'sex_lab')) {
    dat[[v]] <- trimws(as.character(dat[[v]]))
    dat[[v]][dat[[v]] == ''] <- NA
  }

  # Drop birds of unknown sex
  unknown <- is.na(dat$sex) | tolower(dat$sex) %in% c('u', 'unknown')
  if (sum(unknown) > 0) {
    warning(sum(unknown), ' row(s) with unknown sex were dropped (metal_band: ',
            paste(dat$metal_band[unknown], collapse = ', '), ').', call. = FALSE)
    dat <- dat[!unknown, , drop = FALSE]
  }

  # check metal_band values
  if (sum(is.na(dat$metal_band)) > 0) stop('Cannot have missing values in metal_band', call. = FALSE)
  valid_band <- sum(!is.na(dat$metal_band))
  dat$metal_band <- suppressWarnings(as.integer(dat$metal_band))
  if (sum(!is.na(dat$metal_band)) != valid_band) stop('Values in metal_band must be numeric without a dash', call. = FALSE)
  if (nrow(dat) > 0 && (min(dat$metal_band) < 10000000 | max(dat$metal_band) > 999999999)) stop('Values in metal_band must be numeric with 8 or 9 digits', call. = FALSE)

  # check species
  if (sum(is.na(dat$species)) > 0) stop('Cannot have missing values in species', call. = FALSE)
  dat$species <- toupper(dat$species)

  # Standardize sex
  sex_lookup <- c(m = 'M', male = 'M', f = 'F', female = 'F')
  bad_sex <- unique(dat$sex[!(tolower(dat$sex) %in% names(sex_lookup))])
  if (length(bad_sex) > 0) stop('Values in sex can only be: M, F (or male, female). Unknown sex (blank, U, Unknown) is dropped. Invalid values: ',
                                paste(bad_sex, collapse = ', '), call. = FALSE)
  dat$sex <- unname(sex_lookup[tolower(dat$sex)])

  # Standardize sex_method
  method_lookup <- c('dna' = 'DNA', 'mate dna' = 'Mate DNA', 'behaviour' = 'Behaviour', 'behavior' = 'Behaviour',
                     'morphology' = 'Morphology', 'plumage' = 'Plumage')
  if (sum(is.na(dat$sex_method)) > 0) stop('Cannot have missing values in sex_method', call. = FALSE)
  bad_method <- unique(dat$sex_method[!(tolower(dat$sex_method) %in% names(method_lookup))])
  if (length(bad_method) > 0) stop('Values in sex_method can only be: DNA, Mate DNA, Behaviour, Morphology, Plumage. Invalid values: ',
                                   paste(bad_method, collapse = ', '), call. = FALSE)
  dat$sex_method <- unname(method_lookup[tolower(dat$sex_method)])

  # sex_lab is required for DNA
  no_lab <- dat$sex_method == 'DNA' & is.na(dat$sex_lab)
  if (sum(no_lab) > 0) stop('sex_lab is required when sex_method is DNA. Missing for metal_band: ',
                            paste(dat$metal_band[no_lab], collapse = ', '), call. = FALSE)

  # Keep one row per bird, using the best method
  method_rank <- c('DNA' = 1, 'Mate DNA' = 2, 'Morphology' = 3, 'Plumage' = 4, 'Behaviour' = 5)
  dup_bands <- unique(dat$metal_band[duplicated(dat$metal_band)])
  if (length(dup_bands) > 0) {
    dat$rank <- method_rank[dat$sex_method]
    dat <- dat[order(dat$metal_band, dat$rank), , drop = FALSE]

    for (b in dup_bands) {
      temp <- dat[dat$metal_band == b, , drop = FALSE]
      best <- temp[temp$rank == min(temp$rank), , drop = FALSE]
      if (length(unique(best$sex)) > 1) stop('metal_band ', b, ' has conflicting sex values for sex_method ', best$sex_method[1],
                                             '. Fix this in your data before formatting.', call. = FALSE)
    }

    message('Some metal bands appeared more than once, and the row with the best sex_method was kept (metal_band: ',
            paste(dup_bands, collapse = ', '), ').')

    dat <- dat[!duplicated(dat$metal_band), , drop = FALSE]
    dat$rank <- NULL
  }

  rownames(dat) <- NULL
  return(dat)
}

# ---------------------------------------------------------------------------------------------------------------
#' Find mates of DNA-sexed birds in the deployment data
#'
#' @description
#' When both members of a pair were tracked in the same year, a bird sexed by DNA tells us the sex of its mate.
#' This function compares the deployment data with the sexing data to find these cases. It looks for birds sexed by DNA
#' that were deployed at the same nest, site, subsite and species in the same year as another bird,
#' and proposes that other bird as a mate of the opposite sex.
#'
#' \strong{CAUTION: use Mate DNA with care.}
#' \itemize{
#'   \item \strong{Only use it for established monitoring plots}, such as Coats West, where nest site IDs are well documented.
#'   \item \strong{Only someone familiar with the field sites should use this function}, because each proposal needs their judgement.
#'   \item \strong{False matches can appear} when a generic plot or area name was entered as the nest site. The function matches
#'   birds by the text in the nest field, so two birds with the same nest value are not necessarily a pair.
#'   \item \strong{Only assign sex by Mate DNA when you are confident that both members of the pair were tagged in the same year.}
#' }
#'
#' @param deployments A data frame with deployment data in the format of \code{formatDeployments()}, for example an export of
#' the \code{deployments} table of the lab biologging database.
#' @param sex A data frame with sexing data in the format of \code{formatSex()}, for example an export of the \code{sex} table
#' of the lab biologging database.
#'
#' @details
#' Only birds with sex_method DNA are used as the known partner. Birds sexed by any other method, including Mate DNA,
#' are not used to propose mates.
#'
#' Deployments are matched when they have the same species, site, subsite, nest and year. Subsite is included because nest IDs
#' can repeat between subsites; deployments with no subsite match other deployments at the same site with no subsite.
#' Deployments with a missing nest are skipped. The year comes from time_released.
#'
#' Check each proposal before using it. A nest with more than one other band in the same year (\code{n_candidates > 1})
#' cannot be resolved by this function, for example when a bird was replaced by a new mate during the season.
#' A \code{conflict} means the proposed mate is already in the sex table with the same sex as its partner,
#' which often points to an error in a nest ID or band number. If both members of a pair were sexed by DNA,
#' each is proposed as the mate of the other.
#'
#' A warning is given when a band is proposed as both sexes, for example as the male mate of one DNA-sexed bird and the
#' female mate of another, in different nests or years. This points to an error in a nest ID, band number or DNA result,
#' and these birds should be investigated before any of their rows are used. \code{formatSex()} will stop if both rows are passed to it.
#'
#' The first five columns of the output match the \code{sex} table, so after review the rows you keep can be passed
#' to \code{formatSex()}, which ignores the other columns.
#'
#' @seealso \code{\link{formatDeployments}} and \code{\link{formatSex}} for the formats of the input tables.
#'
#' @family sex functions
#'
#' @return A data frame with one row per proposed mate and the columns:
#' \describe{
#'   \item{metal_band}{The band of the proposed mate.}
#'   \item{species}{Species of the proposed mate.}
#'   \item{sex}{Proposed sex of the mate, the opposite of its DNA-sexed partner.}
#'   \item{sex_method}{Always \code{Mate DNA}.}
#'   \item{sex_lab}{Always NA.}
#'   \item{site, subsite, nest, year}{Where and when the pair was deployed.}
#'   \item{mate_of}{The band of the DNA-sexed partner.}
#'   \item{n_candidates}{The number of other bands at the same nest in the same year. More than 1 means the pairing is ambiguous.}
#'   \item{current_sex, current_method}{The sex and sex_method of the proposed mate if it is already in the sex table, otherwise NA.}
#'   \item{status}{\code{new} if the mate is not in the sex table, \code{agrees} if it is already sexed as the proposed sex,
#'   \code{conflict} if it is sexed as the same sex as its partner.}
#' }
#'
#' @examples
#' # the columns of formatDeployments() output that findMates() uses
#' deployments <- data.frame(species = 'TBMU',
#'                           metal_band = c(123456789L, 123456790L, 123456791L, 123456792L),
#'                           site = 'Coats',
#'                           subsite = NA,
#'                           nest = c('N1', 'N1', 'N2', 'N2'),
#'                           time_released = as.POSIXct(c('2023-07-10 10:00', '2023-07-12 09:00',
#'                                                        '2023-07-10 11:00', '2024-07-11 08:00'), tz = 'UTC'))
#'
#' sex <- data.frame(metal_band = c(123456789L, 123456791L),
#'                   species = 'TBMU',
#'                   sex = c('M', 'F'),
#'                   sex_method = 'DNA',
#'                   sex_lab = 'Lab A')
#'
#' # 123456790 is proposed as a female mate of 123456789.
#' # 123456792 is not proposed, because it was at nest N2 in a different year.
#' mates <- findMates(deployments, sex)
#' mates
#'
#' # after review, format the new birds for the database
#' formatSex(mates[mates$status == 'new', ])
#'
#' @export

findMates <- function(deployments, sex) {

  deployments <- as.data.frame(deployments)
  sex <- as.data.frame(sex)

  match_cols <- c('species', 'site', 'subsite', 'nest', 'year')

  # One row per bird per nest and year, skipping deployments without a nest
  dep <- deployments[!is.na(deployments$nest), c('metal_band', 'species', 'site', 'subsite', 'nest', 'time_released'), drop = FALSE]
  dep$year <- as.integer(format(dep$time_released, '%Y'))
  dep$key <- do.call(paste, c(dep[match_cols], sep = '|'))
  dep <- dep[!duplicated(dep[, c('key', 'metal_band')]), , drop = FALSE]

  # Birds sexed by DNA are the known partners
  dna <- sex[sex$sex_method == 'DNA', , drop = FALSE]

  # Pair each DNA-sexed deployment with the other bands at the same nest and year
  known <- dep[dep$metal_band %in% dna$metal_band, c('key', 'metal_band'), drop = FALSE]
  names(known)[2] <- 'mate_of'
  pairs <- merge(known, dep, by = 'key')
  pairs <- pairs[pairs$metal_band != pairs$mate_of, , drop = FALSE]

  # species is already in the sex table columns, so it is not repeated with the matching columns
  out_cols <- c('metal_band', 'species', 'sex', 'sex_method', 'sex_lab', setdiff(match_cols, 'species'),
                'mate_of', 'n_candidates', 'current_sex', 'current_method', 'status')

  if (nrow(pairs) == 0) {
    message('No possible mates found.')
    out <- as.data.frame(stats::setNames(replicate(length(out_cols), logical(0), simplify = FALSE), out_cols))
    return(out)
  }

  pairs$n_candidates <- stats::ave(pairs$metal_band, pairs$key, pairs$mate_of, FUN = length)

  partner_sex <- dna$sex[match(pairs$mate_of, dna$metal_band)]
  pairs$sex <- ifelse(partner_sex == 'M', 'F', 'M')
  pairs$sex_method <- 'Mate DNA'
  pairs$sex_lab <- NA_character_

  idx <- match(pairs$metal_band, sex$metal_band)
  pairs$current_sex <- sex$sex[idx]
  pairs$current_method <- sex$sex_method[idx]
  pairs$status <- ifelse(is.na(pairs$current_sex), 'new',
                         ifelse(pairs$current_sex == pairs$sex, 'agrees', 'conflict'))

  n_ambiguous <- length(unique(pairs$key[pairs$n_candidates > 1]))

  out <- pairs[, out_cols]
  out <- out[order(out$species, out$site, out$year, out$nest, out$mate_of), , drop = FALSE]
  rownames(out) <- NULL

  message(sum(out$status == 'new'), ' new, ', sum(out$status == 'agrees'), ' agree, ',
          sum(out$status == 'conflict'), ' conflict. ',
          n_ambiguous, ' nest(s) with more than one candidate.')

  # Bands proposed as both sexes, because their DNA-sexed partners have the same sex
  n_sexes <- tapply(out$sex, out$metal_band, function(x) length(unique(x)))
  both_sexes <- names(n_sexes)[n_sexes > 1]
  if (length(both_sexes) > 0) {
    details <- vapply(both_sexes, function(b) {
      temp <- out[out$metal_band == b, , drop = FALSE]
      paste0(b, ' (', paste0(temp$sex, ' as mate of ', temp$mate_of, ' in ', temp$year, collapse = '; '), ')')
    }, character(1))
    warning('Band(s) proposed as both sexes, which points to an error in a nest ID, band number or DNA result. Investigate before using: ',
            paste(details, collapse = ', '), call. = FALSE)
  }

  return(out)
}

# ---------------------------------------------------------------------------------------------------------------
#' Compare new sexing results with the sex table
#'
#' @description
#' Compares new sexing results with the existing \code{sex} table of the lab biologging database before the database is changed.
#' Each new bird is sorted into one of four groups: birds to append, birds whose method is upgraded, conflicts that need
#' a decision, and birds that need no change. The result is used by \code{updateSex()} to change the database.
#' This function does not change the database.
#'
#' @param new A data frame with the new sexing results in the format of \code{formatSex()}.
#' @param existing A data frame with the current \code{sex} table, for example from \code{DBI::dbReadTable(con, 'sex')}.
#'
#' @details
#' Methods are ranked DNA > Mate DNA > Morphology > Plumage > Behaviour.
#'
#' Conflicts are birds where the new sex differs from the existing sex, whichever method ranks higher. The \code{suggested} column
#' gives the record with the higher-ranked method (\code{new} or \code{old}), and is NA when both methods rank the same.
#' The \code{decision} column always starts as NA. Fill it with \code{new} (replace the existing sex, method and lab with the new
#' result) or \code{old} (keep the existing record) for every conflict before running \code{updateSex()}.
#'
#' A warning is given when a bird that was sexed by DNA in the table has a conflicting new result. Mates of these birds may have
#' been sexed from them by Mate DNA, and should be investigated (see \code{findMates()}).
#'
#' A warning is also given when a band has a different species in the new results than in the table. These birds are still
#' sorted into the groups above, so check them before updating.
#'
#' @seealso \code{\link{formatSex}} to format the new results, \code{\link{updateSex}} to apply the changes to the database.
#'
#' @family sex functions
#'
#' @return A list with four data frames:
#' \describe{
#'   \item{append}{New birds that are not in the table, in the format of the \code{sex} table.}
#'   \item{upgrade}{Birds with the same sex and a higher-ranked new method. Columns metal_band, species, sex, sex_method and sex_lab
#'   hold the new record, and old_sex_method and old_sex_lab the existing one. Only sex_method and sex_lab are updated.}
#'   \item{conflicts}{Birds with a different sex. Columns metal_band, species, old_sex, old_sex_method, old_sex_lab,
#'   new_sex, new_sex_method, new_sex_lab, suggested and decision.}
#'   \item{no_change}{Birds with the same sex and the same or a lower-ranked new method. Columns metal_band, species, sex,
#'   sex_method and sex_lab hold the existing record, and new_sex_method and new_sex_lab the new one.}
#' }
#'
#' @examples
#' existing <- data.frame(metal_band = c(100000001L, 100000002L, 100000003L, 100000004L),
#'                        species = 'TBMU',
#'                        sex = c('M', 'F', 'M', 'F'),
#'                        sex_method = c('Plumage', 'DNA', 'Behaviour', 'DNA'),
#'                        sex_lab = c(NA, 'Lab A', NA, 'Lab A'))
#'
#' new <- data.frame(metal_band = c(100000001L, 100000002L, 100000003L, 100000005L),
#'                   species = 'TBMU',
#'                   sex = c('M', 'F', 'F', 'M'),
#'                   sex_method = 'DNA',
#'                   sex_lab = 'Lab B')
#'
#' comparison <- compareSex(new, existing)
#' comparison$conflicts
#'
#' # decide each conflict before running updateSex()
#' comparison$conflicts$decision <- 'new'
#'
#' @export

compareSex <- function(new, existing) {

  new <- as.data.frame(new)
  existing <- as.data.frame(existing)

  cols <- c('metal_band', 'species', 'sex', 'sex_method', 'sex_lab')
  method_rank <- c('DNA' = 1, 'Mate DNA' = 2, 'Morphology' = 3, 'Plumage' = 4, 'Behaviour' = 5)

  in_table <- new$metal_band %in% existing$metal_band
  append <- new[!in_table, cols, drop = FALSE]

  # Birds in both tables, with the new and existing records side by side
  both <- merge(new[in_table, cols, drop = FALSE], existing[, cols, drop = FALSE],
                by = 'metal_band', suffixes = c('_new', '_old'))
  rank_new <- unname(method_rank[both$sex_method_new])
  rank_old <- unname(method_rank[both$sex_method_old])
  same_sex <- both$sex_new == both$sex_old

  diff_species <- both$metal_band[both$species_new != both$species_old]
  if (length(diff_species) > 0) warning('Species differs between the new results and the table for metal_band: ',
                                        paste(diff_species, collapse = ', '), '. Check these birds before updating.', call. = FALSE)

  up <- both[same_sex & rank_new < rank_old, , drop = FALSE]
  upgrade <- data.frame(metal_band = up$metal_band, species = up$species_old, sex = up$sex_new,
                        sex_method = up$sex_method_new, sex_lab = up$sex_lab_new,
                        old_sex_method = up$sex_method_old, old_sex_lab = up$sex_lab_old)

  nc <- both[same_sex & rank_new >= rank_old, , drop = FALSE]
  no_change <- data.frame(metal_band = nc$metal_band, species = nc$species_old, sex = nc$sex_old,
                          sex_method = nc$sex_method_old, sex_lab = nc$sex_lab_old,
                          new_sex_method = nc$sex_method_new, new_sex_lab = nc$sex_lab_new)

  cf <- both[!same_sex, , drop = FALSE]
  cf_new <- rank_new[!same_sex]
  cf_old <- rank_old[!same_sex]
  conflicts <- data.frame(metal_band = cf$metal_band, species = cf$species_old,
                          old_sex = cf$sex_old, old_sex_method = cf$sex_method_old, old_sex_lab = cf$sex_lab_old,
                          new_sex = cf$sex_new, new_sex_method = cf$sex_method_new, new_sex_lab = cf$sex_lab_new,
                          suggested = ifelse(cf_new < cf_old, 'new', ifelse(cf_new > cf_old, 'old', NA_character_)),
                          decision = rep(NA_character_, nrow(cf)))

  dna_conflicts <- conflicts$metal_band[conflicts$old_sex_method == 'DNA']
  if (length(dna_conflicts) > 0) warning('Conflicting sex for bird(s) already sexed by DNA (metal_band: ',
                                         paste(dna_conflicts, collapse = ', '),
                                         '). Mates of these birds sexed by Mate DNA may also be wrong and should be investigated.', call. = FALSE)

  message(nrow(append), ' to append, ', nrow(upgrade), ' to upgrade, ', nrow(conflicts), ' conflict(s) to decide, ',
          nrow(no_change), ' with no change.')

  out <- list(append = append, upgrade = upgrade, conflicts = conflicts, no_change = no_change)
  for (i in seq_along(out)) rownames(out[[i]]) <- NULL
  return(out)
}

# ---------------------------------------------------------------------------------------------------------------
#' Apply sexing changes to the sex table
#'
#' @description
#' Applies the result of \code{compareSex()} to the \code{sex} table of the lab biologging database, after every conflict has
#' a decision. It updates the method of upgraded birds, updates the conflicts you decided in favour of the new result,
#' and appends the new birds. All changes are made in a single transaction: if any step fails, none of the changes are kept.
#'
#' @param con A DBI connection to the database, opened with write access (for example
#' \code{DBI::dbConnect(duckdb::duckdb(), 'biologging-db.duckdb')}).
#' @param comparison The list returned by \code{compareSex()}, with the \code{decision} column of \code{conflicts} filled in.
#'
#' @details
#' Each conflict must have a decision of \code{new} or \code{old}, or the function stops before changing anything.
#' \itemize{
#'   \item \code{upgrade}: sex_method and sex_lab are replaced with the new values.
#'   \item \code{conflicts} with decision \code{new}: sex, sex_method and sex_lab are replaced with the new values.
#'   \item \code{conflicts} with decision \code{old}: not changed.
#'   \item \code{append}: added to the table.
#'   \item \code{no_change}: not changed.
#' }
#'
#' Run \code{compareSex()} on a fresh copy of the table just before updating. If a bird in \code{append} was added to the table
#' since the comparison, the append fails and no changes are kept.
#'
#' This function needs the DBI package.
#'
#' @seealso \code{\link{compareSex}} to prepare the changes.
#'
#' @family sex functions
#'
#' @return Invisibly, a named vector with the number of rows upgraded, updated from conflicts, and appended.
#'
#' @examples
#' \dontrun{
#' con <- DBI::dbConnect(duckdb::duckdb(), 'biologging-db.duckdb')
#' comparison <- compareSex(formatSex(new_results), DBI::dbReadTable(con, 'sex'))
#' comparison$conflicts            # review the conflicts
#' comparison$conflicts$decision <- c('new', 'old')
#' updateSex(con, comparison)
#' DBI::dbDisconnect(con, shutdown = TRUE)
#' }
#'
#' @export

updateSex <- function(con, comparison) {

  if (!requireNamespace('DBI', quietly = TRUE)) stop('updateSex() needs the DBI package. Install it with install.packages("DBI").', call. = FALSE)

  needed <- c('append', 'upgrade', 'conflicts')
  if (!is.list(comparison) || !all(needed %in% names(comparison))) stop('comparison must be the list returned by compareSex()', call. = FALSE)

  conf <- comparison$conflicts
  undecided <- conf$metal_band[is.na(conf$decision) | !(conf$decision %in% c('new', 'old'))]
  if (length(undecided) > 0) stop('Every conflict needs a decision of "new" or "old". Missing or invalid for metal_band: ',
                                  paste(undecided, collapse = ', '), call. = FALSE)

  up <- comparison$upgrade
  conf_new <- conf[conf$decision == 'new', , drop = FALSE]
  add <- comparison$append[, c('metal_band', 'species', 'sex', 'sex_method', 'sex_lab'), drop = FALSE]
  add$sex_lab <- as.character(add$sex_lab)

  DBI::dbWithTransaction(con, {
    if (nrow(up) > 0) {
      DBI::dbExecute(con, 'UPDATE sex SET sex_method = ?, sex_lab = ? WHERE metal_band = ?',
                     params = list(up$sex_method, as.character(up$sex_lab), up$metal_band))
    }
    if (nrow(conf_new) > 0) {
      DBI::dbExecute(con, 'UPDATE sex SET sex = ?, sex_method = ?, sex_lab = ? WHERE metal_band = ?',
                     params = list(conf_new$new_sex, conf_new$new_sex_method, as.character(conf_new$new_sex_lab), conf_new$metal_band))
    }
    if (nrow(add) > 0) DBI::dbAppendTable(con, 'sex', add)
  })

  counts <- c(upgraded = nrow(up), conflicts_updated = nrow(conf_new), appended = nrow(add))
  message(counts['upgraded'], ' upgraded, ', counts['conflicts_updated'], ' updated from conflicts, ', counts['appended'], ' appended.')
  invisible(counts)
}
