# Download data from the Environmental Data Initiative (EDI)
#
# Since 30 July 2026 EDI only allows downloads with a (free) personal access key.
# One-time setup:
#   1. Sign in at https://auth.edirepository.org, open the profile menu (top right) > Access Keys > New Key.
#   2. In R, run file.edit('~/.Renviron') and add this line, then save and restart R:
#        EDI_API_KEY=your_key_here
# The key gives full access to your EDI profile. Never write it in a script or commit it to GitHub.
#
# Each file is saved in Data/met the first time, and that copy is used from then on.
# To download a file again, delete it from Data/met.

getEDI <- function(package, entity, name, folder = 'Data/met') {
  file <- file.path(folder, paste0(name, '.csv'))
  if (file.exists(file)) {
    message('Using saved copy: ', file)
    return(file)
  }

  id <- strsplit(package, '.', fixed = TRUE)[[1]] # e.g. knb-lter-mcm, 7010, 19
  page <- paste0('https://portal.edirepository.org/nis/mapbrowse?packageid=', package)
  byhand <- paste0('\nOr download the file in a browser from ', page, '\nand save it as ', file)

  key <- trimws(Sys.getenv('EDI_API_KEY'))
  if (key == '') {
    stop('No EDI access key found. See the setup steps at the top of R/0_GetEDI.R.', byhand, call. = FALSE)
  }

  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  url <- paste('https://pasta.lternet.edu/package/data/eml', id[1], id[2], id[3], entity, sep = '/')
  part <- paste0(file, '.part') # only becomes the real file once it is complete
  on.exit(unlink(part), add = TRUE)

  message('Downloading ', name, ' from EDI (', package, '). These files are large, so this can take a while.')
  response <- tryCatch(
    httr::GET(url, query = list(key = key), httr::write_disk(part, overwrite = TRUE), httr::timeout(3600)),
    # Leave the key out of any error message
    error = function(e) stop('Could not download ', name, ': ',
                             gsub(key, '<key>', conditionMessage(e), fixed = TRUE), byhand, call. = FALSE))

  status <- httr::status_code(response)
  if (status %in% c(401, 403)) {
    stop('EDI did not accept the access key (error ', status, '). Check that EDI_API_KEY is right and has not expired.',
         byhand, call. = FALSE)
  }
  if (status != 200) stop('EDI returned error ', status, ' for ', name, '.', byhand, call. = FALSE)
  if (!grepl('date_time', readLines(part, n = 1, warn = FALSE), fixed = TRUE)) {
    stop('The file EDI sent for ', name, ' is not the expected table.', byhand, call. = FALSE)
  }

  file.rename(part, file)
  return(file)
}
