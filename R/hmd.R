
## User-visible ---------------------------------------------------------------

## HAS_TESTS
#' Obtain Coefficients from Scaled SVD of HMD Data
#'
#' Obtain time series of coefficients from a
#' scaled SVD of data from the
#' [Human Mortality Database](https://www.mortality.org/Data/ZippedDataFiles).
#' The coefficients are a 
#' scaled version of the \eqn{U} matrix
#' from the SVD.
#'
#' @section Truncation and transformation:
#'
#' Rates that are not strictly positive are shifted to the
#' smallest strictly positive finite rate in the same matrix,
#' using [poputils::trim_0()], and then log-transformed.
#'
#' @param zipfile The name of a zipped file downloaded
#' from the Human Mortality Database.
#' A path name that is handled by [utils::unzip()].
#' @param n_comp Number of SVD components
#' to include in result. Default is `5`.
#' @param date Date on which data produced.
#' Choices are `"2025-09-25"`, `"2024-02-26"`.
#' (Class is character, not Date.)
#' @param year_min Only include data for
#' `year_min` onwards. Ignored if
#' `year_min` is `NULL` (the default).
#'
#' @returns A tibble
#'
#' @seealso
#' - [data_ssvd_hmd()] Put data
#'   from the Human Mortality Database
#'   into the format required by
#'   the `ssvd()` function in \pkg{bage}
#' - [tidy_hmd()] Format data from the
#'   Human Mortality Database into
#'   a tidy data frame
#'
#' @examples
#' zipfile <- system.file("extdata", "hmd_statistics_20250925_subset.zip",
#'                        package = "bssvd")
#' coef_hmd(zipfile)
#' @export
coef_hmd <- function(zipfile,
                     n_comp = 5,
                     date = c("2025-09-25",
                              "2024-02-26"),
                     year_min = NULL) {
  check_n(n = n_comp,
          nm_n = "n_comp",
          min = 3L,
          max = 10L,
          divisible_by = 1L)
  n_comp <- as.integer(n_comp)
  date <- match.arg(date)
  check_year_min(year_min)
  data <- hmd_unzip(zipfile = zipfile,
                    date = date)
  data <- hmd_tidy_data(data = data,
                        year_min = year_min)
  hmd_calculate_coef(data = data,
                     n_comp = n_comp)
}


## HAS_TESTS
#' Prepare Data from Human Mortality Database
#'
#' Process data on age-specific mortality rates
#' from a zipped file downloaded from the
#' [Human Mortality Database](https://www.mortality.org/Data/ZippedDataFiles)
#' so that it is ready to created a scaled SVD.
#'
#' @section Usage:
#' **Step 1: Download data**
#'
#' Register or log in at the Human Mortality Database, and go to page
#' [Downloading the HMD in zipped data files](https://www.mortality.org/Data/ZippedDataFiles).
#' Go to the "Previous Versions" table at the bottom of the page, and
#' download a file from the "Statistics" column, eg file
#'
#' https://www.mortality.org/File/Download/hmd.v6/zip/all_hmd/hmd_statistics_20240226.zip
#'
#' **Step 2: Call function `data_ssvd_hmd()`**
#'
#' Put the file into the working directory, and supply the name of the file
#' to function `data_ssvd_hmd()`, eg
#' ```
#' hmd_data <- data_ssvd_hmd("hmd_statistcs_20240226")
#' ```
#' @inheritSection coef_hmd Truncation and transformation
#'
#' @inheritParams coef_hmd
#'
#' @section Scaled SVD columns:
#'
#' The tibble has one row for each age classification
#' and decomposition. [bage::ssvd()] also requires a
#' `version` column, which the caller supplies.
#' The columns created here are:
#'
#' - `type`. `"total"`, `"joint"`, or `"indep"`.
#'   `"total"` pools the sexes, `"joint"` stacks
#'   them in one decomposition, and `"indep"` uses
#'   a separate decomposition for each sex.
#'   Functions for databases without a sex
#'   classification return `"total"` only.
#' - `labels_age`. Age labels for the rows of
#'   `matrix` and the elements of each vector
#'   in `offset`.
#' - `labels_sexgender`. Sex or gender labels
#'   for those rows, or `NULL` when `type`
#'   is `"total"`.
#' - `matrix`. Scaled components. Each matrix
#'   has `n_comp` columns when `type` is
#'   `"total"` or `"joint"`, and `2 * n_comp`
#'   columns when `type` is `"indep"`.
#' - `offset`. A list of length `n_comp`,
#'   including when `type` is `"indep"`.
#'   Element `r` is the offset for the first
#'   `r` components. When `type` is `"indep"`,
#'   that element concatenates the female
#'   offset and then the male offset.
#'   Each vector is named with the rownames
#'   of the corresponding matrix.
#'
#' @returns A tibble with the columns in
#' Section "Scaled SVD columns".
#'
#' @seealso
#' - [coef_hfd()] Obtain time series
#'   of SVD coefficients
#'   for Human Mortality Database data
#' - [tidy_hmd()] Format data from the
#'   Human Mortality Database into
#'   a tidy data frame
#' 
#' @examples
#' zipfile <- system.file("extdata", "hmd_statistics_20250925_subset.zip",
#'                        package = "bssvd")
#' data <- data_ssvd_hmd(zipfile)
#' data
#' @export
data_ssvd_hmd <- function(zipfile,
                          n_comp = 5,
                          date = c("2025-09-25",
                                   "2024-02-26"),
                          year_min = NULL) {
  poputils::check_n(n = n_comp,
                    nm_n = "n_comp",
                    min = 3L,
                    max = 10L,
                    divisible_by = NULL)
  n_comp <- as.integer(n_comp)
  date <- match.arg(date)
  check_year_min(year_min)
  cli::cli_progress_message("Unzipping file...")
  data <- hmd_unzip(zipfile = zipfile, date = date)
  cli::cli_progress_message("Tidying data...")
  data <- hmd_tidy_data(data = data, year_min = year_min)
  cli::cli_progress_message("Creating five-year age groups...")
  data <- hmd_add_age_five(data)
  cli::cli_progress_message("Assembling datasets for alternative open age groups...")
  data <- hmd_vary_age_open(data)
  cli::cli_progress_message("Carrying out SVD for 'total'...")
  total <- hmd_total(data, n_comp = n_comp)
  cli::cli_progress_message("Carrying out SVD for 'indep'...")
  indep <- hmd_indep(data, n_comp = n_comp)
  cli::cli_progress_message("Carrying out SVD for 'joint'...")
  joint <- hmd_joint(data, n_comp = n_comp)
  cli::cli_progress_message("Combining results...")
  data <- vctrs::vec_rbind(total, indep, joint)
  data <- tibble::as_tibble(data)
  data
}


## HAS_TESTS
#' Tidy HMD Age-Specific Mortality Data
#'
#' Put data on age-specific mortality rates
#' from a zipped file downloaded from the
#' [Human Mortality Database](https://www.mortality.org/Data/ZippedDataFiles)
#' into a tidy data frame.
#'
#' @inheritParams coef_hmd
#'
#' @returns A tibble
#'
#' @seealso
#' - [data_ssvd_hmd()] Put data
#'   from the Human Mortality Database
#'   into the format required by
#'   the `ssvd()` function in \pkg{bage}
#' - [coef_hmd()] Obtain time series
#'   of SVD coefficients
#'   for Human Mortality Database data
#'
#' @examples
#' zipfile <- system.file("extdata", "hmd_statistics_20250925_subset.zip",
#'                        package = "bssvd")
#' tidy_hmd(zipfile)
#' tidy_hmd(zipfile,
#'          date = "2025-09-25",
#'          year_min = 1950)
#' @export
tidy_hmd <- function(zipfile,
                     date = c("2025-09-25",
                              "2024-02-26"),
                     year_min = NULL) {
  date <- match.arg(date)
  if (!is.null(year_min))
    check_n(n = year_min,
            nm_n = "year_min",
            min = 0L,
            max = 3000L,
            divisible_by = 1L)
  data <- hmd_unzip(zipfile = zipfile, date = date)
  data <- hmd_tidy_data(data = data, year_min = year_min)
  data <- tibble::tibble(data)
  data
}



## Internal -------------------------------------------------------------------


## HAS_TESTS
#' Create Age Group "five" and Add to 'data'
#'
#' Create age group "five" by combining
#' age groups 0 and 1-4 in "lt"
#'
#' @param data A data frame
#'
#' @returns Modifed version of 'data'
#'
#' @noRd
hmd_add_age_five <- function(data) {
  five <- data[data$type_age == "lt", ]
  five$type_age <- "five"
  is_04 <- five$age %in% c("0", "1-4")
  five_04 <- five[is_04, ]
  five_5pl <- five[!is_04, ]
  five_04$age <- "0-4"
  five_04 <- hmd_aggregate_mx_Lx(five_04)
  five <- vctrs::vec_rbind(five_04, five_5pl)
  vctrs::vec_rbind(data, five)
}


## HAS_TESTS
#' Take Weighted Mean of 'mx' and Add Up 'Lx'
#'
#' Aggregation happens within categories
#' defined by non-mx, non-Lx variables.
#'
#' Case where Lx all 0 or all NA dealt with.
#'
#' @param data A data frame that includes
#' columns 'mx' and 'Lx'
#'
#' @returns A data frame
#'
#' @noRd
hmd_aggregate_mx_Lx <- function(data) {
  nms <- names(data)
  nms_x <- c("mx", "Lx")
  nms_by <- setdiff(nms, nms_x)
  data <- vctrs::vec_split(x = data[nms_x], by = data[nms_by])
  Lx <- vapply(data$val, function(x) sum(x$Lx), 0)
  mx <- double(length = length(Lx))
  is_pos <- Lx > 0
  mx[is_pos] <- vapply(data$val[is_pos],
                       function(x) stats::weighted.mean(x = x$mx, w = x$Lx), 0)
  mx[!is_pos] <- vapply(data$val[!is_pos], function(x) mean(x$mx), 0)
  vctrs::vec_cbind(data$key, mx = mx, Lx = Lx)
}


## HAS_TESTS
#' Obtain the Scaled 'U' Matrix From an SVD of HMD Data
#'
#' @param data A data frame, typically produced by 'hmd_tidy'.
#' @param n_comp Number of components.
#'
#' @returns A tibble
#' 
#' @noRd
hmd_calculate_coef <- function(data, n_comp) {
  data <- data[data$type_age == "single", , drop = FALSE]
  names(data)[match("mx", names(data))] <- "value"
  calculate_coef_sex(data = data,
                     n_comp = n_comp,
                     transform = "log")
}


## HAS_TESTS
#' Prepare Inputs for "indep" Type, ie Female and Male Modelled Separately
#'
#' @param data A data frame
#' @param n_comp Number of components
#'
#' @returns A data frame
#'
#' @noRd
hmd_indep <- function(data, n_comp) {
  data <- data[data$sex != "Total", ]
  data <- vctrs::vec_split(x = data[c("age", "country", "time", "mx")],
                           by = data[c("type_age", "age_open", "sex")])
  format_age <- function(x) {
    x$age <- poputils::reformat_age(x$age)
    x <- x[order(x$age), ]
    x
  }
  data$val <- lapply(data$val, format_age)
  x <- lapply(data$val,
              poputils::to_matrix,
              rows = "age",
              cols = c("country", "time"),
              measure = "mx")
  l <- lapply(x,
              make_matrix_and_offset,
              transform = "log",
              n_comp = n_comp)
  matrix <- lapply(l, function(x) x$matrix)
  offset <- lapply(l, function(x) x$offset)
  n_age <- vapply(offset, function(g) length(g[[1L]]), 0L)
  labels_sexgender <- .mapply(rep.int,
                             dots = list(x = as.character(data$key$sex),
                                         times = n_age),
                             MoreArgs = list())
  labels_age <- lapply(offset, function(g) names(g[[1L]]))
  f <- data$key[c("type_age", "age_open")]
  matrix <- split(matrix, f = f)
  offset <- split(offset, f = f)
  matrix <- lapply(matrix, Matrix::.bdiag)
  concat_list <- function(x) do.call(c, x)
  offset <- lapply(offset, combine_offsets_indep)
  labels_sexgender <- split(labels_sexgender, f = f)
  labels_age <- split(labels_age, f = f)
  labels_sexgender <- lapply(labels_sexgender, concat_list)
  labels_age <- lapply(labels_age, concat_list)
  for (i in seq_along(offset)) {
    nms <- paste(labels_sexgender[[i]], labels_age[[i]], sep = ".")
    offset[[i]] <- lapply(offset[[i]], function(g) {
      names(g) <- nms
      g
    })
    rownames(matrix[[i]]) <- nms
  }
  ans <- tibble::tibble(type = "indep",
                 labels_age = labels_age,
                 labels_sexgender = labels_sexgender,
                 matrix = matrix,
                 offset = offset)
  ans[-1L] <- lapply(ans[-1L], unname)
  ans
}


## HAS_TESTS
#' Prepare Inputs for "joint" Type, ie Female and Male Modelled Jointly
#'
#' @param data A data frame
#' @param n_comp Number of SVD components
#' to include in result.
#'
#' @returns A data frame
#'
#' @noRd
hmd_joint <- function(data, n_comp) {
  data <- data[data$sex != "Total", ]
  data <- vctrs::vec_split(x = data[c("age", "sex", "country", "time", "mx")],
                           by = data[c("type_age", "age_open")])
  format_sexage <- function(x) {
    x$sex <- poputils::reformat_sex(x$sex)
    x$age <- poputils::reformat_age(x$age)
    x <- x[order(x$sex, x$age), ]
    x
  }
  data$val <- lapply(data$val, format_sexage)
  x <- lapply(data$val,
              poputils::to_matrix,
              rows = c("sex", "age"),
              cols = c("country", "time"),
              measure = "mx")
  l <- lapply(x,
              make_matrix_and_offset,
              transform = "log",
              n_comp = n_comp)
  matrix <- lapply(l, function(x) x$matrix)
  offset <- lapply(l, function(x) x$offset)
  rn <- lapply(matrix, rownames)
  p_rn <- "^(.*)\\.(.*)$"
  labels_age <- lapply(rn, function(x) sub(p_rn, "\\2", x))
  labels_sexgender <- lapply(rn, function(x) sub(p_rn, "\\1", x))
  tibble::tibble(type = "joint",
                 labels_age = labels_age,
                 labels_sexgender = labels_sexgender,
                 matrix = matrix,
                 offset = offset)
}


## HAS_TESTS
#' Tidy Raw HMD data
#'
#' Steps:
#' - rename "PopName" to "country"
#' - rename "Age" to "age"
#' - rename "Year" to "time"
#' - change levels for 'sex' variable to "Total", "Female", "Male"
#' - exclude any country-time combinations that have
#'   NAs for 'mx' or 'Lx'
#' - subset to time >= year_min, if year_min non-NULL
#'
#' @param data A data fame with raw HMD data
#'
#' @returns A cleaned data frame
#'
#' @noRd
hmd_tidy_data <- function(data, year_min) {
  i_pop <- match("PopName", names(data), nomatch = 0L)
  if (i_pop > 0L)
    names(data)[[i_pop]] <- "country"
  names(data)[[match("Age", names(data))]] <- "age"
  names(data)[[match("Year", names(data))]] <- "time"
  data$sex <- factor(data$sex,
                     levels = c("both", "female", "male"),
                     labels = c("Total", "Female", "Male"))
  data$type_age <- factor(data$type_age,
                          levels = c("1x1", "five", "5x1"), ## "5x1" splits 0-4
                          labels = c("single", "five", "lt"))
  has_na <- stats::aggregate(x = data.frame(has_na = is.na(data$mx) | is.na(data$Lx)),
                             by = data[c("country", "time", "type_age")],
                             FUN = any)
  data <- merge(x = data,
                y = has_na,
                by = c("country", "time", "type_age"),
                sort = FALSE)
  data <- data[!data$has_na, ]
  data <- data[-match("has_na", names(data))]
  if (!is.null(year_min))
    data <- data[data$time >= year_min, , drop = FALSE]
  data
}


## HAS_TESTS
#' Prepare Inputs for "total" Type, ie Female and Male Combined
#'
#' @param data A data frame
#' @param n_comp Number of SVD components
#' to include in result.
#'
#' @returns A data frame
#'
#' @noRd
hmd_total <- function(data, n_comp) {
  data <- data[data$sex == "Total", ]
  data <- vctrs::vec_split(x = data[c("age", "country", "time", "mx")],
                           by = data[c("type_age", "age_open")])
  format_age <- function(x) {
    x$age <- poputils::reformat_age(x$age)
    x <- x[order(x$age), ]
    x
  }
  data$val <- lapply(data$val, format_age)
  x <- lapply(data$val,
              poputils::to_matrix,
              rows = "age",
              cols = c("country", "time"),
              measure = "mx")
  l <- lapply(x,
              make_matrix_and_offset,
              transform = "log",
              n_comp = n_comp)
  matrix <- lapply(l, function(x) x$matrix)
  offset <- lapply(l, function(x) x$offset)
  labels_age <- lapply(matrix, rownames)
  tibble::tibble(type = "total",
                 labels_age = labels_age,
                 labels_sexgender = list(NULL),
                 matrix = matrix,
                 offset = offset)
}


## HAS_TESTS
#' Convert a Zipped HMD into a Combined Data Frame
#'
#' Zipped HMD file obtained from
#' https://www.mortality.org/Data/ZippedDataFiles
#' 
#' @param file Name of zipped HMD file
#' @param date Date on which
#' data published.
#'
#' @returns A tibble
#'
#' @noRd
hmd_unzip <- function(zipfile, date) {
  if (date == "2024-02-26")
    hmd_unzip_v1(zipfile)
  else if (date == "2025-09-25")
    hmd_unzip_v2(zipfile)
  else
    cli::cli_abort("Internal error: Invalid date")
}


## HAS_TESTS
#' Convert a Zipped HMD, 2024-02-26 version,
#' into a Combined Data Frame
#'
#' Zipped HMD file obtained from
#' https://www.mortality.org/Data/ZippedDataFiles
#' 
#' @param file Name of zipped HMD file
#'
#' @returns A tibble
#'
#' @noRd
hmd_unzip_v1 <- function(zipfile) {
  dirs <- c("lt_both/bltper_1x1",
            "lt_both/bltper_5x1",
            "lt_female/fltper_1x1",
            "lt_female/fltper_5x1",
            "lt_male/mltper_1x1",
            "lt_male/mltper_5x1")
  tmp_dir <- tempfile("hmd_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  utils::unzip(zipfile, exdir = tmp_dir)
  get_data <- function(dir) {
    country_code <- sub("([A-Z]+)\\..*", "\\1", list.files(dir))
    sex <- sub(".*lt_([a-z]+).*", "\\1", dir)
    type_age <- sub(".*ltper_([1x5]+).*", "\\1", dir)
    files <- list.files(dir, full.names = TRUE)
    ans <- lapply(files,
                  utils::read.table,
                  header = TRUE,
                  colClasses = c("integer",
                                 "character",
                                 "double",
                                 rep("NULL", 4L),
                                 "integer",
                                 rep("NULL", 2L)),
                  na.strings = ".",
                  skip = 1)
    add_nm <- function(x, nm) {
      x[["country"]] <- nm
      x <- x[c(length(x), seq_len(length(x) - 1L))]
      x
    }
    ans <- .mapply(add_nm,
                   dots = list(x = ans, nm = country_code),
                   MoreArgs = list())
    ans <- do.call(rbind, ans)
    ans$sex <- sex
    ans$type_age <- type_age
    ans
  }
  base_zipfile <- sub("\\.zip$", "", basename(zipfile))
  if (base_zipfile %in% dir(tmp_dir)) {
    dirs_unpacked <- file.path(tmp_dir, base_zipfile, dirs)
  }
  else if (all(c("lt_both", "lt_female", "lt_male") %in% dir(tmp_dir))) {
    dirs_unpacked <- file.path(tmp_dir, dirs)
  }
  else {
    cli::cli_abort(c("Did not get expected files when unzipped {.arg zipfile}.",
                     i = "Contents of temporary directory after unzipping: {.val {dir(tmp_dir)}}.",
                     i = "Value of {.arg zipfile}: {.file {zipfile}}."))
  }
  ans <- lapply(dirs_unpacked, get_data)
  ans <- do.call(rbind, ans)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  ans
}


## HAS_TESTS
#' Convert a Zipped HMD, 2025-09-25 version,
#' into a Combined Data Frame
#'
#' Zipped HMD file obtained from
#' https://www.mortality.org/Data/ZippedDataFiles
#' 
#' @param file Name of zipped HMD file
#'
#' @returns A tibble
#'
#' @noRd
hmd_unzip_v2 <- function(zipfile) {
  files <- c("lt_both/bltper_1x1/bltper_1x1.txt",
             "lt_both/bltper_5x1/bltper_5x1.txt",
             "lt_female/fltper_1x1/fltper_1x1.txt",
             "lt_female/fltper_5x1/fltper_5x1.txt",
             "lt_male/mltper_1x1/mltper_1x1.txt",
             "lt_male/mltper_5x1/mltper_5x1.txt")
  tmp_dir <- tempfile("hmd_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  utils::unzip(zipfile, exdir = tmp_dir)
  paths <- list.files(tmp_dir, full.names = TRUE, recursive = TRUE)
  p <- paste(files, collapse = "|")
  paths <- grep(p, paths, value = TRUE)
  get_data <- function(path) {
    sex <- sub(".*lt_([a-z]+).*", "\\1", path)
    type_age <- sub(".*ltper_([1x5]+).*", "\\1", path)
    ans <- utils::read.table(path,
                             header = TRUE,
                             colClasses = c("character",
                                            "integer",
                                            "character",
                                            "double",
                                            rep("NULL", 4L),
                                            "integer",
                                            rep("NULL", 2L)),
                             na.strings = ".",
                             skip = 2L)
    ans$sex <- sex
    ans$type_age <- type_age
    ans
  }
  ans <- lapply(paths, get_data)
  ans <- do.call(rbind, ans)
  ans
}


## HAS_TESTS
#' Create Multiple Versions of Data, Each with Different
#' Open Age Group
#'
#' @param data A data frame
#'
#' @returns A data frame
#'
#' @noRd
hmd_vary_age_open <- function(data) {
  data <- vctrs::vec_split(data, data["type_age"])
  ans <- lapply(data$val, hmd_vary_age_open_type_age)
  ans <- vctrs::vec_rbind(!!!ans)
  ans
}


## HAS_TESTS
#' Create Multiple Versions of Data, Each with Different
#' Open Age Group - For a Single Value of 'type_age'
#'
#' @param x A data frame
#'
#' @returns A data frame
#'
#' @noRd
hmd_vary_age_open_type_age <- function(x) {
  age_open <- seq.int(from = 60L, to = 110L, by = 5L)
  make_data_age_open <- function(age_open, X) {
    X$age <- as.character(X$age)
    X$age <- poputils::set_age_open(X$age, lower = age_open)
    X <- hmd_aggregate_mx_Lx(X)
    X$age_open <- age_open
    X
  }
  ans <- lapply(age_open, function(a) make_data_age_open(a, X = x))
  ans <- vctrs::vec_rbind(!!!ans)
  ans
}
