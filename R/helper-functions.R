
## User-visible ---------------------------------------------------------------

## HAS_TESTS
#' Create Components Needed by a Scaled SVD Object
#'
#' Use the [Singular Value Decomposition][base::svd()]
#' (SVD) to construct a parsimonious representation
#' of a set of rates, probabilities, means, or
#' other values. The construction proceeds as follows:
#' - shift any values outside the permitted range;
#' - transform values in matrix `x` (eg take logs);
#' - carry out a SVD on the transformed version of `x`; and
#' - centre and scale the results from the SVD to produce
#' matrix `matrix` and list `offset`.
#'
#' Let \eqn{r} be a number of components between 1 and `n_comp`.
#' If
#' - \eqn{X} is the matrix of transformed values of `x`,
#' - \eqn{F} is the first \eqn{r} columns of `matrix`,
#' - \eqn{g} is element \eqn{r} of `offset`, and
#' - \eqn{\alpha} is a vector of \eqn{r} standard normal variates,
#'
#' and
#'
#' \deqn{\beta = F \alpha + g}
#'
#' then \eqn{\beta} should look like a randomly-selected
#' column from \eqn{X}.
#'
#' Matrix `x` typically has age along the rows,
#' and some combination of classification variables,
#' such as country and time, along the columns.
#' One exception is when the SVD is used to capture
#' the relationship between female and male rates,
#' in which case rows are formed by interacting
#' sex and age. See below for an example.
#'
#' When `transform` is `"log"` or `"logit"`,
#' `make_matrix_and_offset()` converts any
#' values in `x` that are less than `eps` to
#' values greater than or equal to `eps` before
#' transforming. The converted value is based on
#' on a main effects model.
#' 
#' When `transform` is `"logit"`,
#' `make_matrix_and_offset() converts any
#' values greater than `1-eps` to `1-eps`
#' before transforming. The converted value
#' is based on main effects model.
#'
#' @param x A matrix with value such as rates,
#' probabilities, or means.
#' @param transform `"log"`, `"logit"`, or `"none"`.
#' @param n_comp Number of components.
#' @param eps Quantity used in setting
#' floor and ceiling on value. See
#' below for details. Default is `0.00001`.
#'
#' @returns A named list with two elements:
#' - `matrix`, a numeric matrix with `n_comp` columns.
#' - `offset`, a list of `n_comp` numeric vectors.
#'   Element `r` is the offset for the first `r` columns of `matrix`.
#'   The final element is the offset for every column.
#'
#' @examples
#' x <- matrix(rgamma(n = 150, shape = 1),
#'             nrow = 10,
#'             ncol = 15)
#' x
#' make_matrix_and_offset(x, transform = "log")
#' make_matrix_and_offset(x, transform = "none")
#' make_matrix_and_offset(x, transform = "logit", n_comp = 2)
#' @export
make_matrix_and_offset <- function(x,
                                   transform,
                                   n_comp = 10,
                                   eps = 0.00001) {
  ## check 'n_comp'
  poputils::check_n(n = n_comp,
                    nm_n = "n_comp",
                    min = 1L,
                    max = NULL,
                    divisible_by = NULL)
  ## check 'x'
  check_is_matrix(x, nm_x = "x")
  check_numeric(x, nm_x = "x")
  if (nrow(x) < n_comp)
    cli::cli_abort(c("{.code nrow(x)} less than {.arg n_comp}.",
                     i = "{.code nrow(x)}: {.val {nrow(x)}}.",
                     i = "{.arg n_comp}: {.val {n_comp}}."))
  if (ncol(x) < n_comp)
    cli::cli_abort(c("{.code ncol(x)} less than {.arg n_comp}X.",
                     i = "{.code ncol(x)}: {.val {ncol(x)}}.",
                     i = "{.arg n_comp}: {.val {n_comp}}."))
  ## check 'transform'
  transform <- match.arg(transform, choices = c("log", "logit", "none"))
  if (transform %in% c("log", "logit")) {
    n_neg <- sum(x < 0)
    if (n_neg > 0)
      cli::cli_abort(paste("{.arg transform} is {.val {transform}} but {.arg x} has",
                           "{n_neg} negative value{?s}."))
  }
  if (transform  == "logit") {
    n_gt_1 <- sum(x > 1)
    if (n_gt_1 > 0L)
      cli::cli_abort(paste("{.arg transform} is {.val {transform}} but {.arg x} has",
                           "{n_gt_1} value{?s} greater than 1."))
  }
  ## check 'eps'
  check_eps(eps)
  ## transform to log or logit scale if necessary
  if (transform == "log") {
    x <- replace_zeros(x, eps = eps)
    x <- log(x)
  }
  if (transform == "logit") {
    x <- replace_zeros_ones(x, eps = eps)
    x <- poputils::logit(x)
  }
  ## apply svd
  svd <- svd(x = x,
             nu = n_comp,
             nv = n_comp)
  U <- svd$u
  d <- svd$d[seq_len(n_comp)]
  D <- diag(d, nrow = n_comp, ncol = n_comp)
  V <- svd$v
  ## standardise
  m <- colMeans(V)
  s <- apply(V, MARGIN = 2L, FUN = stats::sd)
  S <- diag(s, nrow = n_comp, ncol = n_comp)
  matrix <- U %*% D %*% S
  ## element r is the offset for the first r components
  offset <- vector(mode = "list", length = n_comp)
  for (r in seq_len(n_comp)) {
    keep <- seq_len(r)
    U_r <- U[, keep, drop = FALSE]
    D_r <- D[keep, keep, drop = FALSE]
    m_r <- m[keep]
    g_r <- U_r %*% D_r %*% m_r
    offset[[r]] <- as.numeric(g_r)
  }
  ## add names
  dn <- dimnames(x)
  if (!is.null(dn[[1L]])) {
    dimnames(matrix) <- c(dn[1L], list(component = seq_len(n_comp)))
    row_names <- dn[[1L]]
    offset <- lapply(offset, function(g) {
      names(g) <- row_names
      g
    })
  }
  ## convert matrix to sparse matrix
  matrix <- Matrix::sparseMatrix(i = row(matrix),
                                 j = col(matrix),
                                 x = as.double(matrix),
                                 dimnames = dimnames(matrix))
  ## return
  list(matrix = matrix,
       offset = offset)
}





## Internal -------------------------------------------------------------------

## HAS_TESTS
#' Obtain the Scaled 'U' Matrix From an
#' SVD of Rates or Probabilities, without Sex/Gender Variable
#'
#' Assumes that the dataset has a single set of ages.
#'
#' @param data A data frame, typically produced by 'tidy_lfp'.
#' @param n_comp Number of components.
#' @param transform log (for rates) or logit (for probabilities)
#' @param eps Value controlling truncation
#'
#' @returns A tibble
#' 
#' @noRd
calculate_coef_nosex <- function(data, n_comp, transform, eps) {
  data$age <- poputils::reformat_age(data$age)
  ord <- with(data, order(country, time, age))
  data <- data[ord, , drop = FALSE]
  ans <- poputils::to_matrix(data,
                             rows = "age",
                             cols = c("country", "time"),
                             measure = "value")
  ans <- remove_cols_with_na(x = ans, n_comp = n_comp)
  if (transform == "log") {
    ans <- replace_zeros(ans, eps = eps)
    ans <- log(ans)
  }
  else if (transform == "logit") {
    ans <- replace_zeros_ones(x = ans, eps = eps)
    ans <- poputils::logit(ans)
  }
  else
    cli::cli_abort("Internal error: Invalid value for 'transform'.")
  country_time <- colnames(ans)
  ans <- svd(ans, nu = 0L, nv = n_comp)$v
  ans <- scale(ans, center = TRUE, scale = TRUE)
  dimnames(ans) <- list(country_time = country_time,
                        component = paste("Component", seq_len(n_comp)))
  ans <- as.data.frame.table(ans,
                             responseName = "coef",
                             stringsAsFactors = FALSE)
  p <- "^(.*)\\.(.*)$"
  ans$country <- sub(p, "\\1", ans$country_time)
  ans$time <- as.integer(sub(p, "\\2", ans$country_time))
  ans <- ans[c("country", "time", "component", "coef")]
  ans <- tibble::tibble(ans)
  ans
}  


## HAS_TESTS
#' Obtain the Scaled 'U' Matrix From an
#' SVD of Rates or Probabilities, with Sex/Gender Variable
#'
#' Assumes that the dataset has a single set of ages.
#'
#' @param data A data frame, typically produced by 'tidy_lfp'.
#' @param n_comp Number of components.
#' @param transform log (for rates) or logit (for probabilities)
#' @param eps Value controlling truncation
#'
#' @returns A tibble
#' 
#' @noRd
calculate_coef_sex <- function(data, n_comp, transform, eps) {
  data$age <- poputils::reformat_age(data$age)
  ord <- with(data, order(sex, country, time, age))
  data <- data[ord, , drop = FALSE]
  data <- vctrs::vec_split(data[c("country", "time", "age", "value")],
                           data["sex"])
  ans <- lapply(data$val,
                poputils::to_matrix,
                rows = "age",
                cols = c("country", "time"),
                measure = "value")
  ans <- lapply(ans, remove_cols_with_na, n_comp = n_comp)
  if (transform == "log") {
    ans <- lapply(ans, replace_zeros, eps = eps)
    ans <- lapply(ans, log)
  }
  else if (transform == "logit") {
    ans <- lapply(ans, replace_zeros_ones, eps = eps)
    ans <- lapply(ans, poputils::logit)
  }
  else
    cli::cli_abort("Internal error: Invalid value for 'transform'.")
  country_time <- lapply(ans, colnames)
  ans <- lapply(ans, function(x) svd(x, nu = 0L, nv = n_comp)$v)
  ans <- lapply(ans, scale, center = TRUE, scale = TRUE)
  for (i in seq_along(ans)) {
    dimnames(ans[[i]]) <- list(country_time = country_time[[i]],
                               component = paste("Component",
                                                 seq_len(n_comp)))
    ans[[i]] <- as.data.frame.table(ans[[i]],
                                    responseName = "coef",
                                    stringsAsFactors = FALSE)
    ans[[i]]$sex <- data$key$sex[[i]]
  }
  ans <- vctrs::vec_rbind(!!!ans)
  p <- "^(.*)\\.(.*)$"
  ans$country <- sub(p, "\\1", ans$country_time)
  ans$time <- as.integer(sub(p, "\\2", ans$country_time))
  ans <- ans[c("sex", "country", "time", "component", "coef")]
  ans <- tibble::tibble(ans)
  ans
}



## HAS_TESTS
#' Extract Lower Limits of Open Age Groups
#'
#' @param age Character vector
#' @param age_max Only retain values less than
#' or equal to this.
#'
#' @returns An integer vector
#'
#' @noRd
get_ages_max <- function(age, age_max) {
  p <- "^([0-9]+)(\\+)$"
  ans <- grep(p, age, value = TRUE)
  ans <- unique(ans)
  ans <- sub(p, "\\1", ans)
  ans <- as.integer(ans)
  ans <- ans[ans <= age_max]
  ans <- sort(ans)
  ans
}


## HAS_TESTS
#' Get Data Associated with One Set of Age Labels
#'
#' Retrieve data, turn the age variable into a factor,
#' and use it to sort the data.
#'
#' @param data A data frame
#' @param labels_age A character vector of age labels
#'
#' @returns A data frame
#'
#' @noRd
get_data_one <- function(data, labels_age) {
  ans <- data[data$age %in% labels_age, ]
  ans$age <- factor(ans$age, levels = labels_age)
  ord <- order(ans$age)
  ans <- ans[ord, , drop = FALSE]
  rownames(ans) <- NULL
  ans
}


## HAS_TESTS
#' Combine sex-specific offsets for an independent SVD
#'
#' @param offsets_by_sex A list with one element per sex.
#' Each element is the `offset` list from `make_matrix_and_offset()`.
#'
#' @returns A list of length `n_comp`. Element `r` is the
#' rank-`r` offsets concatenated in the order of `offsets_by_sex`.
#'
#' @noRd
combine_offsets_indep <- function(offsets_by_sex) {
  n_comp <- length(offsets_by_sex[[1L]])
  ans <- vector(mode = "list", length = n_comp)
  for (r in seq_len(n_comp)) {
    pieces <- lapply(offsets_by_sex, function(offset) unname(offset[[r]]))
    ans[[r]] <- vctrs::vec_c(!!!pieces)
  }
  ans
}


## HAS_TESTS
#' Prepare Inputs for "indep" Type, ie Female and Male Separate
#'
#' @param data A data frame
#' @param labels_age List of character vectors
#' @param n_comp Numbers of SVD components
#' @param transform Log or logit
#' @param eps Truncation of rates or probabilities
#'
#' @returns A data frame
#' 
#' @noRd
make_indep <- function(data, labels_age, n_comp, transform, eps) {
  data <- data[data$sex %in% c("Female", "Male"), ]
  data$sex <- poputils::reformat_sex(data$sex)
  data_split <- .mapply(get_data_one,
                        dots = list(labels_age = labels_age),
                        MoreArgs = list(data = data))
  data_split <- lapply(data_split,
                       function(x)
                         split(x[c("country", "time", "age", "value")],
                               x["sex"]))
  x_split <- lapply(data_split,
                    function(x)
                      .mapply(poputils::to_matrix,
                              dots = list(x = x),
                              MoreArgs = list(rows = "age",
                                              cols = c("country", "time"),
                                              measure = "value")))
  x_split <- lapply(x_split,
                    function(x_one_age_max)
                      lapply(x_one_age_max, remove_cols_with_na, n_comp = n_comp))
  ssvd_split <- lapply(x_split,
                       function(x_one_age_max)
                         lapply(x_one_age_max,
                                make_matrix_and_offset,
                                transform = transform,
                                n_comp = n_comp,
                                eps = eps))
  n_age <- lengths(labels_age)
  labels_sexgender <- .mapply(rep,
                              dots = list(each = n_age),
                              MoreArgs = list(x = c("Female", "Male")))
  labels_age <- lapply(labels_age, rep.int, times = 2L)
  matrix <- lapply(ssvd_split, function(x) lapply(x, function(y) y$matrix))
  offset <- lapply(ssvd_split, function(x) lapply(x, function(y) y$offset))
  matrix <- lapply(matrix, Matrix::.bdiag)
  offset <- lapply(offset, combine_offsets_indep)
  for (i in seq_along(offset)) {
    nms <- paste(labels_sexgender[[i]], labels_age[[i]], sep = ".")
    offset[[i]] <- lapply(offset[[i]], function(g) {
      names(g) <- nms
      g
    })
    rownames(matrix[[i]]) <- nms
  }
  tibble::tibble(type = "indep",
                 labels_age = labels_age,
                 labels_sexgender = labels_sexgender,
                 matrix = matrix,
                 offset = offset)
}


## HAS_TESTS
#' Prepare Inputs for "joint" Type, ie Female and Male Concatenated
#'
#' @param data A data frame
#' @param labels_age List of character vectors
#' @param n_comp Numbers of SVD components
#' @param transform Log or logit
#' @param eps Truncation of rates or probabilities
#'
#' @returns A data frame
#'
#' @noRd
make_joint <- function(data, labels_age, n_comp, transform, eps) {
  data <- data[data$sex %in% c("Female", "Male"), ]
  data$sex <- poputils::reformat_sex(data$sex)
  data_split <- .mapply(get_data_one,
                        dots = list(labels_age = labels_age),
                        MoreArgs = list(data = data))
  order_sexage <- function(x) x[order(x$sex, x$age), ]
  data_split <- lapply(data_split, order_sexage)
  x_split <- .mapply(poputils::to_matrix,
                     dots = list(x = data_split),
                     MoreArgs = list(rows = c("sex", "age"),
                                     cols = c("country", "time"),
                                     measure = "value"))
  x_split <- lapply(x_split, remove_cols_with_na, n_comp = n_comp)
  ssvd_split <- lapply(x_split,
                       make_matrix_and_offset,
                       transform = transform,
                       n_comp = n_comp,
                       eps = eps)
  n_age <- lengths(labels_age)
  labels_age <- lapply(labels_age, rep, times = 2L)
  labels_sexgender <- .mapply(rep,
                              dots = list(each = n_age),
                              MoreArgs = list(x = c("Female", "Male")))
  matrix <- lapply(ssvd_split, function(x) x$matrix)
  offset <- lapply(ssvd_split, function(x) x$offset)
  tibble::tibble(type = "joint",
                 labels_age = labels_age,
                 labels_sexgender = labels_sexgender,
                 matrix = matrix,
                 offset = offset)
}


## HAS_TESTS
#' Prepare Inputs for "total" Type, ie Female and Male Combined
#'
#' @param data A data frame
#' @param labels_age List of character vectors
#' @param n_comp Numbers of SVD components
#' @param transform Log or logit
#' @param eps Truncation of probabilities
#'
#' @returns A data frame
#'
#' @noRd
make_total <- function(data, labels_age, n_comp, transform, eps) {
  data <- data[data$sex == "Total", ]
  data_split <- .mapply(get_data_one,
                        dots = list(labels_age = labels_age),
                        MoreArgs = list(data = data))
  x_split <- .mapply(poputils::to_matrix,
                     dots = list(x = data_split),
                     MoreArgs = list(rows = "age",
                                     cols = c("country", "time"),
                                     measure = "value"))
  x_split <- lapply(x_split, remove_cols_with_na, n_comp = n_comp)
  ssvd_split <- lapply(x_split,
                       make_matrix_and_offset,
                       transform = transform,
                       n_comp = n_comp,
                       eps = eps)
  matrix <- lapply(ssvd_split, function(x) x$matrix)
  offset <- lapply(ssvd_split, function(x) x$offset)
  tibble::tibble(type = "total",
                 labels_age = labels_age,
                 labels_sexgender = list(NULL),
                 matrix = matrix,
                 offset = offset)
}



## HAS_TESTS
#' Remove Any Columns Containing NAs
#' from a Matrix
#'
#' @param x A matrix
#'
#' @returns A matrix, possibly with
#' fewer columns than 'x'
#'
#' @noRd
remove_cols_with_na <- function(x, n_comp) {
  has_na <- apply(x, 2L, anyNA)
  ans <- x[ , !has_na, drop = FALSE]
  if (ncol(ans) < n_comp)
    cli::cli_abort(c("After removing columns with NAs, matrix has too few columns to perform SVD.",
                     i = "Number of columns: {.val {ncol(ans)}}.",
                     i = "Number of components for SVD: {.val {n_comp}}."))
  ans
}


## HAS_TESTS
#' Replace zeros in a matrix of
#' estimated rates
#'
#' Based on a simple main effects model,
#' replace values below `eps` in `x`, a matrix of
#' estimated rates. The replacement values
#' should typically be near 0.
#'
#' Assume that `x` is a valid numeric
#' matrix of rates with no NAs, no negative values,
#' and no infinite values.
#'
#' @param x A matrix of rates.
#' @param eps Floor on values.
#'
#' @return A modified version of
#' matrix `x`.
#'
#' @noRd
replace_zeros <- function(x, eps) {
  is_zero <- x < eps
  if (any(is_zero)) {
    row_means <- rowMeans(x)
    col_sums <- colSums(x)
    standardized_row_means <- proportions(row_means) 
    predicted <- outer(standardized_row_means, col_sums)
    x[is_zero] <- pmax(0.5 * predicted[is_zero], eps)
  }
  x
}


## HAS_TESTS
#' Replace zeros and ones in a matrix 'x' of
#' estimated probabilities
#'
#' Based on a simple main effects model,
#' replace values below `eps` and
#' above `1 - eps` in `x`,
#' a matrix of estimated probabilities.
#' The replacement values should typically be
#' near 0 or 1.
#'
#' Assume that \code{x} is a valid numeric
#' matrix of rates with no NAs, no negative values,
#' and no values above one.
#'
#' @param x A matrix of probabilities.
#' @param eps Small quantity defining
#' floor and ceiling.
#'
#' @return A modified version of
#' matrix \code{x}.
#'
#' @noRd
replace_zeros_ones <- function(x, eps) {
  is_zero <- x < eps
  is_one <- x > (1 - eps)
  if (any(is_zero) || any(is_one)) {
    row_means <- rowMeans(x)
    col_sums <- colSums(x)
    standardized_row_means <- proportions(row_means) 
    predicted <- outer(standardized_row_means, col_sums)
    x[is_zero] <- pmax(0.5 * predicted[is_zero], eps)
    x[is_one] <- pmin(0.5 + 0.5 * predicted[is_one], 1 - eps)
  }
  x
}
