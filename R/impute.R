#' Impute missing values using LLM or built-in statistical methods
#'
#' @description
#' Primary entry point for the \pkg{llmimpute} package. When an Anthropic
#' API key is configured, missing values are filled using the Claude large
#' language model, which reasons about each missing cell using the semantic
#' meaning of column names, inter-column relationships, and domain knowledge.
#' When no API key is available (or when \code{offline = TRUE}), the function
#' transparently delegates to \code{\link{lmi_impute_offline}}, which runs
#' entirely in base R without internet access.
#'
#' @section Engine selection:
#' \tabular{ll}{
#'   \strong{Situation} \tab \strong{Behaviour} \cr
#'   API key present, \code{offline = FALSE} \tab LLM imputation (Anthropic) \cr
#'   No key, \code{offline_fallback = TRUE}  \tab Offline engine (silent) \cr
#'   No key, \code{offline_fallback = FALSE} \tab Error with guidance \cr
#'   \code{offline = TRUE}                   \tab Offline engine always \cr
#' }
#'
#' @param data A \code{data.frame} or tibble containing the data to impute.
#' @param domain Character string describing the data domain. Guides LLM
#'   reasoning. One of \code{"general"} (default), \code{"healthcare"},
#'   \code{"financial"}, \code{"hr"}, \code{"survey"}, \code{"scientific"}.
#'   Ignored in offline mode.
#' @param offline Logical. If \code{TRUE}, always use the offline statistical
#'   engine regardless of API key availability. Default \code{FALSE}.
#' @param offline_fallback Logical. If \code{TRUE} (default), switch to the
#'   offline engine when no API key is found instead of raising an error.
#' @param offline_method Character. Offline imputation strategy passed to
#'   \code{\link{lmi_impute_offline}}. One of \code{"auto"} (default),
#'   \code{"mean"}, \code{"median"}, \code{"mode"}, \code{"locf"},
#'   \code{"nocb"}, \code{"hotdeck"}, \code{"pmm"}, \code{"knn"},
#'   \code{"linear"}, \code{"lasso"}, \code{"ridge"},
#'   \code{"bayesian_ridge"}, \code{"svr"}, \code{"decision_tree"},
#'   \code{"random_forest"}, \code{"gradient_boost"}, \code{"missforest"},
#'   \code{"pca_impute"}, \code{"softimpute"}.
#' @param na_strings Character vector of additional strings to treat as
#'   \code{NA}, e.g. \code{c("N/A", "?", "-")}. Default \code{NULL}.
#' @param cols Character vector of column names to impute. \code{NULL}
#'   imputes all columns with any missing values.
#' @param confidence Logical. Include a confidence score (0-100) per imputed
#'   cell. Default \code{TRUE}.
#' @param reasoning Logical. Include a one-sentence explanation per imputed
#'   cell. Default \code{TRUE}.
#' @param flag_suspicious Logical. Ask the LLM to flag anomalous existing
#'   values (LLM mode only). Default \code{FALSE}.
#' @param max_rows Integer. Maximum rows per API call chunk (LLM mode only).
#'   Default \code{50L}.
#' @param knn_k Integer. Neighbours for the \code{"knn"} offline method.
#'   Default \code{5L}.
#' @param seed Integer. Random seed for reproducible offline imputation.
#'   Default \code{42L}.
#' @param verbose Logical. Print progress messages. Default \code{TRUE}.
#'
#' @return An object of class \code{lmi_result}, a named list with:
#' \describe{
#'   \item{\code{data}}{The imputed \code{data.frame}.}
#'   \item{\code{imputations}}{\code{data.frame} audit trail: one row per
#'     imputed cell with columns \code{row}, \code{col}, \code{original},
#'     \code{imputed}, \code{confidence}, \code{reasoning}.}
#'   \item{\code{suspicious}}{\code{data.frame} of flagged existing values
#'     (LLM mode, \code{flag_suspicious = TRUE} only). \code{NULL} otherwise.}
#'   \item{\code{summary}}{Named list of imputation statistics.}
#'   \item{\code{call}}{The matched call.}
#' }
#'
#' @examples
#' # Offline imputation (works with no API key)
#' df <- data.frame(
#'   age    = c(25L, NA, 35L, 40L, NA),
#'   income = c(50000, 60000, NA, 80000, 55000),
#'   edu    = c("BSc", NA, "MSc", "BSc", "PhD"),
#'   stringsAsFactors = FALSE
#' )
#'
#' result <- lmi_impute(df)
#' result$data
#' result$imputations
#' summary(result)
#'
#' # Force a specific offline method
#' result2 <- lmi_impute(df, offline = TRUE, offline_method = "random_forest")
#'
#' \dontrun{
#' # LLM mode requires a valid Anthropic API key
#' lmi_set_api_key()   # reads ANTHROPIC_API_KEY from environment
#' result3 <- lmi_impute(df, domain = "hr")
#' }
#'
#' @seealso \code{\link{lmi_impute_offline}}, \code{\link{lmi_diagnose}},
#'   \code{\link{lmi_export}}, \code{\link{print.lmi_result}}
#' @export
lmi_impute <- function(
    data,
    domain           = c("general", "healthcare", "financial",
                         "hr", "survey", "scientific"),
    offline          = FALSE,
    offline_fallback = TRUE,
    offline_method   = c("auto", "mean", "median", "mode", "locf", "nocb",
                         "hotdeck", "pmm", "knn", "linear", "lasso", "ridge",
                         "bayesian_ridge", "svr", "decision_tree",
                         "random_forest", "gradient_boost", "missforest",
                         "pca_impute", "softimpute"),
    na_strings       = NULL,
    cols             = NULL,
    confidence       = TRUE,
    reasoning        = TRUE,
    flag_suspicious  = FALSE,
    max_rows         = 50L,
    knn_k            = 5L,
    seed             = 42L,
    verbose          = TRUE
) {
  call           <- match.call()
  domain         <- match.arg(domain)
  offline_method <- match.arg(offline_method)

  # Input validation
  if (!is.data.frame(data)) {
    cli::cli_abort(c(
      "{.arg data} must be a {.cls data.frame} or tibble.",
      "x" = "Got {.cls {class(data)}}."
    ))
  }
  if (nrow(data) == 0L) cli::cli_abort("{.arg data} has zero rows.")
  if (ncol(data) == 0L) cli::cli_abort("{.arg data} has zero columns.")
  if (!is.null(cols)) {
    bad <- setdiff(cols, names(data))
    if (length(bad) > 0L)
      cli::cli_abort("Columns not found in {.arg data}: {.val {bad}}.")
  }

  # Engine selection
  has_key     <- .lmi_has_api_key()
  use_offline <- isTRUE(offline) || !has_key

  if (use_offline && !isTRUE(offline) && !isTRUE(offline_fallback)) {
    cli::cli_abort(c(
      "Anthropic API key not configured.",
      "i" = "Call {.fun lmi_set_api_key} or set {.envvar ANTHROPIC_API_KEY}.",
      "i" = "Or set {.code offline_fallback = TRUE} to use the offline engine."
    ))
  }

  if (use_offline) {
    if (!isTRUE(offline) && isTRUE(verbose)) {
      cli::cli_inform(c(
        "!" = "No API key found. Switching to offline statistical imputation.",
        "i" = "Set {.envvar ANTHROPIC_API_KEY} or call {.fun lmi_set_api_key} \\
               to enable LLM mode."
      ))
    }
    return(lmi_impute_offline(
      data       = data,
      method     = offline_method,
      cols       = cols,
      na_strings = na_strings,
      knn_k      = knn_k,
      seed       = seed,
      verbose    = verbose
    ))
  }

  # LLM path
  data_work    <- .lmi_normalise_na(data, na_strings)
  target_cols  <- cols %||% names(data_work)
  missing_info <- .lmi_find_missing(data_work, target_cols)

  if (is.null(missing_info) || nrow(missing_info) == 0L) {
    if (isTRUE(verbose))
      cli::cli_inform(c("i" = "No missing values found. Returning data unchanged."))
    return(.lmi_empty_result(data, call))
  }

  if (isTRUE(verbose)) {
    cli::cli_inform(c(
      "i" = "LLM mode: {nrow(missing_info)} missing cell(s) in \\
             {length(unique(missing_info$col))} column(s).",
      "i" = "Domain: {.val {domain}} | Model: {.val {lmi_get_model()}}"
    ))
  }

  chunks   <- .lmi_chunk_rows(data_work, max_rows)
  all_imps <- vector("list", length(chunks))
  all_susp <- vector("list", length(chunks))

  for (i in seq_along(chunks)) {
    if (isTRUE(verbose) && length(chunks) > 1L)
      cli::cli_inform(c("i" = "Chunk {i}/{length(chunks)} ..."))
    res         <- .lmi_call_api(chunks[[i]], domain, confidence, reasoning,
                                  flag_suspicious)
    all_imps[[i]] <- res$imputations
    all_susp[[i]] <- res$suspicious
  }

  imputations  <- do.call(rbind, all_imps)
  suspicious   <- do.call(rbind, all_susp)
  data_imputed <- .lmi_apply_imputations(data_work, imputations)

  structure(
    list(
      data        = data_imputed,
      imputations = imputations,
      suspicious  = suspicious,
      summary     = list(
        n_rows        = nrow(data),
        n_cols        = ncol(data),
        n_missing     = nrow(missing_info),
        n_imputed     = nrow(imputations),
        n_suspicious  = if (!is.null(suspicious)) nrow(suspicious) else 0L,
        cols_affected = unique(missing_info$col),
        domain        = domain,
        model         = lmi_get_model(),
        timestamp     = Sys.time()
      ),
      call = call
    ),
    class = "lmi_result"
  )
}


# -- Internal helpers ----------------------------------------------------------

#' @keywords internal
.lmi_has_api_key <- function() {
  key <- getOption("llmimpute.api_key", default = NULL)
  if (!is.null(key)) return(TRUE)  # "" counts for ollama

  for (nm in names(.lmi_providers)) {
    ev <- .lmi_providers[[nm]]$env_var
    if (nchar(ev) == 0L) next
    if (nchar(trimws(Sys.getenv(ev))) > 0L) return(TRUE)
  }
  FALSE
}

#' @keywords internal
.lmi_normalise_na <- function(data, na_strings) {
  if (is.null(na_strings) || length(na_strings) == 0L) return(data)
  for (j in seq_along(data)) {
    if (is.character(data[[j]]))
      data[[j]][data[[j]] %in% na_strings] <- NA_character_
  }
  data
}

#' @keywords internal
.lmi_find_missing <- function(data, cols) {
  rows_list <- lapply(cols, function(col) {
    mr <- which(is.na(data[[col]]))
    if (length(mr) == 0L) return(NULL)
    data.frame(row = mr, col = col, stringsAsFactors = FALSE)
  })
  result <- do.call(rbind, Filter(Negate(is.null), rows_list))
  if (is.null(result))
    result <- data.frame(row = integer(), col = character(),
                         stringsAsFactors = FALSE)
  result
}

#' @keywords internal
.lmi_chunk_rows <- function(data, max_rows) {
  n <- nrow(data)
  if (n <= max_rows) return(list(data))
  starts <- seq(1L, n, by = max_rows)
  lapply(starts, function(s)
    data[s:min(s + max_rows - 1L, n), , drop = FALSE])
}

#' @keywords internal
.lmi_apply_imputations <- function(data, imputations) {
  if (is.null(imputations) || nrow(imputations) == 0L) return(data)
  for (k in seq_len(nrow(imputations))) {
    r   <- imputations$row[k]
    col <- imputations$col[k]
    val <- imputations$imputed[k]
    if (r > nrow(data) || !col %in% names(data)) next
    orig_class <- class(data[[col]])[1L]
    tryCatch(
      { data[[col]][r] <- methods::as(val, orig_class) },
      error = function(e) { data[[col]][r] <<- val }
    )
  }
  data
}

#' @keywords internal
.lmi_empty_result <- function(data, call) {
  structure(
    list(
      data        = data,
      imputations = .empty_imputations(),
      suspicious  = NULL,
      summary     = list(n_missing = 0L, n_imputed = 0L),
      call        = call
    ),
    class = "lmi_result"
  )
}

#' @keywords internal
`%||%` <- function(x, y) if (is.null(x)) y else x
