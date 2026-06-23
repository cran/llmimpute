#' Print an lmi_result object
#'
#' @description
#' Displays a formatted summary of an imputation result in the console,
#' including overall statistics, per-column imputation counts, and the first
#' \code{n} imputed values with their confidence scores and reasoning.
#'
#' @param x An object of class \code{lmi_result} returned by
#'   \code{\link{lmi_impute}} or \code{\link{lmi_impute_offline}}.
#' @param n Integer. Number of individual imputation rows to display.
#'   Default \code{10L}.
#' @param \dots Currently unused. Included for S3 compatibility.
#'
#' @return Invisibly returns \code{x}.
#'
#' @examples
#' df <- data.frame(
#'   age    = c(25L, NA, 35L),
#'   income = c(50000, 60000, NA),
#'   stringsAsFactors = FALSE
#' )
#' result <- lmi_impute_offline(df, verbose = FALSE)
#' print(result)
#'
#' @export
print.lmi_result <- function(x, n = 10L, ...) {
  s <- x$summary
  cli::cli_h1("llmimpute result")

  cli::cli_dl(c(
    "Rows"          = as.character(s$n_rows  %||% nrow(x$data)),
    "Columns"       = as.character(s$n_cols  %||% ncol(x$data)),
    "Missing"       = as.character(s$n_missing  %||% 0L),
    "Imputed"       = as.character(s$n_imputed  %||% 0L),
    "Suspicious"    = as.character(s$n_suspicious %||% 0L),
    "Domain/method" = as.character(s$domain  %||% "offline"),
    "Model"         = as.character(s$model   %||% lmi_get_model())
  ))

  imps <- x$imputations
  if (!is.null(imps) && nrow(imps) > 0L) {
    n_show <- min(n, nrow(imps))
    cli::cli_h2("First {n_show} imputation(s) of {nrow(imps)}")
    show <- imps[seq_len(n_show), , drop = FALSE]
    for (k in seq_len(nrow(show))) {
      conf_str <- if (!is.na(show$confidence[k]))
        paste0(" [", round(show$confidence[k]), "% conf]") else ""
      cli::cli_bullets(c("*" = paste0(
        "Row ", show$row[k], " / ", show$col[k],
        " -> ", show$imputed[k], conf_str
      )))
      rsn <- show$reasoning[k]
      if (!is.na(rsn) && nchar(rsn) > 0L)
        message("   ", rsn)
    }
  }

  susp <- x$suspicious
  if (!is.null(susp) && nrow(susp) > 0L) {
    cli::cli_h2("Suspicious existing values ({nrow(susp)})")
    for (k in seq_len(min(n, nrow(susp)))) {
      cli::cli_bullets(c("!" = paste0(
        "Row ", susp$row[k], " / ", susp$col[k],
        " (", susp$value[k], "): ", susp$concern[k]
      )))
    }
  }

  invisible(x)
}


#' Summarise an lmi_result object
#'
#' @description
#' Returns a \code{data.frame} summarising imputation counts and confidence
#' statistics per column, suitable for further analysis or reporting.
#'
#' @param object An object of class \code{lmi_result}.
#' @param \dots Currently unused. Included for S3 compatibility.
#'
#' @return A \code{data.frame} with columns \code{column}, \code{n_imputed},
#'   \code{mean_confidence}, \code{min_confidence}, \code{max_confidence}.
#'   Returns \code{NULL} invisibly when no imputations were performed.
#'
#' @examples
#' df <- data.frame(
#'   age    = c(25L, NA, 35L, 40L),
#'   income = c(50000, 60000, NA, 80000),
#'   stringsAsFactors = FALSE
#' )
#' result <- lmi_impute_offline(df, verbose = FALSE)
#' summary(result)
#'
#' @export
summary.lmi_result <- function(object, ...) {
  imps <- object$imputations
  if (is.null(imps) || nrow(imps) == 0L) {
    cli::cli_inform(c("i" = "No imputations were performed."))
    return(invisible(NULL))
  }

  cols <- unique(imps$col)
  out  <- lapply(cols, function(col) {
    sub <- imps[imps$col == col, , drop = FALSE]
    data.frame(
      column          = col,
      n_imputed       = nrow(sub),
      mean_confidence = round(mean(sub$confidence, na.rm = TRUE), 1),
      min_confidence  = round(min(sub$confidence,  na.rm = TRUE), 1),
      max_confidence  = round(max(sub$confidence,  na.rm = TRUE), 1),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, out)
}


#' Extract the imputed data frame from an lmi_result
#'
#' @description
#' Convenience S3 method allowing \code{as.data.frame(result)} to extract
#' the imputed data frame from an \code{lmi_result} object directly.
#'
#' @param x An object of class \code{lmi_result}.
#' @param \dots Currently unused. Included for S3 compatibility.
#'
#' @return The imputed \code{data.frame}.
#'
#' @examples
#' df <- data.frame(x = c(1, NA, 3))
#' result <- lmi_impute_offline(df, verbose = FALSE)
#' clean  <- as.data.frame(result)
#'
#' @export
as.data.frame.lmi_result <- function(x, ...) {
  x$data
}
