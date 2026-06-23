#' Diagnose missing data in a data frame
#'
#' @description
#' Analyses a data frame and prints a report on missing values, column types,
#' and the number of unique observed values per column. No API calls are made.
#' Use this function before \code{\link{lmi_impute}} to preview what will be
#' imputed and to choose an appropriate method.
#'
#' @param data A \code{data.frame} or tibble.
#' @param na_strings Character vector of additional strings to treat as
#'   \code{NA} (e.g. \code{c("N/A", "?", "-")}). Default \code{NULL}.
#'
#' @return Invisibly returns a \code{data.frame} with one row per column and
#'   columns \code{column}, \code{type}, \code{n_missing}, \code{pct_missing},
#'   \code{n_unique}.
#'
#' @examples
#' df <- data.frame(
#'   age    = c(25L, NA, 35L, 40L),
#'   income = c(50000, 60000, NA, 80000),
#'   edu    = c("BSc", NA, "MSc", "BSc"),
#'   stringsAsFactors = FALSE
#' )
#' lmi_diagnose(df)
#' lmi_diagnose(df, na_strings = "N/A")
#'
#' @seealso \code{\link{lmi_impute}}, \code{\link{lmi_impute_offline}}
#' @export
lmi_diagnose <- function(data, na_strings = NULL) {
  if (!is.data.frame(data))
    cli::cli_abort("{.arg data} must be a {.cls data.frame}.")

  data <- .lmi_normalise_na(data, na_strings)
  n    <- nrow(data)

  report <- do.call(rbind, lapply(names(data), function(col) {
    vals   <- data[[col]]
    n_miss <- sum(is.na(vals))
    data.frame(
      column      = col,
      type        = class(vals)[1L],
      n_missing   = n_miss,
      pct_missing = if (n > 0L) round(100 * n_miss / n, 1) else 0,
      n_unique    = length(unique(vals[!is.na(vals)])),
      stringsAsFactors = FALSE
    )
  }))

  total_missing <- sum(report$n_missing)

  cli::cli_h1("llmimpute diagnostics")
  cli::cli_dl(c(
    "Rows"                 = as.character(n),
    "Columns"             = as.character(ncol(data)),
    "Total missing cells" = as.character(total_missing),
    "Columns with missing" = as.character(sum(report$n_missing > 0L))
  ))

  if (total_missing == 0L) {
    cli::cli_inform(c("v" = "No missing values detected."))
  } else {
    miss_cols <- report[report$n_missing > 0L, , drop = FALSE]
    cli::cli_h2("Columns with missing values")
    for (k in seq_len(nrow(miss_cols))) {
      r <- miss_cols[k, ]
      cli::cli_bullets(c("*" = paste0(
        r$column, " (", r$type, "): ",
        r$n_missing, " missing (", r$pct_missing, "%)"
      )))
    }
  }

  invisible(report)
}


#' Export imputed data and audit trail to files
#'
#' @description
#' Writes the imputed data frame and the imputation audit trail to disk.
#' Supports CSV (default) and RDS output formats. When
#' \code{flag_suspicious = TRUE} was used in \code{\link{lmi_impute}}, the
#' suspicious-values table is also written.
#'
#' @param result An object of class \code{lmi_result} returned by
#'   \code{\link{lmi_impute}} or \code{\link{lmi_impute_offline}}.
#' @param path Character string. Output directory. Created recursively if it
#'   does not exist. Default is the current working directory \code{"."}.
#' @param prefix Character string prepended to output file names.
#'   Default \code{"llmimpute"}.
#' @param format Character string. \code{"csv"} (default) or \code{"rds"}.
#' @param overwrite Logical. Overwrite existing files? Default \code{FALSE}.
#'
#' @return Invisibly returns a named character vector of the file paths
#'   written.
#'
#' @examples
#' df <- data.frame(
#'   age    = c(25L, NA, 35L),
#'   income = c(50000, 60000, NA),
#'   stringsAsFactors = FALSE
#' )
#' result <- lmi_impute_offline(df, verbose = FALSE)
#' \dontrun{
#' lmi_export(result, path = tempdir(), prefix = "my_study")
#' }
#'
#' @seealso \code{\link{lmi_impute}}, \code{\link{lmi_impute_offline}}
#' @export
lmi_export <- function(result, path = tempdir(), prefix = "llmimpute",
                        format = c("csv", "rds"), overwrite = FALSE) {
  if (!inherits(result, "lmi_result"))
    cli::cli_abort(
      "{.arg result} must be an {.cls lmi_result} object from \\
       {.fun lmi_impute} or {.fun lmi_impute_offline}."
    )
  format <- match.arg(format)

  if (!dir.exists(path)) dir.create(path, recursive = TRUE)

  ts   <- format(result$summary$timestamp %||% Sys.time(),
                  "%Y%m%d_%H%M%S")
  stem <- file.path(path, paste0(prefix, "_", ts))
  paths <- character(0L)

  if (format == "csv") {
    dp <- paste0(stem, "_imputed.csv")
    ap <- paste0(stem, "_audit.csv")
    .safe_write(result$data,        dp, overwrite, utils::write.csv,
                row.names = FALSE)
    .safe_write(result$imputations, ap, overwrite, utils::write.csv,
                row.names = FALSE)
    paths <- c(data = dp, audit = ap)
    if (!is.null(result$suspicious) && nrow(result$suspicious) > 0L) {
      sp <- paste0(stem, "_suspicious.csv")
      .safe_write(result$suspicious, sp, overwrite, utils::write.csv,
                  row.names = FALSE)
      paths <- c(paths, suspicious = sp)
    }
  } else {
    rp <- paste0(stem, ".rds")
    .safe_write(result, rp, overwrite, saveRDS)
    paths <- c(result = rp)
  }

  cli::cli_inform(c("v" = "Exported {length(paths)} file(s):"))
  for (nm in names(paths))
    cli::cli_bullets(c("*" = paste0(nm, ": ", paths[[nm]])))

  invisible(paths)
}


#' List recommended models for each supported LLM provider
#'
#' @description
#' Prints recommended model identifiers for every provider supported by
#' \code{\link{lmi_impute}}, including free-tier options. Use
#' \code{\link{lmi_set_model}} to activate a model after choosing a provider
#' with \code{\link{lmi_set_api_key}}.
#'
#' @return Invisibly returns a character vector of all model identifiers
#'   across every provider.
#'
#' @examples
#' lmi_models()
#'
#' @seealso \code{\link{lmi_set_model}}, \code{\link{lmi_providers}},
#'   \code{\link{lmi_impute}}
#' @export
lmi_models <- function() {
  # display labels: "model-id  (description)"
  all_models <- list(
    # Cloud APIs
    anthropic = c(
      "claude-haiku-4-5-20251001  (fast, low-cost)",
      "claude-sonnet-4-20250514   (recommended default)",
      "claude-opus-4-20250514     (highest capability)"
    ),
    openai = c(
      "gpt-4o-mini  (fast, low-cost)",
      "gpt-4o       (recommended)",
      "o1-mini      (reasoning tasks)"
    ),
    gemini = c(
      "gemini-1.5-flash  (fast)              [FREE]",
      "gemini-2.0-flash  (latest)            [FREE]",
      "gemini-1.5-pro    (higher capability)"
    ),
    groq = c(
      "llama-3.3-70b-versatile  (recommended)   [FREE]",
      "llama-3.1-8b-instant     (fastest)        [FREE]",
      "mixtral-8x7b-32768       (large context)  [FREE]"
    ),
    mistral = c(
      "mistral-small-latest  (fast, low-cost)",
      "mistral-large-latest  (highest capability)"
    ),
    cohere = c(
      "command-r-plus  (recommended)",
      "command-r       (fast, low-cost)"
    ),
    openrouter = c(
      "meta-llama/llama-3.1-8b-instruct:free   [FREE]",
      "google/gemma-2-9b-it:free               [FREE]",
      "mistralai/mistral-7b-instruct:free      [FREE]",
      "deepseek/deepseek-r1:free               [FREE]"
    ),
    together = c(
      "meta-llama/Llama-3.2-11B-Vision-Instruct-Turbo  [FREE tier]",
      "mistralai/Mixtral-8x7B-Instruct-v0.1"
    ),
    fireworks = c(
      "accounts/fireworks/models/llama-v3p1-8b-instruct",
      "accounts/fireworks/models/mixtral-8x7b-instruct-hf"
    ),
    deepseek = c(
      "deepseek-chat    (recommended)",
      "deepseek-reasoner (reasoning tasks)"
    ),
    perplexity = c(
      "llama-3.1-sonar-small-128k-online",
      "llama-3.1-sonar-large-128k-online"
    ),
    xai = c(
      "grok-2-latest     (recommended)",
      "grok-2-mini-latest (fast)"
    ),
    ai21 = c(
      "jamba-1.5-mini   (fast, low-cost)",
      "jamba-1.5-large  (highest capability)"
    ),
    cerebras = c(
      "llama-3.3-70b   (recommended)  [FREE tier]",
      "llama-3.1-8b    (fastest)       [FREE tier]"
    ),
    # Local servers
    ollama = c(
      "llama3.2   (recommended general-purpose)",
      "mistral    (strong instruction-following)",
      "phi3       (lightweight, fast)",
      "gemma2     (Google open model)",
      "qwen2.5    (multilingual)"
    ),
    lmstudio = c(
      "local-model  (use whatever is loaded in LM Studio)"
    ),
    jan = c(
      "llama3.2-3b-instruct  (fast, lightweight)",
      "mistral-7b-instruct-v0.3"
    ),
    llamacpp = c(
      "local-model  (GGUF model loaded in llama.cpp server)"
    ),
    koboldcpp = c(
      "local-model  (GGUF model loaded in KoboldCpp)"
    ),
    textgenwebui = c(
      "local-model  (model loaded in Text Generation WebUI)"
    )
  )

  cli::cli_h1("Recommended models for lmi_impute()")

  cloud_nms <- c("anthropic","openai","gemini","groq","mistral","cohere",
                 "openrouter","together","fireworks","deepseek","perplexity",
                 "xai","ai21","cerebras")
  local_nms <- c("ollama","lmstudio","jan","llamacpp","koboldcpp","textgenwebui")

  cli::cli_h2("Cloud APIs")
  for (nm in cloud_nms[cloud_nms %in% names(all_models)]) {
    p <- .lmi_providers[[nm]]
    free_tag <- if (isTRUE(p$free)) " [free tier]" else ""
    cli::cli_text("{.strong {nm}}{free_tag}")
    for (m in all_models[[nm]]) cli::cli_bullets(c(" " = m))
  }

  cli::cli_h2("Local servers (no API key required)")
  for (nm in local_nms[local_nms %in% names(all_models)]) {
    p <- .lmi_providers[[nm]]
    cli::cli_text("{.strong {nm}} - {p$label}")
    for (m in all_models[[nm]]) cli::cli_bullets(c(" " = m))
  }

  cli::cli_h2("Custom / any OpenAI-compatible endpoint")
  cli::cli_bullets(c(" " = paste0(
    'lmi_set_api_key("key", provider = "custom",\n',
    '  base_url = "http://my-server:8000/v1/chat/completions")'
  )))

  cli::cli_inform(c(
    "i" = "Set provider:  lmi_set_api_key('KEY', provider = 'groq')",
    "i" = "Change model:  lmi_set_model('llama-3.3-70b-versatile')",
    "i" = "List providers: lmi_providers()"
  ))

  # Return flat character vector of bare model IDs for backward compatibility
  model_ids <- unlist(lapply(all_models, function(v)
    trimws(sub("\\s.*", "", v))
  ), use.names = FALSE)
  invisible(model_ids)
}


# -- Internal safe-write -------------------------------------------------------

.safe_write <- function(x, path, overwrite, fn, ...) {
  if (file.exists(path) && !isTRUE(overwrite))
    cli::cli_abort(c(
      "File already exists: {.file {path}}",
      "i" = "Set {.code overwrite = TRUE} to replace it."
    ))
  fn(x, path, ...)
}
