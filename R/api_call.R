#' Call the configured LLM API for imputation
#'
#' @description
#' Internal function. Routes the request to the correct provider endpoint
#' using the active protocol (anthropic, openai-compatible, gemini, cohere,
#' or ollama), builds the prompt, and parses the JSON response.
#'
#' @param chunk A \code{data.frame} (one chunk of the user's data).
#' @param domain Character string domain label.
#' @param confidence,reasoning,flag_suspicious Logical flags from
#'   \code{\link{lmi_impute}}.
#'
#' @return Named list with elements \code{imputations} and \code{suspicious}.
#' @keywords internal
.lmi_call_api <- function(chunk, domain, confidence, reasoning,
                           flag_suspicious) {
  csv_text <- .lmi_df_to_csv(chunk)
  prompt   <- .lmi_build_prompt(csv_text, domain, confidence, reasoning,
                                 flag_suspicious)
  api_key  <- .lmi_get_api_key()
  model    <- lmi_get_model()
  protocol <- .lmi_get_protocol()
  base_url <- .lmi_get_base_url()

  raw_text <- switch(protocol,
    anthropic = .lmi_call_anthropic(prompt, api_key, model),
    openai    = .lmi_call_openai_compat(prompt, api_key, model, base_url),
    gemini    = .lmi_call_gemini(prompt, api_key, model),
    cohere    = .lmi_call_cohere(prompt, api_key, model),
    ollama    = .lmi_call_ollama(prompt, model, base_url),
    # fallback: treat unknown protocol as openai-compatible
    .lmi_call_openai_compat(prompt, api_key, model, base_url)
  )

  .lmi_parse_response(raw_text, nrow(chunk))
}


# -- Provider-specific callers -------------------------------------------------

#' @keywords internal
.lmi_call_anthropic <- function(prompt, api_key, model) {
  resp <- tryCatch(
    httr2::request("https://api.anthropic.com/v1/messages") |>
      httr2::req_headers(
        "x-api-key"         = api_key,
        "anthropic-version" = "2023-06-01",
        "content-type"      = "application/json"
      ) |>
      httr2::req_body_json(list(
        model      = model,
        max_tokens = 2048L,
        messages   = list(list(role = "user", content = prompt))
      )) |>
      httr2::req_retry(max_tries = 3L, backoff = ~ 2 ^ .x) |>
      httr2::req_perform(),
    error = function(e) .lmi_api_error(e, "Anthropic")
  )
  body   <- httr2::resp_body_json(resp, simplifyVector = FALSE)
  blocks <- body$content %||% list()
  paste(vapply(blocks, function(b)
    if (identical(b$type, "text")) b$text %||% "" else "",
    character(1L)), collapse = "")
}


#' @keywords internal
#' Works for: OpenAI, Groq, Mistral, OpenRouter, Together, Fireworks,
#'            DeepSeek, Perplexity, xAI, AI21, Cerebras,
#'            LM Studio, Jan, llama.cpp, KoboldCpp, TextGen WebUI,
#'            and any other OpenAI-compatible server.
.lmi_call_openai_compat <- function(prompt, api_key, model, base_url) {
  req <- httr2::request(base_url) |>
    httr2::req_headers("content-type" = "application/json")

  # local servers may run without auth; only add header when key is non-empty
  if (nchar(trimws(api_key)) > 0L)
    req <- req |>
      httr2::req_headers("Authorization" = paste("Bearer", api_key))

  resp <- tryCatch(
    req |>
      httr2::req_body_json(list(
        model    = model,
        messages = list(list(role = "user", content = prompt))
      )) |>
      httr2::req_retry(max_tries = 3L, backoff = ~ 2 ^ .x) |>
      httr2::req_perform(),
    error = function(e) .lmi_api_error(e, base_url)
  )
  body <- httr2::resp_body_json(resp, simplifyVector = FALSE)
  body$choices[[1L]]$message$content %||% ""
}


#' @keywords internal
.lmi_call_gemini <- function(prompt, api_key, model) {
  url <- paste0(
    "https://generativelanguage.googleapis.com/v1beta/models/",
    model, ":generateContent?key=", api_key
  )
  resp <- tryCatch(
    httr2::request(url) |>
      httr2::req_headers("content-type" = "application/json") |>
      httr2::req_body_json(list(
        contents = list(list(parts = list(list(text = prompt))))
      )) |>
      httr2::req_retry(max_tries = 3L, backoff = ~ 2 ^ .x) |>
      httr2::req_perform(),
    error = function(e) .lmi_api_error(e, "Google Gemini")
  )
  body <- httr2::resp_body_json(resp, simplifyVector = FALSE)
  body$candidates[[1L]]$content$parts[[1L]]$text %||% ""
}


#' @keywords internal
.lmi_call_cohere <- function(prompt, api_key, model) {
  resp <- tryCatch(
    httr2::request("https://api.cohere.com/v2/chat") |>
      httr2::req_headers(
        "Authorization" = paste("Bearer", api_key),
        "content-type"  = "application/json"
      ) |>
      httr2::req_body_json(list(
        model    = model,
        messages = list(list(role = "user", content = prompt))
      )) |>
      httr2::req_retry(max_tries = 3L, backoff = ~ 2 ^ .x) |>
      httr2::req_perform(),
    error = function(e) .lmi_api_error(e, "Cohere")
  )
  body <- httr2::resp_body_json(resp, simplifyVector = FALSE)
  body$message$content[[1L]]$text %||% ""
}


#' @keywords internal
.lmi_call_ollama <- function(prompt, model, base_url) {
  resp <- tryCatch(
    httr2::request(base_url) |>
      httr2::req_headers("content-type" = "application/json") |>
      httr2::req_body_json(list(
        model    = model,
        stream   = FALSE,
        messages = list(list(role = "user", content = prompt))
      )) |>
      httr2::req_retry(max_tries = 2L, backoff = ~ 2 ^ .x) |>
      httr2::req_perform(),
    error = function(e) cli::cli_abort(c(
      "Ollama request failed.",
      "x" = conditionMessage(e),
      "i" = "Ensure Ollama is running: {.url http://localhost:11434}.",
      "i" = "Start it with: {.code ollama serve}"
    ))
  )
  body <- httr2::resp_body_json(resp, simplifyVector = FALSE)
  body$message$content %||% ""
}


#' @keywords internal
.lmi_api_error <- function(e, provider) {
  cli::cli_abort(c(
    "API request to {.val {provider}} failed.",
    "x" = conditionMessage(e),
    "i" = "Check your API key and network connection.",
    "i" = "Use {.code offline = TRUE} to impute without internet."
  ))
}


# -- Shared helpers ------------------------------------------------------------

#' @keywords internal
.lmi_df_to_csv <- function(df) {
  paste(
    utils::capture.output(
      utils::write.csv(df, stdout(), row.names = TRUE, na = "")
    ),
    collapse = "\n"
  )
}


#' @keywords internal
.lmi_build_prompt <- function(csv_text, domain, confidence, reasoning,
                               flag_suspicious) {
  goals <- c(
    "provide an imputed_value for every missing cell",
    if (isTRUE(confidence)) "include a confidence score (0-100) per imputation",
    if (isTRUE(reasoning))  "include one-sentence reasoning per imputation",
    if (isTRUE(flag_suspicious)) "flag anomalous existing values"
  )

  paste0(
    "You are an expert data scientist performing missing data imputation ",
    "on a ", domain, " dataset. ",
    "Reason about each missing value using the full row context, ",
    "column relationships, and domain knowledge.\n\n",
    "Dataset (CSV, column 1 is the row index):\n", csv_text, "\n\n",
    "Tasks: ", paste(goals, collapse = "; "), ".\n\n",
    "Respond ONLY with a single valid JSON object (no markdown, no preamble):\n",
    '{"imputations":[{"row":1,"col":"ColumnName","original":"",',
    '"imputed":"value","confidence":85,"reasoning":"one sentence"}],',
    '"suspicious":[{"row":2,"col":"Col","value":"v","concern":"note"}]}\n\n',
    "Row numbers must match the row index from column 1 of the CSV.\n",
    "Only include rows/columns that have missing values in 'imputations'.\n",
    'Return "suspicious":[] if no anomalies are found.'
  )
}


#' @keywords internal
.lmi_parse_response <- function(raw_text, n_chunk_rows) {
  cleaned <- gsub("```(?:json)?\\s*|```", "", raw_text, perl = TRUE)
  cleaned <- trimws(cleaned)

  parsed <- tryCatch(
    jsonlite::fromJSON(cleaned, simplifyDataFrame = TRUE),
    error = function(e) {
      cli::cli_warn(c(
        "!" = "Could not parse the API response as JSON.",
        "i" = "Returning empty imputation set for this chunk.",
        "i" = paste0("Raw response (first 300 chars): ",
                     substr(raw_text, 1L, 300L))
      ))
      NULL
    }
  )

  if (is.null(parsed))
    return(list(imputations = .empty_imputations(),
                suspicious  = .empty_suspicious()))

  imps <- parsed$imputations
  if (is.null(imps) || !is.data.frame(imps) || nrow(imps) == 0L) {
    imps <- .empty_imputations()
  } else {
    for (col in c("row", "col", "original", "imputed", "confidence", "reasoning"))
      if (!col %in% names(imps)) imps[[col]] <- NA
    imps        <- imps[, c("row", "col", "original", "imputed",
                             "confidence", "reasoning"), drop = FALSE]
    imps$row        <- as.integer(imps$row)
    imps$confidence <- as.numeric(imps$confidence)
    imps$imputed    <- as.character(imps$imputed)
    imps$reasoning  <- as.character(imps$reasoning)
  }

  susp <- parsed$suspicious
  if (is.null(susp) || !is.data.frame(susp) || nrow(susp) == 0L) {
    susp <- .empty_suspicious()
  } else {
    for (col in c("row", "col", "value", "concern"))
      if (!col %in% names(susp)) susp[[col]] <- NA
    susp     <- susp[, c("row", "col", "value", "concern"), drop = FALSE]
    susp$row <- as.integer(susp$row)
  }

  list(imputations = imps, suspicious = susp)
}


.empty_imputations <- function() {
  data.frame(row = integer(), col = character(), original = character(),
             imputed = character(), confidence = numeric(),
             reasoning = character(), stringsAsFactors = FALSE)
}

.empty_suspicious <- function() {
  data.frame(row = integer(), col = character(), value = character(),
             concern = character(), stringsAsFactors = FALSE)
}
