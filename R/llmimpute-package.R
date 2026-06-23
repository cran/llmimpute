#' llmimpute: Missing Data Imputation via Language Models and Statistics
#'
#' @description
#' Provides missing data imputation through two complementary engines:
#' a large language model engine that works with any supported
#' language model provider (cloud or local) for context-aware semantic imputation, and a
#' fully self-contained offline engine implementing nineteen statistical and
#' machine learning algorithms entirely in base R with no additional package
#' dependencies.
#'
#' Supported cloud providers include Anthropic 'Claude', OpenAI, Google
#' Gemini, Groq, Mistral AI, Cohere, OpenRouter, Together AI, Fireworks AI,
#' DeepSeek, Perplexity, xAI Grok, AI21 Labs, and Cerebras. Supported local
#' servers include Ollama, LM Studio, Jan, llama.cpp, KoboldCpp, and Text
#' Generation WebUI. Any other OpenAI-compatible endpoint can be used via
#' the \code{"custom"} provider option.
#'
#' When no API key is available the package automatically falls back to the
#' offline engine, ensuring full operation in environments without internet access.
#'
#' @section Quick start:
#'
#' ```r
#' library(llmimpute)
#'
#' df <- data.frame(
#'   age    = c(25L, NA, 35L, 40L),
#'   income = c(50000, 60000, NA, 80000),
#'   edu    = c("BSc", NA, "MSc", "BSc"),
#'   stringsAsFactors = FALSE
#' )
#'
#' # Offline - no key needed
#' result <- lmi_impute(df)
#'
#' # Free cloud (Groq)
#' # lmi_set_api_key("gsk_...", provider = "groq")
#'
#' # Free cloud (Gemini)
#' # lmi_set_api_key("AIza...", provider = "gemini")
#'
#' # Free local (Ollama)
#' # lmi_set_api_key(provider = "ollama")
#'
#' # Free local (LM Studio)
#' # lmi_set_api_key(provider = "lmstudio")
#'
#' # Any OpenAI-compatible server
#' # lmi_set_api_key("key", provider = "custom",
#' #   base_url = "http://localhost:8000/v1/chat/completions")
#' ```
#'
#' @section Main functions:
#'
#' \describe{
#'   \item{\code{\link{lmi_providers}}}{List all supported LLM providers.}
#'   \item{\code{\link{lmi_set_api_key}}}{Configure provider, key, and URL.}
#'   \item{\code{\link{lmi_set_model}}}{Choose the model for LLM imputation.}
#'   \item{\code{\link{lmi_diagnose}}}{Inspect missingness without any API call.}
#'   \item{\code{\link{lmi_impute}}}{Unified imputation (LLM or offline fallback).}
#'   \item{\code{\link{lmi_impute_offline}}}{Offline-only imputation, 19 algorithms.}
#'   \item{\code{\link{lmi_models}}}{List recommended models per provider.}
#'   \item{\code{\link{lmi_export}}}{Write imputed data and audit trail to files.}
#' }
#'
#' @section Free options:
#' Free cloud: Groq (\url{https://console.groq.com}),
#' Google Gemini (\url{https://aistudio.google.com}),
#' OpenRouter (\url{https://openrouter.ai}),
#' Cerebras (\url{https://cloud.cerebras.ai}).
#' Free local (no key): Ollama (\url{https://ollama.com}),
#' LM Studio (\url{https://lmstudio.ai}),
#' Jan (\url{https://www.jan.ai/}).
#'
#' @keywords internal
"_PACKAGE"


# -- Package load hooks --------------------------------------------------------

.onLoad <- function(libname, pkgname) {
  op <- options()
  defaults <- list(llmimpute.model = "claude-sonnet-4-20250514")
  missing <- !(names(defaults) %in% names(op))
  if (any(missing)) options(defaults[missing])
  invisible(NULL)
}

.onAttach <- function(libname, pkgname) {
  has_key <- FALSE
  for (nm in names(.lmi_providers)) {
    ev <- .lmi_providers[[nm]]$env_var
    if (nchar(ev) == 0L) next
    if (nchar(Sys.getenv(ev)) > 0L) { has_key <- TRUE; break }
  }
  has_key <- has_key || !is.null(getOption("llmimpute.api_key"))

  if (!has_key) {
    packageStartupMessage(
      "llmimpute: No API key detected. Offline statistical imputation will ",
      "be used automatically.\n",
      "  Free cloud : Groq (GROQ_API_KEY), Gemini (GEMINI_API_KEY), ",
      "OpenRouter (OPENROUTER_API_KEY), Cerebras (CEREBRAS_API_KEY).\n",
      "  Free local : Ollama, LM Studio, Jan, llama.cpp (no key needed).\n",
      "  Any server : lmi_set_api_key('key', provider='custom', base_url='...').\n",
      "  See all options: lmi_providers()"
    )
  }
}
