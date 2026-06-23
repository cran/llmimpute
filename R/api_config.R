# Supported providers and their defaults
.lmi_providers <- list(

  # -- Cloud APIs --------------------------------------------------------------
  anthropic = list(
    label         = "Anthropic Claude",
    env_var       = "ANTHROPIC_API_KEY",
    base_url      = "https://api.anthropic.com/v1/messages",
    default_model = "claude-sonnet-4-20250514",
    protocol      = "anthropic",
    free          = FALSE
  ),
  openai = list(
    label         = "OpenAI",
    env_var       = "OPENAI_API_KEY",
    base_url      = "https://api.openai.com/v1/chat/completions",
    default_model = "gpt-4o-mini",
    protocol      = "openai",
    free          = FALSE
  ),
  gemini = list(
    label         = "Google Gemini",
    env_var       = "GEMINI_API_KEY",
    base_url      = "https://generativelanguage.googleapis.com/v1beta/models",
    default_model = "gemini-1.5-flash",
    protocol      = "gemini",
    free          = TRUE
  ),
  groq = list(
    label         = "Groq (free tier available)",
    env_var       = "GROQ_API_KEY",
    base_url      = "https://api.groq.com/openai/v1/chat/completions",
    default_model = "llama-3.3-70b-versatile",
    protocol      = "openai",
    free          = TRUE
  ),
  mistral = list(
    label         = "Mistral AI",
    env_var       = "MISTRAL_API_KEY",
    base_url      = "https://api.mistral.ai/v1/chat/completions",
    default_model = "mistral-small-latest",
    protocol      = "openai",
    free          = FALSE
  ),
  cohere = list(
    label         = "Cohere",
    env_var       = "COHERE_API_KEY",
    base_url      = "https://api.cohere.com/v2/chat",
    default_model = "command-r-plus",
    protocol      = "cohere",
    free          = FALSE
  ),
  openrouter = list(
    label         = "OpenRouter (many free models)",
    env_var       = "OPENROUTER_API_KEY",
    base_url      = "https://openrouter.ai/api/v1/chat/completions",
    default_model = "meta-llama/llama-3.1-8b-instruct:free",
    protocol      = "openai",
    free          = TRUE
  ),
  together = list(
    label         = "Together AI (free tier available)",
    env_var       = "TOGETHER_API_KEY",
    base_url      = "https://api.together.xyz/v1/chat/completions",
    default_model = "meta-llama/Llama-3.2-11B-Vision-Instruct-Turbo",
    protocol      = "openai",
    free          = TRUE
  ),
  fireworks = list(
    label         = "Fireworks AI",
    env_var       = "FIREWORKS_API_KEY",
    base_url      = "https://api.fireworks.ai/inference/v1/chat/completions",
    default_model = "accounts/fireworks/models/llama-v3p1-8b-instruct",
    protocol      = "openai",
    free          = FALSE
  ),
  deepseek = list(
    label         = "DeepSeek",
    env_var       = "DEEPSEEK_API_KEY",
    base_url      = "https://api.deepseek.com/chat/completions",
    default_model = "deepseek-chat",
    protocol      = "openai",
    free          = FALSE
  ),
  perplexity = list(
    label         = "Perplexity AI",
    env_var       = "PERPLEXITY_API_KEY",
    base_url      = "https://api.perplexity.ai/chat/completions",
    default_model = "llama-3.1-sonar-small-128k-online",
    protocol      = "openai",
    free          = FALSE
  ),
  xai = list(
    label         = "xAI Grok",
    env_var       = "XAI_API_KEY",
    base_url      = "https://api.x.ai/v1/chat/completions",
    default_model = "grok-2-latest",
    protocol      = "openai",
    free          = FALSE
  ),
  ai21 = list(
    label         = "AI21 Labs (Jamba)",
    env_var       = "AI21_API_KEY",
    base_url      = "https://api.ai21.com/studio/v1/chat/completions",
    default_model = "jamba-1.5-mini",
    protocol      = "openai",
    free          = FALSE
  ),
  cerebras = list(
    label         = "Cerebras (fast inference, free tier)",
    env_var       = "CEREBRAS_API_KEY",
    base_url      = "https://api.cerebras.ai/v1/chat/completions",
    default_model = "llama-3.3-70b",
    protocol      = "openai",
    free          = TRUE
  ),

  # -- Local / Self-hosted -----------------------------------------------------
  ollama = list(
    label         = "Ollama (local, free)",
    env_var       = "",
    base_url      = "http://localhost:11434/api/chat",
    default_model = "llama3.2",
    protocol      = "ollama",
    free          = TRUE
  ),
  lmstudio = list(
    label         = "LM Studio (local, free)",
    env_var       = "",
    base_url      = "http://localhost:1234/v1/chat/completions",
    default_model = "local-model",
    protocol      = "openai",
    free          = TRUE
  ),
  jan = list(
    label         = "Jan (local, free)",
    env_var       = "",
    base_url      = "http://localhost:1337/v1/chat/completions",
    default_model = "llama3.2-3b-instruct",
    protocol      = "openai",
    free          = TRUE
  ),
  llamacpp = list(
    label         = "llama.cpp server (local, free)",
    env_var       = "",
    base_url      = "http://localhost:8080/v1/chat/completions",
    default_model = "local-model",
    protocol      = "openai",
    free          = TRUE
  ),
  koboldcpp = list(
    label         = "KoboldCpp (local, free)",
    env_var       = "",
    base_url      = "http://localhost:5001/v1/chat/completions",
    default_model = "local-model",
    protocol      = "openai",
    free          = TRUE
  ),
  textgenwebui = list(
    label         = "Text Generation WebUI (local, free)",
    env_var       = "",
    base_url      = "http://localhost:5000/v1/chat/completions",
    default_model = "local-model",
    protocol      = "openai",
    free          = TRUE
  ),

  # -- Custom / Any OpenAI-compatible endpoint ----------------------------------
  custom = list(
    label         = "Custom / Any OpenAI-compatible endpoint",
    env_var       = "LLM_API_KEY",
    base_url      = "",          # user must supply via lmi_set_api_key()
    default_model = "local-model",
    protocol      = "openai",
    free          = TRUE
  )
)


#' Configure the API key and LLM provider for llmimpute
#'
#' @description
#' Sets the API key and LLM provider used by LLM-mode imputation. Supports
#' cloud APIs (Anthropic 'Claude', OpenAI, Google Gemini, Groq, Mistral,
#' Cohere, OpenRouter, Together AI, Fireworks AI, DeepSeek, Perplexity,
#' xAI Grok, AI21 Labs, Cerebras) and local servers (Ollama, LM Studio,
#' Jan, llama.cpp, KoboldCpp, Text Generation WebUI). Any other
#' OpenAI-compatible endpoint can be used via \code{provider = "custom"}
#' with a \code{base_url}.
#'
#' If no API key is configured, \code{\link{lmi_impute}} automatically falls
#' back to the offline statistical engine. The package is fully functional
#' without any API key.
#'
#' @param api_key Character string. Your API key. Not required for local
#'   providers (Ollama, LM Studio, Jan, llama.cpp, KoboldCpp,
#'   Text Generation WebUI). If \code{NULL}, the function reads from the
#'   provider's environment variable.
#' @param provider Character string. Provider name. One of:
#'   \code{"anthropic"}, \code{"openai"}, \code{"gemini"}, \code{"groq"},
#'   \code{"mistral"}, \code{"cohere"}, \code{"openrouter"},
#'   \code{"together"}, \code{"fireworks"}, \code{"deepseek"},
#'   \code{"perplexity"}, \code{"xai"}, \code{"ai21"}, \code{"cerebras"},
#'   \code{"ollama"}, \code{"lmstudio"}, \code{"jan"}, \code{"llamacpp"},
#'   \code{"koboldcpp"}, \code{"textgenwebui"}, or \code{"custom"}.
#'   Default \code{"anthropic"}.
#' @param base_url Character string. Required only for \code{"custom"}.
#'   For local providers you can override the default port here too,
#'   e.g. \code{base_url = "http://localhost:9000/v1/chat/completions"}.
#' @param .session Logical. Store for the current session only (default
#'   \code{TRUE}).
#'
#' @return Invisibly returns the API key string (or \code{""} for keyless
#'   local providers).
#'
#' @seealso \code{\link{lmi_providers}}, \code{\link{lmi_set_model}},
#'   \code{\link{lmi_impute}}
#'
#' @examples
#' \dontrun{
#' ## Cloud APIs
#' lmi_set_api_key("sk-ant-...",  provider = "anthropic")
#' lmi_set_api_key("sk-...",      provider = "openai")
#' lmi_set_api_key("AIza...",     provider = "gemini")   # free tier
#' lmi_set_api_key("gsk_...",     provider = "groq")     # free tier
#' lmi_set_api_key("sk-or-...",   provider = "openrouter") # free models
#' lmi_set_api_key("...",         provider = "deepseek")
#' lmi_set_api_key("...",         provider = "cerebras") # free tier
#'
#' ## Local servers (no key needed)
#' lmi_set_api_key(provider = "ollama")
#' lmi_set_api_key(provider = "lmstudio")
#' lmi_set_api_key(provider = "jan")
#' lmi_set_api_key(provider = "llamacpp")
#' lmi_set_api_key(provider = "koboldcpp")
#' lmi_set_api_key(provider = "textgenwebui")
#'
#' ## Any OpenAI-compatible endpoint
#' lmi_set_api_key("mykey", provider = "custom",
#'                 base_url = "http://my-server:8000/v1/chat/completions")
#'
#' ## Override local port
#' lmi_set_api_key(provider = "ollama",
#'                 base_url = "http://localhost:11435/api/chat")
#' }
#'
#' @export
lmi_set_api_key <- function(api_key  = NULL,
                             provider = "anthropic",
                             base_url = NULL,
                             .session = TRUE) {
  provider <- tolower(trimws(provider))
  if (!provider %in% names(.lmi_providers))
    cli::cli_abort(c(
      "Unknown provider {.val {provider}}.",
      "i" = "Run {.fun lmi_providers} to see all supported providers.",
      "i" = "Use {.code provider = 'custom'} with {.arg base_url} for any \
             OpenAI-compatible endpoint."
    ))

  pinfo <- .lmi_providers[[provider]]

  # custom requires a base_url
  if (provider == "custom" &&
        (is.null(base_url) || nchar(trimws(base_url)) == 0L))
    cli::cli_abort(c(
      "{.code provider = 'custom'} requires a {.arg base_url}.",
      "i" = 'E.g. {.code base_url = "http://localhost:8000/v1/chat/completions"}'
    ))

  # store custom or overridden base_url
  if (!is.null(base_url) && nchar(trimws(base_url)) > 0L)
    options(llmimpute.base_url = trimws(base_url))
  else
    options(llmimpute.base_url = pinfo$base_url)

  # local / no-key providers
  is_local <- nchar(pinfo$env_var) == 0L
  if (is_local && is.null(api_key)) {
    options(llmimpute.api_key  = "",
            llmimpute.provider = provider)
    if (is.null(getOption("llmimpute.model_set_by_user")))
      options(llmimpute.model = pinfo$default_model)
    cli::cli_inform(c(
      "v" = "Provider set to {.val {pinfo$label}} (no API key required).",
      "i" = "Default model: {.val {lmi_get_model()}}. \
             Change with {.fun lmi_set_model}.",
      "i" = "Base URL: {.url {getOption('llmimpute.base_url')}}."
    ))
    return(invisible(""))
  }

  # resolve key from env var if not supplied
  if (is.null(api_key)) {
    api_key <- Sys.getenv(pinfo$env_var, unset = NA_character_)
    if (is.na(api_key) || nchar(trimws(api_key)) == 0L)
      cli::cli_abort(c(
        "No API key found for provider {.val {provider}}.",
        "i" = "Supply one: {.code lmi_set_api_key('YOUR_KEY', \
               provider = '{provider}')}",
        "i" = "Or set {.envvar {pinfo$env_var}} in your {.file .Renviron}."
      ))
  }

  if (!is.character(api_key) || length(api_key) != 1L ||
        nchar(trimws(api_key)) == 0L)
    cli::cli_abort("{.arg api_key} must be a non-empty character string.")

  options(llmimpute.api_key  = api_key,
          llmimpute.provider = provider)

  if (is.null(getOption("llmimpute.model_set_by_user")))
    options(llmimpute.model = pinfo$default_model)

  cli::cli_inform(c(
    "v" = "API key set for {.val {pinfo$label}} (session only).",
    "i" = "Default model: {.val {lmi_get_model()}}. \
           Change with {.fun lmi_set_model}."
  ))
  invisible(api_key)
}


#' @keywords internal
.lmi_get_api_key <- function() {
  key <- getOption("llmimpute.api_key", default = NULL)
  if (!is.null(key)) return(key)   # "" is valid for local providers

  # auto-detect from any known env var
  for (nm in names(.lmi_providers)) {
    ev <- .lmi_providers[[nm]]$env_var
    if (nchar(ev) == 0L) next
    val <- Sys.getenv(ev, unset = "")
    if (nchar(trimws(val)) > 0L) {
      p <- .lmi_providers[[nm]]
      options(llmimpute.provider = nm,
              llmimpute.api_key  = val,
              llmimpute.base_url = p$base_url,
              llmimpute.model    = p$default_model)
      return(val)
    }
  }

  cli::cli_abort(c(
    "No LLM API key configured.",
    "i" = "Call {.fun lmi_set_api_key} with your key and provider.",
    "i" = "Free cloud options: Groq ({.envvar GROQ_API_KEY}), \
           Gemini ({.envvar GEMINI_API_KEY}), \
           OpenRouter ({.envvar OPENROUTER_API_KEY}), \
           Cerebras ({.envvar CEREBRAS_API_KEY}).",
    "i" = "Free local options (no key): Ollama, LM Studio, Jan, llama.cpp.",
    "i" = "For offline imputation: {.code lmi_impute(df, offline = TRUE)}."
  ))
}


#' @keywords internal
.lmi_get_provider <- function() {
  getOption("llmimpute.provider", default = "anthropic")
}

#' @keywords internal
.lmi_get_base_url <- function() {
  url <- getOption("llmimpute.base_url", default = NULL)
  if (!is.null(url) && nchar(url) > 0L) return(url)
  p <- .lmi_get_provider()
  .lmi_providers[[p]]$base_url
}

#' @keywords internal
.lmi_get_protocol <- function() {
  p <- .lmi_get_provider()
  .lmi_providers[[p]]$protocol %||% "openai"
}


#' List all supported LLM providers
#'
#' @description
#' Prints every LLM provider supported by \code{\link{lmi_impute}}, grouped
#' into cloud APIs, local servers, and custom endpoints, with free-tier
#' indicators and required environment variables.
#'
#' @return Invisibly returns a character vector of provider names.
#'
#' @examples
#' lmi_providers()
#'
#' @seealso \code{\link{lmi_set_api_key}}, \code{\link{lmi_models}}
#' @export
lmi_providers <- function() {
  cloud  <- c("anthropic","openai","gemini","groq","mistral","cohere",
              "openrouter","together","fireworks","deepseek","perplexity",
              "xai","ai21","cerebras")
  local  <- c("ollama","lmstudio","jan","llamacpp","koboldcpp","textgenwebui")
  custom <- "custom"

  .print_group <- function(nms) {
    for (nm in nms) {
      p        <- .lmi_providers[[nm]]
      free_tag <- if (isTRUE(p$free)) " [free]" else ""
      env_tag  <- if (nchar(p$env_var) > 0L)
        paste0("env: ", p$env_var) else "no key required"
      cli::cli_bullets(c("*" = paste0(
        nm, " - ", p$label, free_tag, "\n",
        "    model: ", p$default_model, " | ", env_tag
      )))
    }
  }

  cli::cli_h1("Supported LLM providers for lmi_impute()")
  cli::cli_h2("Cloud APIs")
  .print_group(cloud)
  cli::cli_h2("Local servers (no key required)")
  .print_group(local)
  cli::cli_h2("Custom / any OpenAI-compatible endpoint")
  cli::cli_bullets(c("*" = paste0(
    'custom - supply any base_url\n',
    '    e.g. lmi_set_api_key("key", provider = "custom",\n',
    '           base_url = "http://my-server:8000/v1/chat/completions")'
  )))

  cli::cli_inform(c(
    "i" = "Configure: {.code lmi_set_api_key('KEY', provider = 'groq')}",
    "i" = "Local:     {.code lmi_set_api_key(provider = 'lmstudio')}"
  ))
  invisible(names(.lmi_providers))
}


#' Set the LLM model used for imputation
#'
#' @description
#' Sets or retrieves the model identifier used by \code{\link{lmi_impute}}
#' in LLM mode. The default model is determined by the active provider.
#' Use \code{\link{lmi_models}} to see recommended models per provider.
#'
#' @param model Character string. A valid model identifier for the active
#'   provider. If \code{NULL}, returns the current model without changing it.
#'
#' @return Invisibly returns the active model string.
#'
#' @seealso \code{\link{lmi_set_api_key}}, \code{\link{lmi_models}}
#'
#' @examples
#' lmi_get_model()
#'
#' \dontrun{
#' lmi_set_model("gpt-4o-mini")
#' lmi_set_model("gemini-1.5-flash")
#' lmi_set_model("llama-3.3-70b-versatile")
#' lmi_set_model("deepseek-chat")
#' lmi_set_model("llama3.2")        # Ollama local
#' }
#'
#' @export
lmi_set_model <- function(model = NULL) {
  if (is.null(model)) return(invisible(lmi_get_model()))
  if (!is.character(model) || length(model) != 1L ||
        nchar(trimws(model)) == 0L)
    cli::cli_abort("{.arg model} must be a single non-empty character string.")
  options(llmimpute.model            = model,
          llmimpute.model_set_by_user = TRUE)
  cli::cli_inform(c("v" = "Model set to {.val {model}}."))
  invisible(model)
}


#' @rdname lmi_set_model
#' @export
lmi_get_model <- function() {
  getOption("llmimpute.model", default = "claude-sonnet-4-20250514")
}
