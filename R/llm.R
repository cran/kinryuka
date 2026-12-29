#' Ask a large language model to comment on an analysis
#'
#' Sends a prompt to a chat completion endpoint and returns the reply as
#' text. It is an optional convenience for turning the tables produced by the
#' rest of the package into a drafted narrative; nothing else in the package
#' depends on it, and no analytic result is affected by whether it is used.
#'
#' The request is made with \pkg{httr} and \pkg{jsonlite}, which must be
#' installed. No key is read from or written to disk by this function: the
#' key is taken from the \code{api_key} argument, which by default reads the
#' \code{KINRYUKA_API_KEY} environment variable. The key is never echoed,
#' logged or returned.
#'
#' Calling this function contacts a third-party service of the user's
#' choosing, which may charge for the request and will receive the contents
#' of \code{prompt}. Nothing is sent unless the function is called with a
#' key.
#'
#' @param prompt Character string, the prompt to send.
#' @param provider One of \code{"gemini"}, \code{"openai"} or \code{"groq"}.
#' @param api_key Character string with the API key. Defaults to the
#'   \code{KINRYUKA_API_KEY} environment variable.
#' @param model Character string naming the model. \code{NULL}, the default,
#'   uses a current general-purpose model for the chosen provider.
#' @param timeout Numeric, request timeout in seconds. Default 60.
#'
#' @return A list with \code{ok} (logical), \code{text} (the reply, or
#'   \code{NA_character_} on failure) and \code{message} (a short diagnostic
#'   when \code{ok} is \code{FALSE}).
#'
#' @examples
#' # Without a key the function returns a flagged result and sends nothing.
#' res <- llm_advice("Summarise this table.", api_key = "")
#' res$ok
#' res$message
#'
#' \dontrun{
#' # With a key, the prompt is sent to the chosen provider.
#' Sys.setenv(KINRYUKA_API_KEY = "your-key")
#' out <- llm_advice(
#'   "Two districts share a food security index of 62 but differ in poverty. Why?",
#'   provider = "openai"
#' )
#' cat(out$text)
#' }
#'
#' @export
llm_advice <- function(prompt,
                       provider = c("gemini", "openai", "groq"),
                       api_key = Sys.getenv("KINRYUKA_API_KEY"),
                       model = NULL,
                       timeout = 60) {
  provider <- match.arg(provider)

  if (!is.character(prompt) || length(prompt) != 1L || !nzchar(prompt)) {
    return(list(ok = FALSE, text = NA_character_,
                message = "`prompt` must be a single non-empty string."))
  }
  if (!nzchar(api_key)) {
    return(list(ok = FALSE, text = NA_character_,
                message = "No API key supplied; set `api_key` or the KINRYUKA_API_KEY environment variable."))
  }
  if (!requireNamespace("httr", quietly = TRUE) ||
      !requireNamespace("jsonlite", quietly = TRUE)) {
    return(list(ok = FALSE, text = NA_character_,
                message = "Packages 'httr' and 'jsonlite' are required for this function."))
  }

  default_model <- switch(provider,
    gemini = "gemini-2.5-flash",
    openai = "gpt-4o-mini",
    groq   = "llama-3.3-70b-versatile"
  )
  model <- if (is.null(model)) default_model else model

  response <- tryCatch({
    if (provider == "gemini") {
      url <- paste0(
        "https://generativelanguage.googleapis.com/v1beta/models/",
        model, ":generateContent"
      )
      httr::POST(
        url,
        httr::add_headers(`x-goog-api-key` = api_key),
        httr::content_type_json(),
        body = jsonlite::toJSON(
          list(contents = list(list(parts = list(list(text = prompt))))),
          auto_unbox = TRUE
        ),
        httr::timeout(timeout)
      )
    } else {
      url <- if (provider == "openai") {
        "https://api.openai.com/v1/chat/completions"
      } else {
        "https://api.groq.com/openai/v1/chat/completions"
      }
      httr::POST(
        url,
        httr::add_headers(Authorization = paste("Bearer", api_key)),
        httr::content_type_json(),
        body = jsonlite::toJSON(
          list(
            model = model,
            messages = list(list(role = "user", content = prompt))
          ),
          auto_unbox = TRUE
        ),
        httr::timeout(timeout)
      )
    }
  }, error = function(e) e)

  if (inherits(response, "error")) {
    return(list(ok = FALSE, text = NA_character_,
                message = paste("Request failed:", conditionMessage(response))))
  }
  if (httr::status_code(response) >= 300L) {
    return(list(ok = FALSE, text = NA_character_,
                message = paste("Provider returned HTTP status",
                                httr::status_code(response))))
  }

  parsed <- tryCatch(
    httr::content(response, as = "parsed", type = "application/json"),
    error = function(e) NULL
  )
  text <- tryCatch({
    if (provider == "gemini") {
      parsed$candidates[[1]]$content$parts[[1]]$text
    } else {
      parsed$choices[[1]]$message$content
    }
  }, error = function(e) NULL)

  if (is.null(text) || !nzchar(text)) {
    return(list(ok = FALSE, text = NA_character_,
                message = "The provider returned no usable text."))
  }

  list(ok = TRUE, text = text, message = "")
}
