# the file the platform reads after each run to learn whether the alert is met
alertStateFileName <- "moveapps-alert-state.json"

# the alert state of the current run; `alert()` sets it, the run writes it
.alertState <- new.env(parent = emptyenv())

# every run starts as not met, so an old alert never leaks into the next run
resetAlertState <- function() {
  .alertState$met <- FALSE
  .alertState$text <- NULL
}

# `state` is anything with `met` and `text` (the package env, or a list of a Shiny session);
# a not met state carries no text
writeAlertState <- function(state) {
  content <- list(met = isTRUE(state$met))
  if (content$met) {
    content$text <- state$text
  }
  jsonlite::write_json(content, moveapps::appArtifactPath(alertStateFileName), auto_unbox = TRUE)
}

#' Raise an Alert
#'
#' Marks the alert of this run as met. The platform then mails the \code{text} to the recipients
#' of the alert (if the workflow's schedule asks for it). Call it from \code{rFunction} when your
#' alert condition holds; without a call the alert counts as not met.
#'
#' @param text Character string with the alert message. Defaults to an empty message.
#'
#' @return No explicit return value; the alert is written once the run succeeded.
#'
#' @examples
#' \dontrun{
#' rFunction <- function(data, threshold) {
#'   if (nrow(data) > threshold) {
#'     moveapps::alert("More locations than expected")
#'   }
#'   data
#' }
#' }
#'
#' @export
alert <- function(text = "") {
  if (!is.character(text) || length(text) != 1) {
    stop("alert() needs the text as one string")
  }
  # inside a Shiny session the alert belongs to that session: every session reports its own
  session <- if (requireNamespace("shiny", quietly = TRUE)) shiny::getDefaultReactiveDomain() else NULL
  if (is.null(session)) {
    .alertState$met <- TRUE
    .alertState$text <- text
  } else {
    session$userData$maAlert <- list(met = TRUE, text = text)
  }
  invisible(NULL)
}
