
#' Execute MoveApps Application
#'
#' Simulates the execution of a MoveApps application by loading configuration,
#' reading input data, executing the main R function, and storing the result.
#' This function is the primary entry point for running MoveApps applications
#' in a production environment.
#'
#' @param args The settings handed to \code{rFunction}. Defaults to the
#'   \code{\link{configuration}}. Pass your own list during local development, e.g.
#'   the configuration with personal credentials instead of the ones in
#'   \code{app-configuration.json}.
#'
#' @return No explicit return value. The function performs side effects including
#'   reading input data, executing the application function, and writing output files.
#'   In case of errors, the function logs the error and stores it to an error file
#'   before re-throwing the exception.
#'
#' @details The function performs the following operations in sequence:
#' \enumerate{
#'   \item Sets the system timezone to UTC for consistent time handling
#'   \item Loads application configuration using \code{\link{configuration}}, unless \code{args} are given
#'   \item Reads input data from the source file using \code{\link{readInput}}
#'   \item Adds the input data to the configuration arguments if data exists
#'   \item Executes the main application function (\code{rFunction}) with the arguments
#'   \item Stores the execution result to the output file using \code{\link{storeResult}}
#'   \item Handles any errors by logging them and storing to an error file
#' }
#'
#' The function expects the following to be available in the environment:
#' \itemize{
#'   \item \code{rFunction}: The main application function to be executed
#'   \item Environment variables configured for file paths (via \code{\link{sourceFile}},
#'         \code{\link{outputFile}}, \code{\link{errorFile}})
#' }
#'
#' @section Error Handling:
#' All errors are caught, logged using \code{print()}, and stored to the error file
#' specified by the \code{ERROR_FILE} environment variable. After logging, the
#' original exception is re-thrown to maintain proper error propagation.
#'
#' @seealso
#' \code{\link{configuration}} for loading app configuration,
#' \code{\link{readInput}} for reading input data,
#' \code{\link{storeResult}} for storing output,
#' \code{\link{sourceFile}}, \code{\link{outputFile}}, \code{\link{errorFile}} for file paths,
#' \code{\link{storeToFile}} for error logging
#'
#' @examples
#' \dontrun{
#' # Set up environment variables
#' Sys.setenv(SOURCE_FILE = "input.rds")
#' Sys.setenv(OUTPUT_FILE = "output.rds")
#' Sys.setenv(ERROR_FILE = "error.log")
#' Sys.setenv(CONFIGURATION = '{"param1": "value1"}')
#'
#' # Define the main application function
#' rFunction <- function(data, param1) {
#'   # Your app logic here
#'   return(processed_data)
#' }
#'
#' # Run the application
#' runMoveAppsApp()
#'
#' # Run the application with a personal password instead of the configured one
#' args <- configuration()
#' args[["password"]] <- Sys.getenv("MOVEBANK_PASSWORD")
#' runMoveAppsApp(args)
#' }
#'
#' @export
# simulate an app run on moveapps.org
runMoveAppsApp <- function(args = moveapps::configuration()) {
    tryCatch(
    {
        Sys.setenv(tz="UTC")

        # loads the default configuration here: inside the error handler, before the input
        force(args)
        data <- moveapps::readInput(moveapps::sourceFile())
        if (!is.null(data)) {
            args[["data"]] <- data
        }

        # alert() calls of rFunction count for this run only
        resetAlertState()
        result <- do.call(rFunction, args)
        moveapps::storeResult(result, moveapps::outputFile())
        # only a successful run reports its alert
        writeAlertState(.alertState)
    },
    error = function(e)
    {
        # error handler picks up where error was generated
        print(paste("ERROR: ", e))
        moveapps::storeToFile(e, moveapps::errorFile())
        stop(e) # re-throw the exception
    })
}

#' Create MoveApps Shiny User Interface
#'
#' Creates the user interface for a MoveApps Shiny application simulation.
#' This function builds a fluid page layout with necessary JavaScript files,
#' CSS styles, UI components for the Shiny module interface, and WebSocket
#' connectivity enhancements for stable long-running operations.
#'
#' @param request A Shiny HTTP request object. A request without \code{_state_id_} is
#'   redirected to the stored settings, if there are any.
#'
#' @return A \code{\link[shiny]{fluidPage}} object containing the complete Shiny UI layout
#'   with embedded JavaScript files, CSS styles, module interface, and
#'   bookmark functionality; or a redirect (\code{\link[shiny]{httpResponse}}) to the
#'   stored settings.
#'
#' @details The function creates a UI that includes the following components:
#' \itemize{
#'   \item WebSocket keep-alive JavaScript fix and associated CSS for connection stability
#'   \item Custom JavaScript for extracting Shiny input values to JSON format
#'   \item Custom JavaScript showing a warning while changed settings are not stored yet
#'   \item The main Shiny module user interface via \code{shinyModuleUserInterface}
#'   \item WebSocket heartbeat text output for maintaining connection during long operations
#'   \item A button for restoring the default settings of this App (after confirmation)
#'   \item A bookmark button for saving application settings with custom styling
#' }
#'
#' The WebSocket fixes are implemented to address known issues with Shiny
#' WebSocket connections timing out during long-running operations, which is
#' common in data processing applications.
#'
#' @section Required Functions:
#' This function expects the following to be defined by the app developer:
#' \itemize{
#'   \item \code{shinyModuleUserInterface}: Function that returns the UI for the app's Shiny module
#' }
#'
#' @section Static Resources:
#' The function loads the following bundled resources:
#' \itemize{
#'   \item \code{ws-keep-alive-fix.js}: JavaScript for WebSocket connection maintenance
#'   \item \code{ws-keep-alive-fix.css}: CSS styles for WebSocket fix components
#'   \item \code{setting-values.js}: JavaScript reading the value of a setting the way shiny sends it to the server
#'   \item \code{extract-inputs.js}: JavaScript for extracting input values to JSON
#'   \item \code{unsaved-settings-warning.js}: JavaScript for the warning about not yet stored settings
#' }
#'
#' @seealso
#' \code{\link{createMoveAppsShinyServer}} for the corresponding server function,
#' \code{\link[shiny]{fluidPage}}, \code{\link[shiny]{includeScript}}, \code{\link[shiny]{includeCSS}},
#' \code{\link[shiny]{textOutput}}, \code{\link[shiny]{bookmarkButton}}
#'
#' @examples
#' \dontrun{
#' # Define the module UI function
#' shinyModuleUserInterface <- function(id) {
#'   ns <- NS(id)
#'   tagList(
#'     sliderInput(ns("slider"), "Value:", min = 1, max = 100, value = 50),
#'     plotOutput(ns("plot"))
#'   )
#' }
#'
#' # Use in a Shiny application
#' ui <- createMoveAppsShinyUI
#' server <- createMoveAppsShinyServer
#' shinyApp(ui = ui, server = server)
#' }
#'
#' @export
createMoveAppsShinyUI <- function(request) {
  # restore the stored settings before any session starts (see `restoreRedirect()`)
  redirect <- restoreRedirect(request)
  if (!is.null(redirect)) {
    return(redirect)
  }

  fluidPage(
    # include JS/CSS bundled into this R package
    # kudos: https://shiny.posit.co/r/articles/build/packaging-javascript/
    includeScript(system.file("shiny-apps/www/ws-keep-alive-fix.js", package = "moveapps")),
    includeCSS(system.file("shiny-apps/www/ws-keep-alive-fix.css", package = "moveapps")),
    includeScript(system.file("shiny-apps/www/setting-values.js", package = "moveapps")),
    includeScript(system.file("shiny-apps/www/extract-inputs.js", package = "moveapps")),
    includeScript(system.file("shiny-apps/www/unsaved-settings-warning.js", package = "moveapps")),
    includeScript(system.file("shiny-apps/www/reload-page.js", package = "moveapps")),
    includeScript(system.file("shiny-apps/www/run-markers.js", package = "moveapps")),
    includeScript(system.file("shiny-apps/www/storing-notice.js", package = "moveapps")),
    
    # ws-heartbeat fix
    # kudos: https://github.com/rstudio/shiny/issues/2110#issuecomment-419971302
    textOutput("ws_heartbeat"),
    
    # store the current state (as a shiny bookmark) or restore the default settings of this App
    tags$div(
      style = "display: flex; justify-content: flex-end; gap: 0.5em;",
      # shown by `unsaved-settings-warning.js` while the settings differ from the stored ones
      tags$span(id = "ma_unsaved_settings", role = "status", style = "display: none; align-self: center; font-weight: bold; color: #ff8c00;", shiny::icon(name = "triangle-exclamation"), "Changed settings are not stored yet. Click 'Store settings' to keep them for future runs of the workflow."),
      # shown by `storing-notice.js` while storing the result takes longer
      tags$span(id = "ma_storing_result", role = "status", style = "display: none; align-self: center; white-space: nowrap;", "Saving the result\u2026"),
      shiny::actionButton(inputId = 'ma_restore_defaults', label = "Restore default settings", title = "Click here to delete the stored settings and reset all settings to the default values of this App", class = "btn btn-outline-secondary", style = "margin: 0;"),
      bookmarkButton(id = 'ma_bookmark', label="Store settings", title="Click here to store the current chosen settings for future runs of the workflow",class="btn btn-outline-success", style = "margin: 0;")
    ),
    
    # functions (`shinyModuleUserInterface()` and `shinyModule()`) provided by the app developer
    shinyModuleUserInterface("shinyModule")
  )
}

#' Upload a Just Saved Bookmark
#'
#' Runs once shiny saved a bookmark: moves it to the "latest" location and pushes the whole
#' directory to MoveApps.
#' @param url The bookmark URL shiny hands to \code{onBookmarked()}.
#' @param session A Shiny session object.
#' @return \code{TRUE} if the bookmark was saved and uploaded.
#' @noRd
onSettingsBookmarked <- function(url, session) {
  stored <- moveapps::saveBookmarkAsLatest(url) && moveapps::notifyPushBookmarkDir()
  if (stored) {
    # a reload (e.g. F5) of this page restores the settings just stored
    shiny::updateQueryString(queryString = "?_state_id_=latest", mode = "replace", session = session)
    # hides the warning about not yet stored settings
    session$sendCustomMessage("ma-settings-stored", list())
  }
  stored
}

#' Create MoveApps Shiny Server Function
#'
#' Implements the server logic for a MoveApps Shiny application simulation.
#' This function handles data reading, module execution, bookmark management,
#' result storage, error handling, and WebSocket connectivity management for
#' the Shiny application.
#'
#' @param input Standard Shiny server input object containing reactive values
#'   from UI components.
#' @param output Standard Shiny server output object for sending data to the UI.
#' @param session Standard Shiny server session object for managing the user session,
#'   including bookmarks, custom messages, and application lifecycle.
#'
#' @return No explicit return value. The function sets up reactive observers
#'   and handles all server-side logic through side effects including file I/O,
#'   bookmark management, and application state management.
#'
#' @details The function performs the following operations:
#' \itemize{
#'   \item Reads input data using \code{\link{readInput}} from the configured source file
#'   \item Calls the Shiny module (\code{shinyModule}) with data if available
#'   \item Automatically restores bookmarks from previous sessions on startup and shows the warning
#'     about not yet stored settings for stored settings which do not fit the current input data
#'     (see \code{\link{ignoreNotApplicableSettings}})
#'   \item Handles bookmark creation when the bookmark button is clicked and shows the
#'     warning about not yet stored settings again if the bookmark could not be saved or uploaded
#'   \item Asks for confirmation when the restore-defaults button is clicked, then reloads this App
#'     with its default settings, which then replace the stored settings
#'   \item Extracts and saves Shiny input values as JSON (documenting the settings of this App in
#'     the workflow) at the start, again once this App finished starting, and whenever the settings
#'     are stored
#'   \item Stores the result as the output of this App whenever it changes, after the UI shows the
#'     change; ends the session if this fails
#'   \item Implements WebSocket heartbeat mechanism for connection stability
#'   \item Provides comprehensive error handling with logging and appropriate app termination
#' }
#'
#' @section Bookmark Management:
#' The function implements a dual bookmarking system:
#' \itemize{
#'   \item Native Shiny RDS bookmarking for session restoration
#'   \item Custom JSON bookmarking for external access to input values
#'   \item Automatic bookmark restoration on application startup
#'   \item Restoring the default settings of this App via \code{\link{restoreDefaultSettings}}
#'   \item Detecting stored settings which do not fit the current input data via
#'     \code{\link{ignoreNotApplicableSettings}}
#'   \item Exclusion of the SDK's buttons and internal inputs (WebSocket heartbeat, JSON
#'     extraction, startup settings) from saved state
#' }
#'
#' @section Error Handling:
#' Errors are handled with different strategies based on error codes:
#' \itemize{
#'   \item Error code 10: Triggers application termination via \code{\link[shiny]{stopApp}}
#'   \item Other errors: Logged and re-thrown for proper error propagation
#'   \item All errors are stored to the error file for debugging
#' }
#'
#' @section Required Functions:
#' This function expects the following to be defined by the app developer:
#' \itemize{
#'   \item \code{shinyModule}: The main Shiny module server function
#' }
#'
#' @seealso
#' \code{\link{createMoveAppsShinyUI}} for the corresponding UI function,
#' \code{\link{readInput}} for data input,
#' \code{\link{storeResult}} for result storage,
#' \code{\link{restoreShinyBookmark}}, \code{\link{restoreDefaultSettings}}, \code{\link{ignoreNotApplicableSettings}}, \code{\link{saveBookmarkAsLatest}}, \code{\link{saveInputAsJson}} for bookmark management,
#' \code{\link{storeToFile}} for error logging,
#' \code{\link{notifyDone}}, \code{\link{notifyPushBookmark}}, \code{\link{notifyPushBookmarkDir}} for external notifications
#'
#' @examples
#' \dontrun{
#' # Define the module server function
#' shinyModule <- function(input, output, session, data = NULL) {
#'   output$plot <- renderPlot({
#'     plot(1:input$slider)
#'   })
#'
#'   return(reactive({
#'     # Return processed data
#'     list(slider_value = input$slider, timestamp = Sys.time())
#'   }))
#' }
#'
#' # Use in a Shiny application
#' ui <- createMoveAppsShinyUI
#' server <- createMoveAppsShinyServer
#' shinyApp(ui = ui, server = server, enableBookmarking = "server")
#' }
#'
#' @export
createMoveAppsShinyServer <- function(input, output, session) {
  # set in `onBookmarked()` once the settings are saved and uploaded
  settingsStored <- FALSE
  # store the current settings (as a shiny bookmark and as JSON); returns whether this succeeded
  storeSettings <- function() {
    settingsStored <<- FALSE
    # call the (native shiny) RDS bookmarking; errors are caught (and shown as a notification) by shiny itself
    session$doBookmark()
    if (settingsStored) {
      # call the (custom MoveApps) JSON bookmarking
      session$sendCustomMessage("extract-shiny-input", list())
    } else {
      logger.error("[bookmark] Could not store the settings")
      # shows the warning about not yet stored settings (again)
      session$sendCustomMessage("ma-settings-not-stored", list())
    }
    settingsStored
  }

  tryCatch(
  {
    data <- moveapps::readInput(moveapps::sourceFile())
    shinyModuleArgs <- c(shinyModule, "shinyModule")
    if (!is.null(data)) {
      shinyModuleArgs[["data"]] <- data
    }

    result <- do.call(callModule, shinyModuleArgs)

    # set at the start if the user asked for the default settings; they are stored once this App
    # finished starting (see below)
    defaultsRequested <- FALSE
    # set at the start if this page only reloads to restore the stored settings
    pageReloading <- FALSE
    # TRUE once this App finished starting; the result is reported from then on. The page before the
    # restore reload would report the result of the default settings (a 0-byte artifact, measured with
    # Open Street Map) and the run must not end with it
    runStarted <- shiny::reactiveVal(FALSE)
    observeEvent(
      session,
      {
        startState <- moveapps::restoreShinyBookmark(session)
        defaultsRequested <<- identical(startState, "defaults")
        pageReloading <<- identical(startState, "reloading")
        # `input.json` documents the settings of this App in the workflow (also if they were never
        # stored): write it right away, and again once this App finished starting (see below).
        # A page which is reloading still shows the settings before the restore, and requested
        # default settings are documented once they are stored: nothing to document yet
        if (identical(startState, "none")) {
          session$sendCustomMessage("extract-shiny-input", list())
        }
      },
      once = TRUE
    )

    # Need to exclude the buttons and the SDK's internal inputs from being bookmarked
    setBookmarkExclude(c("ma_bookmark", "ma_restore_defaults", "ma_restore_defaults_confirm", "heartbeat", "shiny_input_json", "ma_startup_settings"))
    # Once this App finished starting (reported by `unsaved-settings-warning.js` with the ids of all
    # settings shown in the UI): store requested default settings, or show the warning for stored
    # settings which do not fit the input data
    observeEvent(input$ma_startup_settings, {
      onStartupFinished(session, input$ma_startup_settings, defaultsRequested, storeSettings)
      if (!pageReloading) runStarted(TRUE)
    })
    # Ask for confirmation before deleting the stored settings
    observeEvent(input$ma_restore_defaults, {
      shiny::showModal(shiny::modalDialog(
        title = "Restore default settings?",
        "All settings are reset to the default values of this App. Your stored settings are deleted and can't be recovered.",
        footer = shiny::tagList(
          shiny::modalButton(label = "Cancel"),
          shiny::actionButton(inputId = "ma_restore_defaults_confirm", label = "Restore defaults", class = "btn btn-danger")
        ),
        easyClose = TRUE
      ))
    })
    # Reload the UI with the default values of this App, which then replace the stored settings
    observeEvent(input$ma_restore_defaults_confirm, {
      shiny::removeModal()
      moveapps::restoreDefaultSettings(session)
    })
    # Trigger bookmarking with button (needed b/c of custom bookmark button ID)
    observeEvent(input$ma_bookmark, {
      storeSettings()
    })
    # listen to the custom shiny input extraction and store it as JSON
    observeEvent(input$shiny_input_json, {
      req(input$shiny_input_json)
      moveapps::saveInputAsJson(input$shiny_input_json)
      moveapps::notifyPushBookmark("input.json")
    })
    # the result which is not stored yet, as `list(value = ..., alert = ...)`
    pendingResult <- NULL
    storePendingResult <- function() {
      if (is.null(pendingResult)) {
        return()
      }
      pending <- pendingResult
      pendingResult <<- NULL

      tryCatch({
        session$sendCustomMessage("ma-storing", list())
        moveapps::storeResult(pending$value, moveapps::outputFile())
        # stored files survive a session (#1446), so "not met" must overwrite an earlier "met"
        writeAlertState(pending$alert)
        moveapps::notifyDone("SHINY")
        # lets a browser-less run know the result is stored
        session$sendCustomMessage("ma-run-done", list())
      }, error = function(e) {
        # shiny does not handle an error here in every version: it would end the whole App, not
        # only this session
        logger.error(paste("Could not store or report the result:", conditionMessage(e)))
        session$close()
      })
    }
    observe({
      req(runStarted())
      value <- result()
      # the alert goes with its result: a newer result may replace this one before it is stored
      pendingResult <<- list(value = value, alert = session$userData$maAlert)
      session$userData$maAlert <- list(met = FALSE)
      # shiny sends the plots, maps and texts of this change to the browser only after all observers
      # ran. Storing a large result takes seconds, so it waits until they are sent
      session$onFlushed(storePendingResult, once = TRUE)
    })
    # e.g. the user leaves while an asynchronous plot is computed: nothing is sent any more
    session$onSessionEnded(storePendingResult)
  },
  error = function(e) {
    # error handler picks up where error was generated
    print(paste("ERROR: ", e))
    moveapps::storeToFile(e, moveapps::errorFile())
    if (grepl("[code 10]", e$message, fixed=TRUE)) {
      stopApp(10)
    } else {
      stop(e) # re-throw the exception
    }
  })

  # ws-heartbeat fix
  # kudos: https://github.com/rstudio/shiny/issues/2110#issuecomment-419971302
  output$ws_heartbeat <- renderText({
    req(input$heartbeat)
    input$heartbeat
  })

  # hook after persisting the bookmark
  # see https://shiny.rstudio.com/articles/advanced-bookmarking.html
  onBookmarked(function(url) {
    # only upload a successfully saved bookmark; failures are reported by `storeSettings()`
    if (onSettingsBookmarked(url, session)) {
      settingsStored <<- TRUE
    }
  })
}