# drives createMoveAppsShinyServer() with shiny's MockShinySession; the mock drops custom messages to
# the browser, so their types are recorded instead
recordingSession <- function() {
  session <- shiny::MockShinySession$new()
  messages <- new.env()
  messages$types <- character()
  session$sendCustomMessage <- function(type, message) messages$types <- c(messages$types, type)
  list(session = session, messages = messages)
}

# the App developer's module, which createMoveAppsShinyServer() looks up globally
defineShinyModule <- function() {
  assign("shinyModule", function(input, output, session, data = NULL) shiny::reactive(NULL), envir = globalenv())
}

# mocks the SDK functions around the wiring under test; records what onStartupFinished() receives
mockServerDependencies <- function(startState, env = parent.frame()) {
  received <- new.env()
  received$defaultsRequested <- logical()
  received$stored <- 0L
  received$done <- 0L
  # the done block writes the alert state; keep it out of the working dir
  localArtifactsDir(env = env)
  local_mocked_bindings(
    restoreShinyBookmark = function(session) invisible(startState),
    onStartupFinished = function(session, startup, defaultsRequested, storeSettings) {
      received$defaultsRequested <- c(received$defaultsRequested, defaultsRequested)
    },
    # forcing the result makes the observer depend on it, like the real storeResult() does
    storeResult = function(result, ...) {
      force(result)
      received$stored <- received$stored + 1L
    },
    notifyDone = function(...) received$done <- received$done + 1L,
    .package = "moveapps",
    .env = env
  )
  received
}

# a module whose result changes with the input `shinyModule-n`
defineCountingModule <- function() {
  assign("shinyModule", function(input, output, session, data = NULL) shiny::reactive(input$n), envir = globalenv())
}

test_that("createMoveAppsShinyServer stores requested default settings once the start is reported, not at the start", {
  skip_if_not_installed("shiny")
  defineShinyModule()
  on.exit(rm("shinyModule", envir = globalenv()), add = TRUE)
  received <- mockServerDependencies(startState = "defaults")
  mock <- recordingSession()

  shiny::testServer(moveapps::createMoveAppsShinyServer, {
    # the start (testServer does not flush on its own before the first input)
    session$flushReact()
    # nothing stored (a failing store would send "ma-settings-not-stored") and nothing documented yet
    expect_length(mock$messages$types, 0)

    session$setInputs(ma_startup_settings = list(settingIds = list("x"), changedIds = list()))
    expect_equal(received$defaultsRequested, TRUE)
  }, session = mock$session)
})

test_that("createMoveAppsShinyServer documents the settings at the start unless the page is reloading", {
  skip_if_not_installed("shiny")
  defineShinyModule()
  on.exit(rm("shinyModule", envir = globalenv()), add = TRUE)

  expected <- list(none = "extract-shiny-input", reloading = character())
  for (startState in names(expected)) {
    received <- mockServerDependencies(startState = startState)
    mock <- recordingSession()
    shiny::testServer(moveapps::createMoveAppsShinyServer, {
      session$flushReact()
      expect_equal(mock$messages$types, expected[[startState]], label = startState)

      session$setInputs(ma_startup_settings = list(settingIds = list("x"), changedIds = list()))
      expect_equal(received$defaultsRequested, FALSE, label = startState)
    }, session = mock$session)
  }
})

test_that("createMoveAppsShinyServer notifies done only once the start is reported", {
  skip_if_not_installed("shiny")
  defineShinyModule()
  on.exit(rm("shinyModule", envir = globalenv()), add = TRUE)
  received <- mockServerDependencies(startState = "none")
  mock <- recordingSession()

  shiny::testServer(moveapps::createMoveAppsShinyServer, {
    session$flushReact()
    expect_equal(received$done, 0L)
    expect_false("ma-run-done" %in% mock$messages$types)

    session$setInputs(ma_startup_settings = list(settingIds = list("x"), changedIds = list()))
    expect_equal(received$stored, 1L)
    expect_equal(received$done, 1L)
    expect_equal(sum(mock$messages$types == "ma-run-done"), 1L)
  }, session = mock$session)
})

test_that("createMoveAppsShinyServer never notifies done from a page that reloads for the restore", {
  skip_if_not_installed("shiny")
  defineShinyModule()
  on.exit(rm("shinyModule", envir = globalenv()), add = TRUE)
  received <- mockServerDependencies(startState = "reloading")
  mock <- recordingSession()

  shiny::testServer(moveapps::createMoveAppsShinyServer, {
    session$flushReact()
    session$setInputs(ma_startup_settings = list(settingIds = list("x"), changedIds = list()))

    expect_equal(received$stored, 0L)
    expect_equal(received$done, 0L)
    expect_false("ma-run-done" %in% mock$messages$types)
  }, session = mock$session)
})

test_that("createMoveAppsShinyServer notifies done for every new result after the start", {
  skip_if_not_installed("shiny")
  defineCountingModule()
  on.exit(rm("shinyModule", envir = globalenv()), add = TRUE)
  received <- mockServerDependencies(startState = "none")
  mock <- recordingSession()

  shiny::testServer(moveapps::createMoveAppsShinyServer, {
    session$flushReact()
    session$setInputs(ma_startup_settings = list(settingIds = list("x"), changedIds = list()))
    session$setInputs(`shinyModule-n` = 2)

    expect_equal(received$done, 2L)
    expect_equal(sum(mock$messages$types == "ma-run-done"), 2L)
  }, session = mock$session)
})

# a module which alerts while its input `shinyModule-n` is above 1
defineAlertingModule <- function() {
  assign("shinyModule", function(input, output, session, data = NULL) {
    shiny::reactive({
      if (!is.null(input$n) && input$n > 1) moveapps::alert("n above 1")
      input$n
    })
  }, envir = globalenv())
}

test_that("createMoveAppsShinyServer writes not met at the post-startup done", {
  skip_if_not_installed("shiny")
  defineShinyModule()
  on.exit(rm("shinyModule", envir = globalenv()), add = TRUE)
  mockServerDependencies(startState = "none")
  stateFile <- localArtifactsDir()
  mock <- recordingSession()

  shiny::testServer(moveapps::createMoveAppsShinyServer, {
    session$flushReact()
    session$setInputs(ma_startup_settings = list(settingIds = list("x"), changedIds = list()))

    expect_equal(jsonlite::read_json(stateFile), list(met = FALSE))
  }, session = mock$session)
})

test_that("createMoveAppsShinyServer writes met after the module alerted and not met after the next result", {
  skip_if_not_installed("shiny")
  defineAlertingModule()
  on.exit(rm("shinyModule", envir = globalenv()), add = TRUE)
  mockServerDependencies(startState = "none")
  stateFile <- localArtifactsDir()
  mock <- recordingSession()

  shiny::testServer(moveapps::createMoveAppsShinyServer, {
    session$flushReact()
    session$setInputs(ma_startup_settings = list(settingIds = list("x"), changedIds = list()))
    expect_equal(jsonlite::read_json(stateFile), list(met = FALSE))

    session$setInputs(`shinyModule-n` = 2)
    expect_equal(jsonlite::read_json(stateFile), list(met = TRUE, text = "n above 1"))

    session$setInputs(`shinyModule-n` = 1)
    expect_equal(jsonlite::read_json(stateFile), list(met = FALSE))
  }, session = mock$session)
})

test_that("createMoveAppsShinyServer forgets the alert of a result that a newer one replaced before it was stored", {
  skip_if_not_installed("shiny")
  # the module corrects its result within the same change, so only the second result is stored
  assign("shinyModule", function(input, output, session, data = NULL) {
    corrected <- shiny::reactiveVal(FALSE)
    shiny::observe(if (!is.null(input$n)) corrected(TRUE), priority = -1)
    shiny::reactive({
      if (!is.null(input$n) && !corrected()) moveapps::alert("replaced")
      input$n
    })
  }, envir = globalenv())
  on.exit(rm("shinyModule", envir = globalenv()), add = TRUE)
  received <- mockServerDependencies(startState = "none")
  stateFile <- localArtifactsDir()
  mock <- recordingSession()

  shiny::testServer(moveapps::createMoveAppsShinyServer, {
    session$flushReact()
    session$setInputs(ma_startup_settings = list(settingIds = list("x"), changedIds = list()))
    stored <- received$stored

    session$setInputs(`shinyModule-n` = 2)

    expect_equal(received$stored, stored + 1L)
    expect_equal(jsonlite::read_json(stateFile), list(met = FALSE))
  }, session = mock$session)
})

test_that("createMoveAppsShinyServer keeps the alert state of the former App output when the save fails", {
  skip_if_not_installed("shiny")
  defineAlertingModule()
  on.exit(rm("shinyModule", envir = globalenv()), add = TRUE)
  mockServerDependencies(startState = "none")
  stateFile <- localArtifactsDir()
  mock <- recordingSession()

  shiny::testServer(moveapps::createMoveAppsShinyServer, {
    session$flushReact()
    session$setInputs(ma_startup_settings = list(settingIds = list("x"), changedIds = list()))
    local_mocked_bindings(storeResult = function(...) stop("no space left"), .package = "moveapps")

    session$setInputs(`shinyModule-n` = 2)

    expect_equal(jsonlite::read_json(stateFile), list(met = FALSE))
  }, session = mock$session)
})

test_that("createMoveAppsShinyServer writes no state from a page that reloads for the restore", {
  skip_if_not_installed("shiny")
  defineAlertingModule()
  on.exit(rm("shinyModule", envir = globalenv()), add = TRUE)
  mockServerDependencies(startState = "reloading")
  stateFile <- localArtifactsDir()
  mock <- recordingSession()

  shiny::testServer(moveapps::createMoveAppsShinyServer, {
    session$flushReact()
    session$setInputs(ma_startup_settings = list(settingIds = list("x"), changedIds = list()))
    session$setInputs(`shinyModule-n` = 2)

    expect_false(file.exists(stateFile))
  }, session = mock$session)
})

test_that("createMoveAppsShinyServer keeps the SDK's buttons and internal inputs out of the bookmark", {
  skip_if_not_installed("shiny")
  defineShinyModule()
  on.exit(rm("shinyModule", envir = globalenv()), add = TRUE)
  mockServerDependencies(startState = "none")
  mock <- recordingSession()

  shiny::testServer(moveapps::createMoveAppsShinyServer, {
    internal <- c("ma_bookmark", "ma_restore_defaults", "ma_restore_defaults_confirm", "heartbeat", "shiny_input_json", "ma_startup_settings")
    expect_true(all(internal %in% session$getBookmarkExclude()))
  }, session = mock$session)
})

# MockShinySession ignores onBookmarked() and doBookmark(): register the hook and fire it from doBookmark(),
# like shiny does once the bookmark is saved. Returns what the tests inspect.
wireBookmarkHook <- function(session) {
  hooks <- new.env()
  hooks$callback <- NULL
  hooks$queryStrings <- character()
  session$onBookmarked <- function(fun) hooks$callback <- fun
  session$doBookmark <- function() hooks$callback("http://localhost:3838/?_state_id_=abc123")
  session$updateQueryString <- function(queryString, mode) hooks$queryStrings <- c(hooks$queryStrings, queryString)
  hooks
}

# the SDK function storing the settings, handed over to onStartupFinished()
captureStoreSettings <- function(env = parent.frame()) {
  captured <- new.env()
  local_mocked_bindings(
    restoreShinyBookmark = function(session) invisible("reloading"),
    onStartupFinished = function(session, startup, defaultsRequested, storeSettings) captured$storeSettings <- storeSettings,
    storeResult = function(...) NULL,
    notifyDone = function(...) NULL,
    .package = "moveapps",
    .env = env
  )
  captured
}

test_that("createMoveAppsShinyServer counts the settings as stored once the whole bookmark directory is pushed", {
  skip_if_not_installed("shiny")
  defineShinyModule()
  on.exit(rm("shinyModule", envir = globalenv()), add = TRUE)
  captured <- captureStoreSettings()
  pushes <- new.env()
  pushes$dir <- 0
  pushes$single <- character()
  local_mocked_bindings(
    saveBookmarkAsLatest = function(url) invisible(TRUE),
    notifyPushBookmarkDir = function() { pushes$dir <- pushes$dir + 1; invisible(TRUE) },
    notifyPushBookmark = function(fileName) { pushes$single <- c(pushes$single, fileName); invisible(TRUE) },
    .package = "moveapps"
  )
  mock <- recordingSession()
  hooks <- wireBookmarkHook(mock$session)

  shiny::testServer(moveapps::createMoveAppsShinyServer, {
    session$flushReact()
    session$setInputs(ma_startup_settings = list(settingIds = list("x"), changedIds = list()))

    expect_true(captured$storeSettings())
    expect_equal(pushes$dir, 1)
    expect_length(pushes$single, 0)
    expect_equal(hooks$queryStrings, "?_state_id_=latest")
    expect_true("ma-settings-stored" %in% mock$messages$types)
  }, session = mock$session)
})

test_that("createMoveAppsShinyServer does not count the settings as stored if the push fails", {
  skip_if_not_installed("shiny")
  defineShinyModule()
  on.exit(rm("shinyModule", envir = globalenv()), add = TRUE)
  captured <- captureStoreSettings()
  local_mocked_bindings(
    saveBookmarkAsLatest = function(url) invisible(TRUE),
    notifyPushBookmarkDir = function() invisible(FALSE),
    .package = "moveapps"
  )
  mock <- recordingSession()
  wireBookmarkHook(mock$session)

  shiny::testServer(moveapps::createMoveAppsShinyServer, {
    session$flushReact()
    session$setInputs(ma_startup_settings = list(settingIds = list("x"), changedIds = list()))

    expect_false(captured$storeSettings())
    expect_true("ma-settings-not-stored" %in% mock$messages$types)
    expect_false("ma-settings-stored" %in% mock$messages$types)
  }, session = mock$session)
})
