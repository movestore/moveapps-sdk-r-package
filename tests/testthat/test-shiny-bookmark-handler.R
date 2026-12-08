# minimal stand-in for a shiny session, recording query string updates and custom messages
mockSession <- function(urlSearch = "", input = list()) {
  calls <- new.env()
  calls$queryStrings <- character()
  calls$messages <- character()
  session <- list(
    clientData = list(url_search = urlSearch),
    input = input,
    updateQueryString = function(queryString, mode) calls$queryStrings <- c(calls$queryStrings, queryString),
    # Firefox fills a reloaded page with the inputs of the page before (e.g. a default instead of the
    # restored setting)
    reload = function() stop("session$reload() lets Firefox overwrite the restored settings"),
    sendCustomMessage = function(type, message) calls$messages <- c(calls$messages, type)
  )
  list(session = session, calls = calls)
}

# how often the SDK asked the browser to load this page again
pageReloads <- function(mock) sum(mock$calls$messages == "ma-reload")

# stand-in for storing the settings (bookmark and upload), counting its calls
fakeStoreSettings <- function(succeeds) {
  calls <- new.env()
  calls$count <- 0
  list(fn = function() { calls$count <- calls$count + 1; succeeds }, calls = calls)
}

# empty temporary directory to run the bookmark functions (which use relative paths) in
newTempDir <- function() {
  dir <- tempfile("bookmarks")
  dir.create(dir)
  dir
}

storeFakeBookmark <- function() {
  dir.create("shiny_bookmarks/latest", recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(setting = "stored"), "shiny_bookmarks/latest/input.rds")
  writeLines("[]", "shiny_bookmarks/latest/input.json")
}

test_that("saveBookmarkAsLatest moves the bookmark and returns TRUE", {
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  dir.create("shiny_bookmarks/abc123", recursive = TRUE)
  saveRDS(list(setting = "new"), "shiny_bookmarks/abc123/input.rds")

  expect_true(moveapps::saveBookmarkAsLatest("http://localhost:3838/?_state_id_=abc123"))
  expect_identical(readRDS("shiny_bookmarks/latest/input.rds"), list(setting = "new"))
  expect_false(dir.exists("shiny_bookmarks/abc123"))
})

test_that("saveBookmarkAsLatest returns FALSE if the bookmark does not exist", {
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  expect_false(moveapps::saveBookmarkAsLatest("http://localhost:3838/?_state_id_=missing"))
})

test_that("saveBookmarkAsLatest keeps every file shiny wrote next to input.rds", {
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  dir.create("shiny_bookmarks/abc123", recursive = TRUE)
  saveRDS(list(upload = "0.gpkg"), "shiny_bookmarks/abc123/input.rds")
  writeLines("gpkg", "shiny_bookmarks/abc123/0.gpkg")
  saveRDS(list(drawn = "polygon"), "shiny_bookmarks/abc123/values.rds")

  expect_true(moveapps::saveBookmarkAsLatest("http://localhost:3838/?_state_id_=abc123"))
  # shiny's file-input handler resolves the stored basename against this directory on restore
  expect_identical(readLines("shiny_bookmarks/latest/0.gpkg"), "gpkg")
  expect_identical(readRDS("shiny_bookmarks/latest/values.rds"), list(drawn = "polygon"))
  expect_identical(readRDS("shiny_bookmarks/latest/input.rds"), list(upload = "0.gpkg"))
  expect_false(dir.exists("shiny_bookmarks/abc123"))
})

test_that("saveBookmarkAsLatest drops the files of an earlier bookmark but keeps input.json", {
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  storeFakeBookmark()
  writeLines("old upload", "shiny_bookmarks/latest/0.gpkg")
  dir.create("shiny_bookmarks/abc123", recursive = TRUE)
  saveRDS(list(setting = "new"), "shiny_bookmarks/abc123/input.rds")

  expect_true(moveapps::saveBookmarkAsLatest("http://localhost:3838/?_state_id_=abc123"))
  # pushed and restored again otherwise, referenced by no input.rds
  expect_false(file.exists("shiny_bookmarks/latest/0.gpkg"))
  # control: latest/ is not simply emptied - input.json is written separately, after the bookmark
  expect_true(file.exists("shiny_bookmarks/latest/input.json"))
})

test_that("saveBookmarkAsLatest keeps the stored bookmark if shiny wrote no input.rds", {
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  storeFakeBookmark()
  dir.create("shiny_bookmarks/abc123", recursive = TRUE)
  writeLines("gpkg", "shiny_bookmarks/abc123/0.gpkg")

  expect_false(moveapps::saveBookmarkAsLatest("http://localhost:3838/?_state_id_=abc123"))
  expect_identical(readRDS("shiny_bookmarks/latest/input.rds"), list(setting = "stored"))
})

test_that("notifyPushBookmark returns TRUE if uploading is faked", {
  old <- Sys.getenv("HTTP_CLIENT_FAKE", unset = NA)
  on.exit({ if (is.na(old)) Sys.unsetenv("HTTP_CLIENT_FAKE") else Sys.setenv(HTTP_CLIENT_FAKE = old) }, add = TRUE)
  Sys.setenv(HTTP_CLIENT_FAKE = "yes")
  expect_true(moveapps::notifyPushBookmark("input.rds"))
})

test_that("notifyPushBookmarkDir returns TRUE if uploading is faked", {
  old <- Sys.getenv("HTTP_CLIENT_FAKE", unset = NA)
  on.exit({ if (is.na(old)) Sys.unsetenv("HTTP_CLIENT_FAKE") else Sys.setenv(HTTP_CLIENT_FAKE = old) }, add = TRUE)
  Sys.setenv(HTTP_CLIENT_FAKE = "yes")
  expect_true(moveapps::notifyPushBookmarkDir())
})

# a hand-built httr response (httr::content() needs the content type and the raw body)
pilotResponse <- function(status, body, contentType) {
  structure(
    list(
      url = "http://localhost/pilot/api/v1/copilot/shiny-bookmark-dir",
      status_code = status,
      headers = structure(list(`content-type` = contentType), class = c("insensitive", "list")),
      content = charToRaw(body)
    ),
    class = "response"
  )
}

# answers the pilot POST with `answer()` and requires uploading not to be faked
fakePilotAnswer <- function(answer, env = parent.frame()) {
  old <- Sys.getenv("HTTP_CLIENT_FAKE", unset = NA)
  withr::defer({ if (is.na(old)) Sys.unsetenv("HTTP_CLIENT_FAKE") else Sys.setenv(HTTP_CLIENT_FAKE = old) }, envir = env)
  Sys.unsetenv("HTTP_CLIENT_FAKE")
  local_mocked_bindings(POST = function(...) answer(), .package = "httr", .env = env)
}

test_that("notifyPushBookmarkDir returns TRUE if the pilot reports success", {
  fakePilotAnswer(function() pilotResponse(200, '{"success":true}', "application/json"))
  expect_true(moveapps::notifyPushBookmarkDir())
})

test_that("notifyPushBookmarkDir returns FALSE if the pilot reports a failure", {
  fakePilotAnswer(function() pilotResponse(200, '{"success":false}', "application/json"))
  expect_false(moveapps::notifyPushBookmarkDir())
})

test_that("notifyPushBookmarkDir returns FALSE if the pilot has no such route", {
  fakePilotAnswer(function() pilotResponse(404, "<html>Not Found</html>", "text/html"))
  expect_false(moveapps::notifyPushBookmarkDir())
})

test_that("notifyPushBookmarkDir returns FALSE if the pilot is unreachable", {
  fakePilotAnswer(function() stop("Failed to connect to localhost port 8080"))
  expect_false(moveapps::notifyPushBookmarkDir())
})

# records which pushes the bookmark hook asks for
fakePushes <- function(saved, pushed, env = parent.frame()) {
  calls <- new.env()
  calls$dir <- 0
  calls$single <- character()
  local_mocked_bindings(
    saveBookmarkAsLatest = function(url) invisible(saved),
    notifyPushBookmarkDir = function() { calls$dir <- calls$dir + 1; invisible(pushed) },
    notifyPushBookmark = function(fileName) { calls$single <- c(calls$single, fileName); invisible(TRUE) },
    .package = "moveapps",
    .env = env
  )
  calls
}

test_that("onSettingsBookmarked pushes the whole bookmark directory once it is saved", {
  skip_if_not_installed("shiny")
  pushes <- fakePushes(saved = TRUE, pushed = TRUE)
  mock <- mockSession()

  expect_true(moveapps:::onSettingsBookmarked("http://localhost:3838/?_state_id_=abc123", mock$session))
  expect_equal(pushes$dir, 1)
  # the single-file push of input.rds would leave the files next to it behind
  expect_length(pushes$single, 0)
  expect_equal(mock$calls$queryStrings, "?_state_id_=latest")
  expect_equal(mock$calls$messages, "ma-settings-stored")
})

test_that("onSettingsBookmarked pushes nothing if the bookmark could not be saved", {
  skip_if_not_installed("shiny")
  pushes <- fakePushes(saved = FALSE, pushed = TRUE)
  mock <- mockSession()

  expect_false(moveapps:::onSettingsBookmarked("http://localhost:3838/?_state_id_=abc123", mock$session))
  expect_equal(pushes$dir, 0)
  expect_length(mock$calls$messages, 0)
})

test_that("onSettingsBookmarked does not report a failed push as stored", {
  skip_if_not_installed("shiny")
  fakePushes(saved = TRUE, pushed = FALSE)
  mock <- mockSession()

  expect_false(moveapps:::onSettingsBookmarked("http://localhost:3838/?_state_id_=abc123", mock$session))
  expect_length(mock$calls$messages, 0)
})

test_that("restoreDefaultSettings reloads with a one-time token and keeps the stored settings until the defaults are stored", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  storeFakeBookmark()
  mock <- mockSession("?_state_id_=latest")

  moveapps::restoreDefaultSettings(mock$session)

  # MoveApps keeps its copy until the defaults are stored: deleting the local one would get out of sync
  expect_true(file.exists("shiny_bookmarks/latest/input.rds"))
  expect_true(file.exists("shiny_bookmarks/latest/input.json"))
  expect_equal(pageReloads(mock), 1)
  expect_length(mock$calls$queryStrings, 1)
  expect_match(mock$calls$queryStrings, "^\\?_ma_defaults_=.+")
})

test_that("restoreDefaultSettings works without stored settings", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  mock <- mockSession()

  moveapps::restoreDefaultSettings(mock$session)

  expect_equal(pageReloads(mock), 1)
})

test_that("restoreShinyBookmark skips the restore once for a requested reload with the default settings", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  storeFakeBookmark()
  request <- mockSession()
  moveapps::restoreDefaultSettings(request$session)

  reloaded <- mockSession(request$calls$queryStrings)
  expect_equal(moveapps::restoreShinyBookmark(reloaded$session), "defaults")
  expect_equal(reloaded$calls$queryStrings, "?")
  expect_equal(pageReloads(reloaded), 0)

  # the token can only be used once: the same URL restores the stored settings
  again <- mockSession(request$calls$queryStrings)
  expect_equal(moveapps::restoreShinyBookmark(again$session), "reloading")
  expect_equal(pageReloads(again), 1)
})

test_that("restoreShinyBookmark ignores a request for the default settings with an unknown token", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  storeFakeBookmark()
  mock <- mockSession("?_ma_defaults_=unknown")

  expect_equal(moveapps::restoreShinyBookmark(mock$session), "reloading")
  expect_equal(mock$calls$queryStrings, c("?", "?_state_id_=latest"))
  expect_equal(pageReloads(mock), 1)
  expect_true(file.exists("shiny_bookmarks/latest/input.rds"))
})

test_that("restoreShinyBookmark reloads with the stored settings only if they exist and are not loaded yet", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)

  nothingStored <- mockSession()
  expect_equal(moveapps::restoreShinyBookmark(nothingStored$session), "none")
  expect_equal(pageReloads(nothingStored), 0)

  storeFakeBookmark()
  notLoaded <- mockSession()
  expect_equal(moveapps::restoreShinyBookmark(notLoaded$session), "reloading")
  expect_equal(notLoaded$calls$queryStrings, "?_state_id_=latest")
  expect_equal(pageReloads(notLoaded), 1)

  alreadyLoaded <- mockSession("?_state_id_=latest")
  expect_equal(moveapps::restoreShinyBookmark(alreadyLoaded$session), "none")
  expect_equal(pageReloads(alreadyLoaded), 0)
})

# a page request as shiny hands it to the UI function
pageRequest <- function(queryString = "") list(QUERY_STRING = queryString)

test_that("restoreRedirect redirects a page request to the stored settings only if they exist and are not loaded yet", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)

  expect_null(moveapps:::restoreRedirect(pageRequest()))

  storeFakeBookmark()
  actual <- moveapps:::restoreRedirect(pageRequest())
  expect_s3_class(actual, "httpResponse")
  expect_equal(actual$status, 302L)
  # relative: the browser keeps the path of the proxy in front
  expect_equal(actual$headers$Location, "?_state_id_=latest")

  expect_null(moveapps:::restoreRedirect(pageRequest("?_state_id_=latest")))
  # requested default settings: restoreShinyBookmark() checks the token
  expect_null(moveapps:::restoreRedirect(pageRequest("?_ma_defaults_=abc")))
})

storedUpload <- function(name, datapath) data.frame(name = name, size = 5L, type = "", datapath = datapath)

test_that("restoreShinyBookmark drops a stored upload whose file is missing before it reloads", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  dir.create("shiny_bookmarks/latest", recursive = TRUE)
  writeLines("there", "shiny_bookmarks/latest/1.gpkg")
  saveRDS(
    list(missing = storedUpload("a.gpkg", "0.gpkg"), present = storedUpload("b.gpkg", "1.gpkg"), text = "hello"),
    "shiny_bookmarks/latest/input.rds"
  )
  mock <- mockSession()

  expect_equal(moveapps::restoreShinyBookmark(mock$session), "reloading")
  stored <- readRDS("shiny_bookmarks/latest/input.rds")
  # control: an upload whose file is there and a plain value stay untouched
  expect_named(stored, c("present", "text"))
  expect_identical(stored$text, "hello")
  expect_identical(stored$present$datapath, "1.gpkg")
})

test_that("restoreRedirect drops a stored upload whose file is missing before it redirects", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  dir.create("shiny_bookmarks/latest", recursive = TRUE)
  writeLines("there", "shiny_bookmarks/latest/1.gpkg")
  saveRDS(
    list(missing = storedUpload("a.gpkg", "0.gpkg"), present = storedUpload("b.gpkg", "1.gpkg")),
    "shiny_bookmarks/latest/input.rds"
  )

  actual <- moveapps:::restoreRedirect(pageRequest())

  expect_equal(actual$status, 302L)
  expect_named(readRDS("shiny_bookmarks/latest/input.rds"), "present")
})

test_that("restoreShinyBookmark leaves input.rds as it is if every file is there", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  dir.create("shiny_bookmarks/latest", recursive = TRUE)
  writeLines("there", "shiny_bookmarks/latest/0.gpkg")
  saveRDS(list(upload = storedUpload("a.gpkg", "0.gpkg")), "shiny_bookmarks/latest/input.rds")
  before <- unname(tools::md5sum("shiny_bookmarks/latest/input.rds"))

  moveapps::restoreShinyBookmark(mockSession()$session)

  expect_identical(unname(tools::md5sum("shiny_bookmarks/latest/input.rds")), before)
})

test_that("restoreShinyBookmark drops every multi-file upload, shiny cannot restore it", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  dir.create("shiny_bookmarks/latest", recursive = TRUE)
  writeLines("there", "shiny_bookmarks/latest/0.gpkg")
  writeLines("there", "shiny_bookmarks/latest/2.gpkg")
  writeLines("there", "shiny_bookmarks/latest/3.gpkg")
  writeLines("there", "shiny_bookmarks/latest/4.gpkg")

  partial <- data.frame(name = c("a.gpkg", "b.gpkg"), size = c(5L, 5L), type = c("", ""), datapath = c("0.gpkg", "1.gpkg"))
  complete <- data.frame(name = c("c.gpkg", "d.gpkg"), size = c(5L, 5L), type = c("", ""), datapath = c("2.gpkg", "3.gpkg"))
  saveRDS(
    list(partial = partial, complete = complete, single = storedUpload("e.gpkg", "4.gpkg")),
    "shiny_bookmarks/latest/input.rds"
  )

  mock <- mockSession()
  expect_equal(moveapps::restoreShinyBookmark(mock$session), "reloading")

  stored <- readRDS("shiny_bookmarks/latest/input.rds")
  # partial: 1.gpkg is missing; complete: all files exist, but shiny's restore handler errors on a
  # datapath with more than one element; single is the control and stays
  expect_named(stored, "single")
  expect_identical(stored$single$datapath, "4.gpkg")
})

test_that("restoreShinyBookmark drops uploads which share one stored file", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  dir.create("shiny_bookmarks/latest", recursive = TRUE)
  # shiny names the files of each upload job 0.<ext>, 1.<ext>, ...; the bookmark copies them by
  # name, so two fileInputs with a .gpkg each end up on one file. Which one owns it is unknowable.
  writeLines("there", "shiny_bookmarks/latest/0.gpkg")
  writeLines("there", "shiny_bookmarks/latest/1.gpkg")
  saveRDS(
    list(
      first = storedUpload("a.gpkg", "0.gpkg"),
      second = storedUpload("b.gpkg", "0.gpkg"),
      other = storedUpload("c.gpkg", "1.gpkg"),
      text = "hello"
    ),
    "shiny_bookmarks/latest/input.rds"
  )

  mock <- mockSession()
  expect_equal(moveapps::restoreShinyBookmark(mock$session), "reloading")

  stored <- readRDS("shiny_bookmarks/latest/input.rds")
  expect_named(stored, c("other", "text"))
  expect_identical(stored$other$datapath, "1.gpkg")
  expect_identical(stored$text, "hello")
})

test_that("notApplicableSettings finds the stored settings which were not applied", {
  stored <- list(animal = "C", animals = c("A", "C"), speed = 90L, width = 3L, hidden = "x")
  current <- list(animal = "A", animals = "A", speed = 50, width = 3, hidden = "y")
  settingIds <- c("animal", "animals", "speed", "width", "not_stored")

  # a partly available selection does not fit either; integer and double of the same value fit;
  # inputs which are no settings (not in `settingIds`) and settings which were not stored are ignored
  expect_equal(moveapps:::notApplicableSettings(stored, current, settingIds), c("animal", "animals", "speed"))
  expect_length(moveapps:::notApplicableSettings(stored, stored, settingIds), 0)
})

test_that("notApplicableSettings takes a restored upload as applied although shiny moved it to a temporary path", {
  upload <- function(name, datapath) data.frame(name = name, size = 17L, type = "application/octet-stream", datapath = datapath)
  stored <- list(upload = upload("area.gpkg", "0.gpkg"))
  # shiny copies a restored upload into a new temporary dir and hands the app that path
  restoredPath <- file.path(newTempDir(), "0.gpkg")
  writeLines("polygon", restoredPath)
  restored <- list(upload = upload("area.gpkg", restoredPath))

  expect_length(moveapps:::notApplicableSettings(stored, restored, "upload"), 0)
  # control: uploads are still compared, a different file does not fit
  expect_equal(moveapps:::notApplicableSettings(stored, list(upload = upload("other.gpkg", restoredPath)), "upload"), "upload")
})

test_that("notApplicableSettings takes a stored empty setting as fitting any data", {
  # stored with nothing selected; shiny's radioButtons() shows its first choice for a restored NULL
  stored <- list(radio = NULL, checks = NULL, animal = "C")
  current <- list(radio = "D", checks = NULL, animal = "D")

  expect_equal(moveapps:::notApplicableSettings(stored, current, c("radio", "checks", "animal")), "animal")
})

test_that("notApplicableSettings reports a restored upload whose file is missing", {
  upload <- function(datapath) data.frame(name = "area.gpkg", size = 17L, type = "application/octet-stream", datapath = datapath)
  stored <- list(upload = upload("0.gpkg"))
  # the bookmark did not keep the file: shiny's copy fails silently and hands the app a path to nothing
  restored <- list(upload = upload(file.path(newTempDir(), "0.gpkg")))

  expect_equal(moveapps:::notApplicableSettings(stored, restored, "upload"), "upload")
})

test_that("ignoreNotApplicableSettings shows the warning and keeps the session when stored settings do not fit", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  dir.create("shiny_bookmarks/latest", recursive = TRUE)
  stored <- list(animal = "C", speed = 90L, width = 3L)
  saveRDS(stored, "shiny_bookmarks/latest/input.rds")
  # "C" is not part of the data anymore: shiny shows its first choice instead
  mock <- mockSession("?_state_id_=latest", input = list(animal = "A", speed = 90L, width = 3L))

  expect_equal(moveapps::ignoreNotApplicableSettings(mock$session, c("animal", "speed", "width")), "animal")
  # no reload and no copy of the stored settings: they stay untouched until the user stores again
  expect_equal(pageReloads(mock), 0)
  expect_equal(mock$calls$messages, "ma-settings-not-stored")
  expect_identical(readRDS("shiny_bookmarks/latest/input.rds"), stored)
  expect_equal(list.files("shiny_bookmarks"), "latest")
})

test_that("ignoreNotApplicableSettings does nothing if all stored settings fit or none were restored", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  dir.create("shiny_bookmarks/latest", recursive = TRUE)
  saveRDS(list(animal = "C"), "shiny_bookmarks/latest/input.rds")

  allFit <- mockSession("?_state_id_=latest", input = list(animal = "C"))
  expect_length(moveapps::ignoreNotApplicableSettings(allFit$session, "animal"), 0)
  expect_length(allFit$calls$messages, 0)

  # not restored from the stored settings, e.g. the default settings
  notRestored <- mockSession("", input = list(animal = "A"))
  expect_length(moveapps::ignoreNotApplicableSettings(notRestored$session, "animal"), 0)
  expect_length(notRestored$calls$messages, 0)
})

test_that("ignoreNotApplicableSettings leaves out the settings the user already changed", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  dir.create("shiny_bookmarks/latest", recursive = TRUE)
  saveRDS(list(animal = "C", speed = 90L), "shiny_bookmarks/latest/input.rds")
  # the user picked "A" themselves; the stored speed fits
  mock <- mockSession("?_state_id_=latest", input = list(animal = "A", speed = 90L))

  expect_length(moveapps::ignoreNotApplicableSettings(mock$session, c("animal", "speed"), changedIds = "animal"), 0)
  expect_length(mock$calls$messages, 0)
})

test_that("ignoreNotApplicableSettings still checks the other settings once the user changed some", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  dir.create("shiny_bookmarks/latest", recursive = TRUE)
  saveRDS(list(animal = "C", speed = 90L), "shiny_bookmarks/latest/input.rds")
  # "C" is not part of the data anymore; the user already changed the speed
  mock <- mockSession("?_state_id_=latest", input = list(animal = "A", speed = 50L))

  expect_equal(moveapps::ignoreNotApplicableSettings(mock$session, c("animal", "speed"), changedIds = "speed"), "animal")
  expect_equal(mock$calls$messages, "ma-settings-not-stored")
})

test_that("onStartupFinished leaves out the settings the user changed during the start", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  dir.create("shiny_bookmarks/latest", recursive = TRUE)
  saveRDS(list(animal = "C"), "shiny_bookmarks/latest/input.rds")
  mock <- mockSession("?_state_id_=latest", input = list(animal = "A"))
  store <- fakeStoreSettings(succeeds = TRUE)

  startup <- list(settingIds = list("animal"), changedIds = list("animal"))
  moveapps:::onStartupFinished(mock$session, startup, defaultsRequested = FALSE, storeSettings = store$fn)

  expect_equal(pageReloads(mock), 0)
  expect_equal(mock$calls$messages, "extract-shiny-input")
})

test_that("onStartupFinished stores the requested default settings once this App finished starting", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  mock <- mockSession()
  store <- fakeStoreSettings(succeeds = TRUE)

  moveapps:::onStartupFinished(mock$session, list(settingIds = list("animal")), defaultsRequested = TRUE, storeSettings = store$fn)

  expect_equal(store$calls$count, 1)
  # a successful store writes `input.json` itself
  expect_length(mock$calls$messages, 0)
})

test_that("onStartupFinished writes input.json although storing the default settings failed", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  mock <- mockSession()
  store <- fakeStoreSettings(succeeds = FALSE)

  moveapps:::onStartupFinished(mock$session, list(settingIds = list("animal")), defaultsRequested = TRUE, storeSettings = store$fn)

  expect_equal(store$calls$count, 1)
  expect_equal(mock$calls$messages, "extract-shiny-input")
})

test_that("onStartupFinished writes input.json and stores nothing if no default settings were requested", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  mock <- mockSession()
  store <- fakeStoreSettings(succeeds = TRUE)

  moveapps:::onStartupFinished(mock$session, list(settingIds = list("animal")), defaultsRequested = FALSE, storeSettings = store$fn)

  expect_equal(store$calls$count, 0)
  expect_equal(mock$calls$messages, "extract-shiny-input")
})

test_that("onStartupFinished shows the warning for stored settings which do not fit and writes input.json", {
  skip_if_not_installed("shiny")
  old <- setwd(newTempDir())
  on.exit(setwd(old), add = TRUE)
  dir.create("shiny_bookmarks/latest", recursive = TRUE)
  saveRDS(list(animal = "C"), "shiny_bookmarks/latest/input.rds")
  mock <- mockSession("?_state_id_=latest", input = list(animal = "A"))
  store <- fakeStoreSettings(succeeds = TRUE)

  moveapps:::onStartupFinished(mock$session, list(settingIds = list("animal")), defaultsRequested = FALSE, storeSettings = store$fn)

  # `input.json` documents the shown settings, which this App uses
  expect_equal(pageReloads(mock), 0)
  expect_equal(mock$calls$messages, c("ma-settings-not-stored", "extract-shiny-input"))
})
