displayedText <- function(app) app$get_js("document.getElementById('shinyModule-text').innerText")

noticeShown <- function(app) app$get_js("document.getElementById('ma_storing_result').style.display !== 'none'")

consoleMarkers <- function(app) {
  logs <- app$get_logs()
  grep("^ma-run:", sub("\n.*", "", logs$message[logs$location == "chromote"]), value = TRUE)
}

storeProbe <- function(env = parent.frame()) probeApp(quote({
  output$text <- shiny::renderText(input$unit)
  shiny::reactive(input$unit)
}), env = env)

test_that("a changed setting is displayed while the App output is still being stored", {
  skip_on_cran()
  dir <- storeProbe()
  app <- shinytest2::AppDriver$new(dir, name = "store-result-order")
  withr::defer(app$stop())
  waitForMarker(app, "ma-run:done")
  file.create(file.path(dir, "block.txt"))

  app$set_inputs(`shinyModule-unit` = "min", wait_ = FALSE)

  waitFor(function() displayedText(app) == "min", what = "the changed display")
  expect_equal(readLines(file.path(dir, "stored.txt")), "h")
  expect_equal(consoleMarkers(app), "ma-run:done")
  waitFor(function() noticeShown(app), what = "the saving notice")

  file.remove(file.path(dir, "block.txt"))
  waitForMarker(app, "ma-run:done", n = 2)
  expect_equal(readLines(file.path(dir, "stored.txt")), c("h", "min"))
  expect_false(noticeShown(app))
})

test_that("changes made during a save are stored after it, the last one last", {
  skip_on_cran()
  dir <- storeProbe()
  app <- shinytest2::AppDriver$new(dir, name = "store-result-queue")
  withr::defer(app$stop())
  waitForMarker(app, "ma-run:done")
  file.create(file.path(dir, "block.txt"))
  app$set_inputs(`shinyModule-unit` = "min", wait_ = FALSE)
  waitFor(function() displayedText(app) == "min", what = "the first change")

  app$set_inputs(`shinyModule-unit` = "s", wait_ = FALSE)
  file.remove(file.path(dir, "block.txt"))

  waitForMarker(app, "ma-run:done", n = 3)
  expect_equal(readLines(file.path(dir, "stored.txt")), c("h", "min", "s"))
  expect_equal(displayedText(app), "s")
})

test_that("a result is stored even if the session ends before its display is ready", {
  skip_on_cran()
  # shiny sends nothing, and calls back nothing, while an asynchronous display is pending
  dir <- probeApp(quote({
    output$text <- shiny::renderText({
      unit <- input$unit
      if (unit == "h") return(unit)
      promises::promise(function(resolve, reject) later::later(function() resolve(unit), 3))
    })
    shiny::reactive(input$unit)
  }))
  app <- shinytest2::AppDriver$new(dir, name = "store-result-session-ended")
  withr::defer(app$stop())
  waitForMarker(app, "ma-run:done")

  app$set_inputs(`shinyModule-unit` = "min", wait_ = FALSE)
  Sys.sleep(1)
  app$run_js("Shiny.shinyapp.$socket.close()")

  waitFor(function() "min" %in% readLines(file.path(dir, "stored.txt")), what = "the App output")
  # not stored a second time once the display is ready
  Sys.sleep(3)
  expect_equal(readLines(file.path(dir, "stored.txt")), c("h", "min"))
})

test_that("a failing save ends the session, not the App", {
  skip_on_cran()
  dir <- storeProbe()
  app <- shinytest2::AppDriver$new(dir, name = "store-result-failure")
  withr::defer(app$stop())
  waitForMarker(app, "ma-run:done")
  file.create(file.path(dir, "fail.txt"))

  app$set_inputs(`shinyModule-unit` = "min", wait_ = FALSE)

  waitForMarker(app, "ma-run:disconnected")
  expect_equal(consoleMarkers(app), c("ma-run:done", "ma-run:disconnected"))
  expect_false(noticeShown(app))
  expect_equal(httr::status_code(httr::GET(app$get_url())), 200L)
})

test_that("a save that fails while the App opens ends the session", {
  skip_on_cran()
  dir <- storeProbe()
  app <- shinytest2::AppDriver$new(dir, name = "store-result-failure-at-start")
  withr::defer(app$stop())
  waitForMarker(app, "ma-run:done")
  file.create(file.path(dir, "fail.txt"))

  app$get_chromote_session()$Page$navigate(app$get_url())

  waitForMarker(app, "ma-run:disconnected")
  expect_equal(consoleMarkers(app), c("ma-run:done", "ma-run:disconnected"))
})

test_that("a quick save never shows the saving notice", {
  skip_on_cran()
  app <- shinytest2::AppDriver$new(storeProbe(), name = "store-result-quick")
  withr::defer(app$stop())
  waitForMarker(app, "ma-run:done")

  app$set_inputs(`shinyModule-unit` = "min", wait_ = FALSE)
  waitForMarker(app, "ma-run:done", n = 2)
  # longer than the delay of the notice
  Sys.sleep(1.5)

  expect_false(noticeShown(app))
})
