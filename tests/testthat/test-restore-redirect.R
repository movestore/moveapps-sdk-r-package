test_that("the stored settings are restored by the first session: the page request is redirected before any session starts", {
  skip_on_cran()
  dir <- probeApp(quote({
    # each session calls the module once
    cat("session\n", file = "sessions.txt", append = TRUE)
    shiny::reactive(input$unit)
  }))
  # arrange
  app <- shinytest2::AppDriver$new(dir, name = "restore-redirect")
  withr::defer(app$stop())
  waitForMarker(app, "ma-run:done")
  expect_true(file.remove(file.path(dir, "sessions.txt")))
  storeSetting(dir)

  # act
  app$get_chromote_session()$Page$navigate(app$get_url())
  app$wait_for_js("window.location.search === '?_state_id_=latest' && document.getElementById('shinyModule-unit')?.value === 'min'")
  waitForMarker(app, "ma-run:done", n = 2)

  # assert
  # a session started without the stored settings would compute everything with the defaults first
  expect_length(readLines(file.path(dir, "sessions.txt")), 1)
})
