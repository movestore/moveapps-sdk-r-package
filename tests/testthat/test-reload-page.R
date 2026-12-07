# an App with the SDK's UI and server around a module with one select input (default "h")
selectApp <- function(env = parent.frame()) {
  app <- bquote({
    library(moveapps)
    Sys.setenv(HTTP_CLIENT_FAKE = "yes")
    # the functions of the App developer, which the SDK looks up globally (shiny runs `app.R` in its own
    # environment)
    assign("shinyModuleUserInterface", function(id) {
      shiny::selectInput(shiny::NS(id, "unit"), "Unit", choices = c("s", "min", "h"), selected = "h")
    }, envir = globalenv())
    assign("shinyModule", function(input, output, session, data = NULL) shiny::reactive(NULL), envir = globalenv())
    shiny::shinyApp(createMoveAppsShinyUI, createMoveAppsShinyServer, enableBookmarking = "server")
  })
  writeAppDir(app, env = env)
}

test_that("the stored settings are loaded by a new navigation: Firefox fills a reloaded page with the inputs of the page before", {
  skip_on_cran()
  dir <- selectApp()
  app <- shinytest2::AppDriver$new(dir, name = "reload-page")
  withr::defer(app$stop())
  storeSetting(dir)

  # a new page request is redirected to the stored settings
  app$get_chromote_session()$Page$navigate(app$get_url())
  app$wait_for_js("window.location.search === '?_state_id_=latest' && document.getElementById('shinyModule-unit')?.value === 'min'")
  actual <- app$get_js("performance.getEntriesByType('navigation')[0].type")

  expect_equal(actual, "navigate")
})

test_that("'Restore default settings' loads the page by a new navigation: Firefox would keep the setting of the page before", {
  skip_on_cran()
  dir <- selectApp()
  storeSetting(dir)
  # arrange: the page shows the stored "min"
  app <- shinytest2::AppDriver$new(dir, name = "reload-page-defaults")
  withr::defer(app$stop())
  app$wait_for_js("document.getElementById('shinyModule-unit')?.value === 'min'")

  # act
  app$run_js("$('#ma_restore_defaults').click()")
  app$wait_for_js("document.getElementById('ma_restore_defaults_confirm') !== null")
  app$run_js("$('#ma_restore_defaults_confirm').click()")
  # polled from R: `wait_for_js()` ends silently when the page navigates away
  waitFor(function() isTRUE(tryCatch(
    app$get_js("performance.getEntriesByType('navigation')[0].name.includes('_ma_defaults_') && document.getElementById('shinyModule-unit').value === 'h'"),
    error = function(e) FALSE
  )), what = "the page with the default settings")
  actual <- app$get_js("performance.getEntriesByType('navigation')[0].type")

  # assert
  expect_equal(actual, "navigate")
})
