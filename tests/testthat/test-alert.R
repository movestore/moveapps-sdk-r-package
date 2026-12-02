# defines the App developer's rFunction, which runs `body` and returns data
defineRFunction <- function(body, env = parent.frame()) {
  assign("rFunction", body, envir = globalenv())
  # a test may redefine rFunction: the 2nd cleanup finds nothing, hence the suppression
  withr::defer(suppressWarnings(rm("rFunction", envir = globalenv())), envir = env)
}

# runs in a temp artifacts dir (trailing slash: appArtifactPath() concatenates)
localArtifactsDir <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(APP_ARTIFACTS_DIR = paste0(dir, "/"), .local_envir = env)
  file.path(dir, "moveapps-alert-state.json")
}

test_that("runMoveAppsApp writes not met when the App does not alert", {
  # arrange
  localRunEnvironment(configuration = list())
  stateFile <- localArtifactsDir()
  defineRFunction(function(...) NULL)

  # act
  moveapps::runMoveAppsApp()

  # assert
  expect_equal(jsonlite::read_json(stateFile), list(met = FALSE))
})

test_that("runMoveAppsApp writes met and the text after alert(text)", {
  # arrange
  localRunEnvironment(configuration = list())
  stateFile <- localArtifactsDir()
  defineRFunction(function(...) {
    moveapps::alert("Animal entered the area")
    NULL
  })

  # act
  moveapps::runMoveAppsApp()

  # assert
  expect_equal(jsonlite::read_json(stateFile), list(met = TRUE, text = "Animal entered the area"))
})

test_that("each run starts as not met", {
  # arrange
  localRunEnvironment(configuration = list())
  stateFile <- localArtifactsDir()
  defineRFunction(function(...) {
    moveapps::alert("first run")
    NULL
  })
  moveapps::runMoveAppsApp()
  defineRFunction(function(...) NULL)

  # act
  moveapps::runMoveAppsApp()

  # assert
  expect_equal(jsonlite::read_json(stateFile), list(met = FALSE))
})

test_that("runMoveAppsApp writes no state when rFunction fails", {
  # arrange
  localRunEnvironment(configuration = list())
  stateFile <- localArtifactsDir()
  defineRFunction(function(...) {
    moveapps::alert("too early")
    stop("boom")
  })

  # act
  error <- tryCatch(capture.output(moveapps::runMoveAppsApp()), error = function(e) e)

  # assert
  expect_s3_class(error, "error")
  expect_false(file.exists(stateFile))
})

test_that("alert() rejects anything but one string", {
  expect_error(moveapps::alert(1))
  expect_error(moveapps::alert(c("a", "b")))
})
