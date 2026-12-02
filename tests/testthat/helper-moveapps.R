# the App developer's function, which runMoveAppsApp() looks up globally; records the arguments it receives
defineRecordingRFunction <- function(env = parent.frame()) {
  received <- new.env()
  assign("rFunction", function(...) {
    received$args <- list(...)
    NULL
  }, envir = globalenv())
  withr::defer(rm("rFunction", envir = globalenv()), envir = env)
  received
}

# the environment runMoveAppsApp() reads its configuration, input and output from
localRunEnvironment <- function(configuration, sourceFile = "", env = parent.frame()) {
  withr::local_envvar(
    CONFIGURATION = jsonlite::toJSON(configuration, auto_unbox = TRUE),
    SOURCE_FILE = sourceFile,
    OUTPUT_FILE = withr::local_tempfile(.local_envir = env),
    ERROR_FILE = "",
    # runMoveAppsApp() writes the alert state there; without it the file lands in the working dir
    APP_ARTIFACTS_DIR = paste0(withr::local_tempdir(.local_envir = env), "/"),
    .local_envir = env
  )
}

# runs in a temp artifacts dir (trailing slash: appArtifactPath() concatenates)
localArtifactsDir <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(APP_ARTIFACTS_DIR = paste0(dir, "/"), .local_envir = env)
  file.path(dir, "moveapps-alert-state.json")
}
