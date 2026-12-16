test_that("readRdsInput returns NULL for missing or empty sourceFile", {
  expect_null(moveapps::readRdsInput(NULL))
  expect_null(moveapps::readRdsInput(""))

  tf_empty <- tempfile(fileext = ".rds")
  file.create(tf_empty)
  expect_true(file.exists(tf_empty))
  expect_equal(file.info(tf_empty)$size, 0)
  expect_error(moveapps::readRdsInput(tf_empty), "cannot process NULL-input")
})

test_that("readRdsInput reads valid RDS file", {
  tf <- tempfile(fileext = ".rds")
  obj <- list(a = 1, b = "x")
  saveRDS(obj, tf)
  res <- moveapps::readRdsInput(tf)
  expect_identical(res, obj)
})

test_that("storeRdsOutput writes RDS when result is not NULL", {
  tf <- tempfile(fileext = ".rds")
  obj <- data.frame(x = 1:3)
  on.exit({ if (file.exists(tf)) unlink(tf) }, add = TRUE)
  moveapps::storeRdsOutput(obj, tf)
  expect_true(file.exists(tf))
  read_back <- readRDS(tf)
  expect_identical(read_back, obj)
})

test_that("storeRdsOutput writes empty file when result is NULL", {
  tf <- tempfile(fileext = ".rds")
  on.exit({ if (file.exists(tf)) unlink(tf) }, add = TRUE)
  moveapps::storeRdsOutput(NULL, tf)
  expect_true(file.exists(tf))
  expect_equal(file.info(tf)$size, 0)
})

test_that("storeRdsOutput() writes equal bytes for equal results and leaves no part file", {
  dir <- withr::local_tempdir()
  result <- data.frame(x = seq_len(1000), y = "a")

  storeRdsOutput(result, file.path(dir, "a.rds"))
  storeRdsOutput(result, file.path(dir, "b.rds"))

  expect_equal(readRDS(file.path(dir, "a.rds")), result)
  expect_equal(unname(tools::md5sum(file.path(dir, "a.rds"))), unname(tools::md5sum(file.path(dir, "b.rds"))))
  expect_setequal(list.files(dir), c("a.rds", "b.rds"))
})

test_that("storeRdsOutput() keeps the former App output when the save breaks off", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "output.rds")
  storeRdsOutput("former", path)
  testthat::local_mocked_bindings(saveRDS = function(object, file = "", ...) {
    writeBin(charToRaw("half"), file)
    stop("probe: no space left")
  }, .package = "base")

  expect_error(storeRdsOutput("new", path), "no space left")

  expect_equal(readRDS(path), "former")
  expect_equal(list.files(dir), "output.rds")
})

test_that("storeRdsOutput() keeps the former App output when the end of the file is lost", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "output.rds")
  storeRdsOutput("former", path)
  part <- paste0(path, ".part")
  # the last block is written when the connection is closed, and R does not report that this failed
  closeConnection <- base::close
  testthat::local_mocked_bindings(close = function(con, ...) {
    closed <- summary(con)
    closeConnection(con, ...)
    # only the part file of this test: R closes files of installed packages here as well
    if (closed$class == "gzfile" && closed$description == part) {
      writeBin(head(readBin(part, "raw", file.size(part)), -8), part)
    }
  }, .package = "base")

  expect_error(storeRdsOutput(seq(0.5, 1000), path), "Could not store")

  expect_equal(readRDS(path), "former")
  expect_equal(list.files(dir), "output.rds")
})

test_that("storeRdsOutput() fails when the part file cannot be renamed", {
  dir <- withr::local_tempdir()
  # a directory which is not empty cannot be replaced by a file
  path <- file.path(dir, "output.rds")
  dir.create(file.path(path, "sub"), recursive = TRUE)

  expect_error(suppressWarnings(storeRdsOutput("new", path)), "Could not store")

  expect_equal(list.files(dir), "output.rds")
})
