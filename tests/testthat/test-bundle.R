test_that("simple Shiny app bundle is runnable", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  bundleTempDir <- local_shiny_bundle(
    "simple_shiny",
    test_path("shinyapp-simple"),
    NULL
  )
  expect_true(inherits(shiny::shinyAppDir(bundleTempDir), "shiny.appobj"))
})

test_that("app.R Shiny app bundle is runnable", {
  skip_on_cran()
  skip_if_not_installed("shiny")

  # shiny:::shinyAppDir() attach shiny so do it here so we can do it quietly
  library(shiny, warn.conflicts = FALSE, quietly = TRUE)

  bundleTempDir <- local_shiny_bundle(
    "app_r_shiny",
    test_path("shinyapp-appR"),
    NULL
  )
  expect_true(inherits(shiny::shinyAppDir(bundleTempDir), "shiny.appobj"))
})

test_that("single-file Shiny app bundle is runnable", {
  skip_on_cran()
  skip_if_not_installed("shiny")

  bundleTempDir <- local_shiny_bundle(
    "app_r_shiny",
    test_path("shinyapp-singleR"),
    "single.R"
  )
  expect_true(inherits(shiny::shinyAppDir(bundleTempDir), "shiny.appobj"))
})

test_that("simple Rmd as primary not identified as parameterized when parameterized Rmd in bundle", {
  skip_on_cran()
  bundleTempDir <- local_shiny_bundle(
    "rmd primary",
    test_path("test-rmds"),
    "simple.Rmd"
  )
  manifest <- jsonlite::fromJSON(file.path(bundleTempDir, "manifest.json"))
  expect_equal(manifest$metadata$appmode, "rmd-static")
  expect_equal(manifest$metadata$primary_rmd, "simple.Rmd")
  expect_equal(manifest$metadata$has_parameters, FALSE)
  expect_known_manifest_fields(manifest)
})

test_that("parameterized Rmd identified as parameterized when other Rmd in bundle", {
  skip_on_cran()
  bundleTempDir <- local_shiny_bundle(
    "rmd primary",
    test_path("test-rmds"),
    "parameterized.Rmd"
  )
  manifest <- jsonlite::fromJSON(file.path(bundleTempDir, "manifest.json"))
  expect_equal(manifest$metadata$appmode, "rmd-static")
  expect_equal(manifest$metadata$primary_rmd, "parameterized.Rmd")
  expect_equal(manifest$metadata$has_parameters, TRUE)
  expect_known_manifest_fields(manifest)
})

test_that("primary doc can be inferred (and non-parameterized despite an included parameterized", {
  skip_on_cran()
  bundleTempDir <- local_shiny_bundle(
    "rmd primary",
    test_path("test-rmds"),
    NULL
  )
  manifest <- jsonlite::fromJSON(file.path(bundleTempDir, "manifest.json"))
  expect_equal(manifest$metadata$appmode, "rmd-static")
  expect_equal(manifest$metadata$primary_rmd, "index.Rmd")
  expect_equal(manifest$metadata$has_parameters, FALSE)
  expect_known_manifest_fields(manifest)
})

test_that("Rmd with reticulate as a dependency includes python in the manifest", {
  skip_on_cran()
  skip_if_not_installed("reticulate")
  python <- pythonPathOrSkip()

  bundleTempDir <- local_shiny_bundle(
    "reticulated rmd",
    test_path("test-reticulate-rmds"),
    NULL,
    python = python
  )

  manifest <- jsonlite::fromJSON(file.path(bundleTempDir, "manifest.json"))
  expect_equal(manifest$metadata$appmode, "rmd-static")
  expect_equal(manifest$metadata$primary_rmd, "index.Rmd")
  expect_true("reticulate" %in% names(manifest$packages))
  expect_known_manifest_fields(manifest)
  expect_true(file.exists(file.path(
    bundleTempDir,
    manifest$python$package_manager$package_file
  )))
})

test_that("Rmd with reticulate as an inferred dependency includes reticulate and python in the manifest", {
  skip_on_cran()
  skip_if_not_installed("reticulate")
  python <- pythonPathOrSkip()

  bundleTempDir <- local_shiny_bundle(
    "reticulated rmd",
    test_path("test-reticulate-rmds"),
    "implicit.Rmd",
    python = python
  )

  manifest <- jsonlite::fromJSON(file.path(bundleTempDir, "manifest.json"))
  expect_equal(manifest$metadata$appmode, "rmd-static")
  expect_equal(manifest$metadata$primary_rmd, "implicit.Rmd")
  expect_true("reticulate" %in% names(manifest$packages))
  expect_known_manifest_fields(manifest)
  expect_true(file.exists(file.path(
    bundleTempDir,
    manifest$python$package_manager$package_file
  )))
})

test_that("Rmd without a python block doesn't include reticulate or python in the manifest", {
  skip_on_cran()

  bundleTempDir <- local_shiny_bundle(
    "plain rmd",
    test_path("test-rmds"),
    "simple.Rmd",
    python = NULL
  )

  manifest <- jsonlite::fromJSON(file.path(bundleTempDir, "manifest.json"))
  expect_equal(manifest$metadata$appmode, "rmd-static")
  expect_equal(manifest$metadata$primary_rmd, "simple.Rmd")
  expect_false("reticulate" %in% names(manifest$packages))
  expect_equal(manifest$python, NULL)
  expect_known_manifest_fields(manifest)
})

test_that("Rmd without a python block doesn't include reticulate or python in the manifest even if python specified", {
  skip_on_cran()
  skip_if_not_installed("reticulate")
  python <- pythonPathOrSkip()

  bundleTempDir <- local_shiny_bundle(
    "plain rmd",
    test_path("test-rmds"),
    "simple.Rmd",
    python = python
  )

  manifest <- jsonlite::fromJSON(file.path(bundleTempDir, "manifest.json"))
  expect_equal(manifest$metadata$appmode, "rmd-static")
  expect_equal(manifest$metadata$primary_rmd, "simple.Rmd")
  expect_false("reticulate" %in% names(manifest$packages))
  expect_equal(manifest$python, NULL)
  expect_known_manifest_fields(manifest)
})

test_that("tarImplementation: checks environment variable and option before using default", {
  tar_implementation <- function(option, envvar) {
    withr::local_options(rsconnect.tar = option)
    withr::local_envvar(RSCONNECT_TAR = envvar)
    getTarImplementation()
  }

  # Environment variable only set should use environment varaible
  expect_equal(tar_implementation(NULL, "envvar"), "envvar")

  # Option only set should use option
  expect_equal(tar_implementation("option", NA), "option")

  # Both environment variable and option set should use option
  expect_equal(tar_implementation("option", "envvar"), "option")

  # Neither set should use "internal"
  expect_equal(tar_implementation(NULL, NA), "internal")
})

# tweakRProfile -----------------------------------------------------------

test_that(".Rprofile tweaked automatically", {
  dir <- withr::local_tempdir()
  writeLines('source("renv/activate.R")', file.path(dir, ".Rprofile"))

  bundled <- bundleAppDir(dir, list.files(dir, all.files = TRUE))
  expect_match(
    readLines(file.path(bundled, ".Rprofile")),
    "Modified by rsconnect",
    all = FALSE
  )
})

test_that("bundleAppDir copies profile-specific renv.lock into bundle", {
  skip_if_not_installed("renv")

  app_dir <- local_temp_app(list("app.R" = "1 + 1"))

  # Create a default renv.lock and a profile-specific one
  writeLines('{"R":{"Version":"4.3.0"}}', file.path(app_dir, "renv.lock"))
  profile_dir <- file.path(app_dir, "renv", "profiles", "dev")
  dir.create(profile_dir, recursive = TRUE)
  writeLines(
    '{"R":{"Version":"4.4.0"}}',
    file.path(profile_dir, "renv.lock")
  )

  withr::local_envvar(RENV_PROFILE = "dev")
  appFiles <- list.files(app_dir, all.files = TRUE, recursive = TRUE)
  bundled <- bundleAppDir(app_dir, appFiles)

  # The bundle should contain the profile-specific lockfile, not the default
  lock_content <- readLines(file.path(bundled, "renv.lock"))
  expect_match(lock_content, "4.4.0", all = FALSE)
})

test_that("bundleAppDir omits renv.lock listed in .rscignore", {
  app_dir <- local_temp_app(list(
    "app.R" = "1 + 1",
    "renv.lock" = '{"R":{"Version":"4.3.0"}}',
    ".rscignore" = "renv.lock"
  ))

  appFiles <- listDeploymentFiles(app_dir)
  bundled <- bundleAppDir(app_dir, appFiles)
  expect_false(file.exists(file.path(bundled, "renv.lock")))
})

test_that("bundleAppDir omits renv.lock missing from appFiles", {
  app_dir <- local_temp_app(list(
    "app.R" = "1 + 1",
    "renv.lock" = '{"R":{"Version":"4.3.0"}}'
  ))

  bundled <- bundleAppDir(app_dir, "app.R")
  expect_false(file.exists(file.path(bundled, "renv.lock")))
})

test_that("bundleAppDir omits profile-specific renv.lock when ignored", {
  skip_if_not_installed("renv")

  app_dir <- local_temp_app(list(
    "app.R" = "1 + 1",
    ".rscignore" = "renv.lock"
  ))
  profile_dir <- file.path(app_dir, "renv", "profiles", "dev")
  dir.create(profile_dir, recursive = TRUE)
  writeLines(
    '{"R":{"Version":"4.4.0"}}',
    file.path(profile_dir, "renv.lock")
  )

  withr::local_envvar(RENV_PROFILE = "dev")
  bundled <- bundleAppDir(app_dir, listDeploymentFiles(app_dir))
  expect_false(file.exists(file.path(bundled, "renv.lock")))
})

test_that("bundleAppDir keeps renv.lock listed in appFiles", {
  app_dir <- local_temp_app(list(
    "app.R" = "1 + 1",
    "renv.lock" = '{"R":{"Version":"4.3.0"}}'
  ))

  bundled <- bundleAppDir(app_dir, c("app.R", "renv.lock"))
  expect_true(file.exists(file.path(bundled, "renv.lock")))
})

test_that(".Rprofile without renv/packrt left as is", {
  lines <- c("1 + 1", "# Line 2", "library(foo)")
  path <- withr::local_tempfile(lines = lines)

  tweakRProfile(path)
  expect_equal(readLines(path), lines)
})

test_that("removes renv/packrat activation", {
  path <- withr::local_tempfile(
    lines = c(
      "# Line 1",
      'source("renv/activate.R")',
      "# Line 3",
      'source("packrat/init.R")',
      "# Line 5"
    )
  )

  expect_snapshot(
    {
      tweakRProfile(path)
      writeLines(readLines(path))
    },
    transform = function(x) {
      x <- gsub("on \\d{4}.+", "on <NOW>", x)
      x <- gsub(packageVersion("rsconnect"), "<VERSION>", x, fixed = TRUE)
      x
    }
  )
})

test_that("versionFromDescription() returns NULL without an R dependency", {
  appDir <- local_temp_app(list(
    DESCRIPTION = "Package: test\nDepends: methods\n"
  ))
  expect_null(versionFromDescription(appDir))
})

test_that("versionFromDescription() returns a single R constraint", {
  appDir <- local_temp_app(list(
    DESCRIPTION = "Package: test\nDepends: R (>= 4.2.0)\n"
  ))
  expect_equal(versionFromDescription(appDir), ">= 4.2.0")
})

test_that("versionFromDescription() joins all R constraints", {
  appDir <- local_temp_app(list(
    DESCRIPTION = "Package: test\nDepends: R (>= 4.2.0), R (< 4.3)\n"
  ))
  expect_equal(versionFromDescription(appDir), ">= 4.2.0, < 4.3")
})

test_that("versionFromDescription() finds R constraints between other packages", {
  appDir <- local_temp_app(list(
    DESCRIPTION = paste0(
      "Package: test\n",
      "Depends:\n",
      "    methods,\n",
      "    R (>= 4.2.0),\n",
      "    utils,\n",
      "    R (< 4.3)\n"
    )
  ))
  expect_equal(versionFromDescription(appDir), ">= 4.2.0, < 4.3")
})

test_that("versionFromDescription() ignores packages whose names end in R", {
  appDir <- local_temp_app(list(
    DESCRIPTION = "Package: test\nDepends: fooR (>= 1.0), R (>= 4.2.0)\n"
  ))
  expect_equal(versionFromDescription(appDir), ">= 4.2.0")
})

test_that("versionFromDescription() warns about two constraints in one R entry", {
  appDir <- local_temp_app(list(
    DESCRIPTION = "Package: test\nDepends: R (>= 4.2.0, < 4.3)\n"
  ))
  expect_snapshot(requires <- versionFromDescription(appDir))
  expect_null(requires)
})

test_that("versionFromDescription() keeps valid R constraints next to an invalid one", {
  appDir <- local_temp_app(list(
    DESCRIPTION = "Package: test\nDepends: R (>= 4.0), R (>= 4.2.0, < 4.3)\n"
  ))
  expect_warning(requires <- versionFromDescription(appDir))
  expect_equal(requires, ">= 4.0")
})

test_that("versionFromDescription() allows a newline between R and the constraint", {
  appDir <- local_temp_app(list(
    DESCRIPTION = "Package: test\nDepends: methods, R\n    (>= 4.2.0)\n"
  ))
  expect_equal(versionFromDescription(appDir), ">= 4.2.0")
})

test_that("versionFromDescription() allows no space between R and the constraint", {
  appDir <- local_temp_app(list(
    DESCRIPTION = "Package: test\nDepends: R(>= 4.2.0), R(< 4.3)\n"
  ))
  expect_equal(versionFromDescription(appDir), ">= 4.2.0, < 4.3")
})
