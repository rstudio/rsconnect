# Given a path to an directory and a list of files in that directory, copies
# those files to a new temporary directory. Performs some small modifications
# in this process, including renaming single-file Shiny apps to "app.R" and
# stripping packrat and renv commands from .Rprofile. Returns the path to the
# temporary directory.
bundleAppDir <- function(
  appDir,
  appFiles,
  appPrimaryDoc = NULL,
  appMode = NULL,
  verbose = FALSE
) {
  logger <- verboseLogger(verbose)

  logger("Creating bundle staging directory")
  bundleDir <- dirCreate(tempfile())
  defer(unlink(bundleDir))

  logger("Copying files into bundle staging directory")
  for (file in appFiles) {
    logger("Copying", file)
    from <- file.path(appDir, file)
    to <- file.path(bundleDir, file)

    if (!is.null(appMode) && appMode == "shiny") {
      # When deploying a single-file Shiny application and we have been provided
      # appPrimaryDoc (usually by RStudio), rename that file to `app.R` so it
      # will be discovered and run by shiny::runApp(getwd()).
      #
      # Note: We do not expect to see writeManifest(appPrimaryDoc="notapp.R").
      if (
        is.character(appPrimaryDoc) &&
          tolower(tools::file_ext(appPrimaryDoc)) == "r" &&
          file == appPrimaryDoc
      ) {
        to <- file.path(bundleDir, "app.R")
      }
    }

    dirCreate(dirname(to))
    file.copy(from, to, copy.date = TRUE)

    # ensure .Rprofile doesn't call packrat/init.R or renv/activate.R
    if (basename(to) == ".Rprofile") {
      tweakRProfile(to)
    }
  }

  # When an renv profile is active, the profile-specific lockfile lives under
  # renv/profiles/<name>/renv.lock, which is excluded from the bundle (the
  # entire renv/ directory is ignored). Resolve the correct lockfile from the
  # original appDir and copy it into the bundle so that
  # parseRenvDependencies() compares against the right lockfile. Skip this
  # when the user excludes renv.lock from the bundle.
  profileLockfile <- tryCatch(
    resolveRenvLockFile(appDir),
    error = function(e) NULL
  )
  if (
    !is.null(profileLockfile) &&
      file.exists(profileLockfile) &&
      !isLockfileExcluded(appDir, appFiles)
  ) {
    bundleLockfile <- file.path(bundleDir, "renv.lock")
    file.copy(profileLockfile, bundleLockfile, overwrite = TRUE)
  }

  bundleDir
}

# The user excludes renv.lock by listing it in .rscignore, or by leaving an
# existing top-level renv.lock out of appFiles.
isLockfileExcluded <- function(appDir, appFiles) {
  ignoreFile <- file.path(appDir, ".rscignore")
  if (
    file.exists(ignoreFile) &&
      "renv.lock" %in% readLines(ignoreFile, warn = FALSE)
  ) {
    return(TRUE)
  }

  file.exists(file.path(appDir, "renv.lock")) && !"renv.lock" %in% appFiles
}

tweakRProfile <- function(path) {
  lines <- readLines(path)

  packratLines <- grep('source("packrat/init.R")', lines, fixed = TRUE)
  if (length(packratLines) > 0) {
    lines[packratLines] <- paste0(
      "# Packrat initialization disabled in published application\n",
      '# source("packrat/init.R")'
    )
  }

  renvLines <- grep('source("renv/activate.R")', lines, fixed = TRUE)
  if (length(renvLines) > 0) {
    lines[renvLines] <- paste0(
      "# renv initialization disabled in published application\n",
      '# source("renv/activate.R")'
    )
  }

  if (length(renvLines) > 0 || length(packratLines) > 0) {
    msg <- sprintf(
      "# Modified by rsconnect package %s on %s",
      packageVersion("rsconnect"),
      Sys.time()
    )
    lines <- c(msg, lines)
  }

  writeLines(lines, path)
}

# Writes a tar.gz file located at bundlePath containing all files in bundleDir.
writeBundle <- function(bundleDir, bundlePath, verbose = FALSE) {
  logger <- verboseLogger(verbose)

  prevDir <- setwd(bundleDir)
  defer(setwd(prevDir))

  tarImplementation <- getTarImplementation()
  logger("Using tar: ", tarImplementation)

  if (tarImplementation == "internal") {
    detectLongNames(bundleDir)
  }

  utils::tar(
    bundlePath,
    files = NULL,
    compression = "gzip",
    tar = tarImplementation
  )
}

getTarImplementation <- function() {
  # Check the rsconnect.tar option first. If that is unset, check the
  # RSCONNECT_TAR environment var. If neither are set, use "internal".
  tarImplementation <- getOption("rsconnect.tar", default = NA)
  if (is.na(tarImplementation) || !nzchar(tarImplementation)) {
    tarImplementation <- Sys.getenv("RSCONNECT_TAR", unset = NA)
  }
  if (is.na(tarImplementation) || !nzchar(tarImplementation)) {
    tarImplementation <- "internal"
  }
  return(tarImplementation)
}

isWindows <- function() {
  Sys.info()[["sysname"]] == "Windows"
}

versionFromDescription <- function(appDir) {
  descriptionFilepath <- file.path(appDir, "DESCRIPTION")
  if (!file.exists(descriptionFilepath)) {
    return(NULL)
  }

  desc <- read.dcf(descriptionFilepath)
  depends <- as.list(desc[1, ])$Depends
  if (is.null(depends)) {
    return(NULL)
  }

  # A DESCRIPTION file can list R more than once, for example
  # "R (>= 4.2.0), R (< 4.3)". Join all R constraints into one requirement.
  # R splits Depends on every comma, so "R (>= 4.2.0, < 4.3)" is not valid.
  pattern <- "^R\\s*\\((.*)\\)$"
  entries <- trimws(strsplit(depends, ",", fixed = TRUE)[[1]])
  if (any(grepl("^R\\s*\\(", entries) & !grepl(pattern, entries))) {
    cli::cli_warn(c(
      "Ignoring an R version requirement in {.file DESCRIPTION} that is not valid.",
      "i" = "Write each constraint as a separate entry, for example {.code R (>= 4.2.0), R (< 4.3)}."
    ))
  }
  rEntries <- grep(pattern, entries, value = TRUE)
  if (length(rEntries) == 0) {
    return(NULL)
  }

  paste(sub(pattern, "\\1", rEntries), collapse = ", ")
}

versionFromLockfile <- function(appDir) {
  tryCatch(
    {
      lockfile <- suppressWarnings(renv::lockfile_read(project = appDir))
      v <- lockfile$R$Version
      # only major specified “3” → ~=3.0 → >=3.0,<4.0
      # major and minor specified “3.8” or “3.8.11” → ~=3.8.0 → >=3.8.0,<3.9.0
      parts <- strsplit(v, "\\.")[[1]]
      new_parts <- c(head(parts, 2), "0")
      paste0("~=", paste(new_parts, collapse = "."))
    },
    error = function(e) {
      return(NULL)
    }
  )
}

rVersionRequires <- function(appDir) {
  # Look for requirement at DESCRIPTION file
  requires <- versionFromDescription(appDir)

  # If DESCRIPTION file does not have R requirement
  # Look it up on renv lockfile
  if (is.null(requires)) {
    requires <- versionFromLockfile(appDir)
  }

  requires
}

createAppManifest <- function(
  appDir,
  appMetadata,
  users = NULL,
  pythonConfig = NULL,
  retainPackratDirectory = TRUE,
  image = NULL,
  envManagement = NULL,
  envManagementR = NULL,
  envManagementPy = NULL,
  envManagementNodejs = NULL,
  packageRepositoryResolutionR = NULL,
  dependencyResolution = "strict",
  verbose = FALSE,
  quiet = FALSE
) {
  if (is.null(image)) {
    imageEnv <- Sys.getenv("RSCONNECT_IMAGE", unset = NA)
    if (!is.na(imageEnv) && nchar(imageEnv) > 0) {
      image <- imageEnv
    }
  }

  # Validate packageRepositoryResolutionR
  if (!is.null(packageRepositoryResolutionR)) {
    match.arg(
      packageRepositoryResolutionR,
      c("lax", "strict", "legacy", "lockfile")
    )
  }

  if (needsR(appMetadata)) {
    extraPackages <- inferRPackageDependencies(appMetadata)
    # provide package entries for all dependencies
    packages <- bundlePackages(
      bundleDir = appDir,
      extraPackages = extraPackages,
      verbose = verbose,
      quiet = quiet,
      dependencyResolution = dependencyResolution
    )
    rVersionReq <- rVersionRequires(appDir)
  } else {
    packages <- list()
    rVersionReq <- NULL
  }

  needsPython <- appMetadata$documentsHavePython ||
    "jupyter" %in% appMetadata$quartoInfo$engines ||
    "reticulate" %in% names(packages)
  if (needsPython && !is.null(pythonConfig)) {
    python <- pythonConfig(appDir)
    pyVersionReq <- python$requires

    packageFile <- file.path(appDir, python$package_manager$package_file)
    writeLines(python$package_manager$contents, packageFile)
    python$package_manager$contents <- NULL
  } else {
    python <- NULL
    pyVersionReq <- NULL
  }

  if (!retainPackratDirectory) {
    # Optionally remove the packrat directory when it will not be included in
    # deployments, such as manifest-only deployments.
    unlink(file.path(appDir, "packrat"), recursive = TRUE)
  }

  # build the list of files to checksum
  files <- list.files(
    appDir,
    recursive = TRUE,
    all.files = TRUE,
    full.names = FALSE
  )

  # provide checksums for all files
  filelist <- list()
  for (file in files) {
    filepath <- file.path(appDir, file)
    checksum <- list(checksum = fileMD5(filepath))
    filelist[[file]] <- I(checksum)
  }

  # create userlist
  userlist <- list()
  if (!is.null(users) && length(users) > 0) {
    for (i in seq_len(nrow(users))) {
      user <- users[i, "user"]
      hash <- users[i, "hash"]
      userlist[[user]] <- list(hash = hash)
    }
  }

  nodejsVersionReq <- NULL
  if (appMetadata$appMode == "nodejs") {
    nodejsVersionReq <- appMetadata$nodejsInfo$enginesNode
  }

  # create the manifest
  manifest <- list()
  manifest$version <- 1
  manifest$locale <- getOption("rsconnect.locale", detectLocale())
  manifest$platform <- paste(R.Version()$major, R.Version()$minor, sep = ".")

  metadata <- list(appmode = appMetadata$appMode)

  # emit appropriate primary document information
  primaryDoc <- ifelse(
    is.null(appMetadata$appPrimaryDoc) ||
      tolower(tools::file_ext(appMetadata$appPrimaryDoc)) == "r",
    NA,
    appMetadata$appPrimaryDoc
  )
  metadata$primary_rmd <- ifelse(
    appMetadata$appMode %in%
      c("rmd-shiny", "rmd-static", "quarto-shiny", "quarto-static"),
    primaryDoc,
    NA
  )
  metadata$primary_html <- ifelse(
    appMetadata$appMode == "static",
    primaryDoc,
    NA
  )

  # emit content category (plots, etc)
  metadata$content_category <- ifelse(
    !is.null(appMetadata$contentCategory),
    appMetadata$contentCategory,
    NA
  )
  metadata$has_parameters <- appMetadata$hasParameters

  if (appMetadata$appMode == "nodejs") {
    metadata$entrypoint <- appMetadata$nodejsInfo$entrypoint
  }

  # add metadata
  manifest$metadata <- metadata

  # handle shorthand arg to enable/disable all runtimes
  if (!is.null(envManagement)) {
    envManagementR <- envManagement
    envManagementPy <- envManagement
    envManagementNodejs <- envManagement
  }

  # if envManagement is explicitly enabled/disabled,
  # create an environment_management obj
  envManagementInfo <- list()
  if (!is.null(envManagementR)) {
    envManagementInfo$r <- envManagementR
  }
  if (!is.null(envManagementPy)) {
    envManagementInfo$python <- envManagementPy
  }
  if (!is.null(envManagementNodejs)) {
    envManagementInfo$nodejs <- envManagementNodejs
  }

  # emit the environment field
  if (
    !is.null(image) ||
      length(envManagementInfo) > 0 ||
      !is.null(rVersionReq) ||
      !is.null(pyVersionReq) ||
      !is.null(nodejsVersionReq) ||
      !is.null(packageRepositoryResolutionR)
  ) {
    manifest$environment <- list()

    # if there is a target image, attach it to the environment
    if (!is.null(image)) {
      manifest$environment$image <- image
    }

    # if there is an R version constraint or package repository resolution
    if (!is.null(rVersionReq) || !is.null(packageRepositoryResolutionR)) {
      manifest$environment$r <- list()
      if (!is.null(rVersionReq)) {
        manifest$environment$r$requires <- rVersionReq
      }
      if (!is.null(packageRepositoryResolutionR)) {
        manifest$environment$r$package_repository_resolution <- packageRepositoryResolutionR
      }
    }

    # if there is a Python version constraint
    if (!is.null(pyVersionReq)) {
      manifest$environment$python <- list(requires = pyVersionReq)
    }

    # if there is a Node.js version constraint
    if (!is.null(nodejsVersionReq)) {
      manifest$environment$nodejs <- list(requires = nodejsVersionReq)
    }

    # if environment_management is provided for any runtime,
    # write the environment_management field
    if (length(envManagementInfo) > 0) {
      manifest$environment$environment_management <- envManagementInfo
    }
  }

  # indicate whether this is a quarto app/doc
  manifest$quarto <- appMetadata$quartoInfo

  # if there is python info for reticulate or Quarto, attach it
  if (!is.null(python)) {
    manifest$python <- python
  }

  # node.js content includes an empty nodejs object
  if (appMetadata$appMode == "nodejs") {
    manifest$nodejs <- structure(list(), names = character(0))
  }
  # if there are no packages set manifest$packages to NA (json null)
  if (length(packages) > 0) {
    manifest$packages <- I(packages)
  } else {
    manifest$packages <- NA
  }
  # if there are no files, set manifest$files to NA (json null)
  if (length(files) > 0) {
    manifest$files <- I(filelist)
  } else {
    manifest$files <- NA
  }
  # if there are no users set manifest$users to NA (json null)
  if (length(users) > 0) {
    manifest$users <- I(userlist)
  } else {
    manifest$users <- NA
  }

  manifest
}
