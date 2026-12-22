# rsconnect (development version)

* `validateConnectUrl()` (used by `addServer()` and the RStudio IDE) now
  retries with `https://` when an `http://` request times out under the
  `curl` and `httr2` backends (#1429).

# rsconnect 1.12.1

* Listing `renv.lock` in `.rscignore`, or leaving it out of `appFiles`, again
  excludes the lockfile from the bundle. rsconnect then captures R
  dependencies from the local library instead of the lockfile (#1430).

# rsconnect 1.12.0

* `writeManifest()` and `deployApp()` now use all R constraints in the
  `Depends` field of a `DESCRIPTION` file. For example,
  `Depends: R (>= 4.2.0), R (< 4.3)` gives `">= 4.2.0, < 4.3"` in
  `manifest.json`. Before, rsconnect used only the first constraint. R does
  not accept two constraints in one entry, such as `R (>= 4.2.0, < 4.3)`.
  rsconnect now ignores this form and gives a warning (#1364).

* rsconnect now reads an R constraint with no space after R, such as
  `R(>= 4.2.0)`. It no longer reads a package whose name ends in "R", such as
  `fooR (>= 1.0)`, as an R constraint (#1364).

* Deployment records for Posit Connect content include the content GUID, in
  a new `appGuid` field. Redeploys and `syncAppMetadata()` use it to look up
  content with the v1 content API, and `deployments()` reports it as `appId`.
  `deployApp(appId = )` accepts either the GUID or the numeric id. Records
  without an `appGuid` look up content by numeric id, and gain an `appGuid`
  the next time they are deployed or synced (#1374).

* `applications()` builds the `config_url` for Posit Connect content from the
  content GUID, so the links work on Connect 2026.01.0 and later (#1417).

* Redeploying to Posit Connect Cloud without `envVars` no longer deletes the
  content's secrets, including secrets added in the Connect Cloud UI. This
  also applies to republishing from the RStudio IDE (#1413).

* `connectCloudUser()` and `migrateToConnectCloud()` no longer fail with
  "`serverName` must be a single string" when you approve the login code with
  a Posit login that has no Posit Connect Cloud user. They now open the page
  to create an account, and tell you to sign in with a different Posit login
  if you already have an account (#1412).

* `connectCloudClientCredentials()` now explains that client credentials
  cannot publish to Posit Connect Cloud accounts that require single sign-on
  (SSO), instead of reporting that the account does not grant publish
  permission (#1408).

* `deployApp()` respects `logLevel = "quiet"` on Posit Connect Cloud (#1401).

* `showMetrics()` now gives a clear error when the account is not on
  shinyapps.io. Other servers do not support metrics (#1400).

# rsconnect 1.11.2

* New `deleteContent()` permanently deletes content from Posit Connect Cloud.
  It asks for confirmation unless `force = TRUE`, and removes the local
  deployment record when the content was found through one (#1386).

* `deployApp(appVisibility =)` now sets the visibility of Posit Connect Cloud
  content. On Connect Cloud it also accepts `"view_team_edit_private"`,
  `"view_team_edit_team"`, and `"view_public_edit_team"`, which share content
  with members of the account. Unsupported values now fail before deploying,
  rather than on the server (#1385).

# rsconnect 1.11.1

* Redeploying to Posit Connect now opens the content in the Connect dashboard,
  rather than in standalone view, matching initial deploys (#1372).

* Connect Cloud deployments no longer send empty values for environment
  variables that are unset in the current R session. (#1361)

* Deploying to Posit Connect Cloud from a pre-generated `manifest.json`
  (`deployApp(manifestPath=)`) no longer fails with a null `primary_file`.
  The primary file is now inferred from the file list even when `appMode` is
  supplied. (#1366)

* Redeploying Posit Connect Cloud content whose initial publish failed
  (leaving it with no current revision) no longer fails with "Invalid token".
  rsconnect previously treated a null current revision as newly-created content
  and skipped requesting a fresh bundle upload URL, so it reused an expired
  token; it now always requests a fresh upload URL when deploying to existing
  content. (#1370)

* `deployApp(upload = FALSE)` no longer errors with
  `object 'bundle' not found` on Posit Connect Cloud. (#1369)

* Deploying to Posit Connect Cloud content that has no environment variables
  no longer fails on R < 4.2.0 with "zero-length inputs cannot be mixed with
  those of non-zero length". (#1378)

* `deployApp(appId=)` now works for Posit Connect Cloud content. Deploying to
  an existing content item by id (rather than via a local deployment record)
  previously errored with "attempt to apply non-function". (#1367)

* `showUsers()` and `showInvited()` now always return a data frame with
  atomic `character`/`logical` columns, including a typed 0-row data frame
  (rather than `NULL`) when there are no results. User ids are now always
  `character` (previously numeric on shinyapps.io). On Posit Connect Cloud,
  `showUsers()` also includes `display_name` and `role` columns; the
  `account` column is populated only on shinyapps.io and is `NA` on Connect
  Cloud.

* `addAuthorizedUser()`, `removeAuthorizedUser()`, `showUsers()`,
  `showInvited()`, and `resendInvitation()` now work with Posit Connect Cloud
  accounts in addition to ShinyApps. On Posit Connect Cloud, the `sendEmail`
  argument to `addAuthorizedUser()` is ignored because PCC always emails
  invitees; a warning is emitted when it is explicitly set to `FALSE`. On Posit
  Connect Cloud these functions also accept a `contentId` argument that targets
  the content directly (the id is shown in the content URL and returned by
  `applications()`), so a local deployment record is not required; `contentId`
  is not supported on shinyapps.io.

* `applications()` now supports Posit Connect Cloud accounts, returning a
  data frame with the same columns as for ShinyApps and Posit Connect accounts.

# rsconnect 1.11.0

* rsconnect checks whether a newer version of itself is available from your
  configured repositories, and lets you know: as a startup message when the
  package is attached interactively, and as a note appended to deployment errors
  otherwise. `deployApp()` also reports the rsconnect version in use (and the
  newer version, when one is known) so that captured deploy logs record it. The
  check can be disabled by setting `options(rsconnect.check_updates = FALSE)`.
  (#1342)

* New `migrateToConnectCloud()` rewrites a local deployment record so a
  previously-deployed app (e.g. deployed to shinyapps.io) points at an
  existing Posit Connect Cloud content item instead, so the next deploy
  (including the RStudio IDE's Publish button) routes to Connect Cloud. If no
  Connect Cloud account is registered yet, it guides you through setting one
  up first. When the local deployment record has been lost, it reconstructs
  the record from `contentId` alone, taking the name from `appName` or the
  content's title. (#1353)

# rsconnect 1.10.1

* Fixed a regression where `deployApp()` and `writeManifest()` would install
  BiocManager and contact bioconductor.org during dependency capture even for
  projects with no Bioconductor dependencies, breaking deployment of CRAN-only
  content in air-gapped or offline environments. Bioconductor repositories are
  now resolved only when a Bioconductor-sourced package is present. (#1337)

* `deployApp(contentCategory)` now defaults to `"mcp"` for deployments with a
  `_server.yml` and `engine: mcptools` (#1343).

* Use `openssl::rsa_sign` rather than PKI signing. (#1333)

* Address CRAN test failures from sample packages using custom encoding. (#1344)

# rsconnect 1.10.0

* Added support for deploying Node.js applications to Posit Connect.
  `deployApp()` and `writeManifest()` now automatically detect Node.js content
  from `package.json` and generate the appropriate manifest. Added
  `envManagementNodejs` parameter for controlling Node.js environment
  management. [Node.js support](https://docs.posit.co/connect/user/nodejs/) is
  in Early Access as of Connect version 2026.04.0. (#1322)

* Added a new function, `connectCloudClientCredentials`, for adding Posit Connect
  Cloud credentials (managed at https://login.posit.cloud/identity/credentials)
  non-interactively.

* Fixed an issue where Bioconductor packages could be incorrectly associated
  with a CRAN repository URL when the same package appeared in CRAN's Transit
  directory. (#1314)

* The global deployment history file used by the Workbench dashboard no longer
  uses a fixed temporary file name during updates, eliminating a race
  condition that could cause the file to rapidly grow during concurrent
  deployments. The history is also capped at 100 records and resets if the
  file grows excessively large. (#1320)

* `deployApp()` with `logLevel = "verbose"` no longer errors using the `httr2` backend. (#1312)

* `deployApp()`, `writeManifest()`, and `appDependencies()` gain a
  `dependencyResolution` parameter. Set `dependencyResolution = "library"` to ignore
  the `renv.lock` file and resolve package dependencies by scanning the code.
  The version that is recorded is what is installed in the libraries active in the
  R session (i.e. what is displayed with `.libPaths()`). This is useful when
  deploying from environments where there is a mismatch between the
  renv lock file and the user's environment. (#1046, #1315, #1317)

* Improved error messages when `renv::snapshot()` fails during dependency
  discovery. (#1078)

  * `addServer()` now reports the underlying reason a URL was rejected (e.g.
  connection error, TLS/certificate problem, or unexpected HTTP status). (#1197)

# rsconnect 1.8.0

* `rsconnect` now uses [`httr2`](https://httr2.r-lib.org/) as its HTTP client.
  There should be no user-visible changes as a result, but if something does
  not work as expected, please file an issue, and you can set
  `options(rsconnect.httr2 = FALSE)` as a temporary workaround. (#1284)

* Added support for renv profiles and renv lockfiles that are located outside of
  the project root. (#1122)

* Resolved a bug where `renv.lock` files that had multiple repositories were not
  being translated faithfully when creating the manifest file. (#1268)

* Packages installed locally via pak are resolved against configured
  repositories. (#1305)

* Added support for overriding R package repository resolution behavior. (#1272)

* Push-button publishing from desktop RStudio is now compatible with Connect
  servers hosted on Snowflake. This includes support for browser-based
  authentication during deployment. (#1289)

* The `snowflakeConnectionName` parameter now respects the default Snowflake
  connection name in the `connections.toml` file (when it exists), making it
  optional in many cases. This is only applicable to Connect servers hosted on
  Snowflake. (#1283)

* Added support for using identity federation to authenticate against Connect
  when running in Posit Workbench, when available. This allows deploying to
  Connect servers without the need to store long-lived credentials. (#1287)

* Upgraded to use `v1` APIs for deploying to Connect servers, which enables
  new features for specifying settings in the manifest file. (#1280)

* Removed support for log streaming from shinyapps.io due to loss of support
  for this feature on the shinyapps.io platform (`showLogs(streaming = TRUE)`).
  If this feature is important to your workflow, please file an issue and we
  will consider reintroduction of log streaming via rsconnect in Connect Cloud.
  (#1292)

* Removed several functions, including `addConnectServer()` and
  `discoverServer()`, as well as HTTP backends other than libcurl,
  which were deprecated in rsconnect 1.0.0. (#1282)

# rsconnect 1.7.0

* Added support for deploying from `manifest.json` files created by
  `writeManifest()`: use the `manifestPath` argument of `deployApp()` and related
  functions to specify the path to an existing manifest file. (#1259)

* `urlEncode()` now uses `curl::curl_escape()` instead of `RCurl::curlEscape()`,
  as RCurl is a Suggests dependency. (#1265)

* The `User-Agent` header in requests made from rsconnect will now be of the
  format `RSConnect/x.y.z` instead of `rsconnect/x.y.z` in order to satisfy web
  application firewalls that enforce Pascal case.

# rsconnect 1.6.2

* Fix an opaque error when creating a manifest using Python <= 3.10 with a
  version requirement in a `pyproject.toml` file. A warning is shown rather
  than an error when the tomllib package is not present. (#1226)

* Address CRAN test failures caused by some openssl configurations. (#1255)

# rsconnect 1.6.1

* Fix account registration from RStudio. (#1250)

* SPCS/Snowflake authentication supports Connect API keys for user
  identification. The `connectSPCSUser()` function now requires an `apiKey`
  parameter, and the API key is included in the `X-RSC-Authorization` header
  alongside Snowflake token authentication. This aligns with updated Connect
  server requirements where Snowflake tokens provide proxied authentication
  while API keys identify users to the Connect server itself.

# rsconnect 1.6.0

* Support deploying to Posit Connect Cloud. Use `connectCloudUser()` to add
  Connect Cloud credentials.

* `rsconnect` now sets the `rsconnect.max.bundle.size` and
  `rsconnect.max.bundle.files` options to their default values on startup
  if they have not yet been set. (#1204)

* The default `rsconnect.max.bundle.size` limit has increased to 5 GiB. (#1200)

* `getLogs()` returns log lines for a shinyapps.io hosted application. (#1209)

* Python environment inspection errors include the path to the target Python
  binary. (#1207)

* Improve cookie expiration date handling. (#1212)

* Improve documentation and advice for `deployApp(envVars...)`.

* Removed support for publishing to Posit Cloud. (#1215)

  Existing Posit Cloud account records may be removed by using
  `removeAccount("yourname", "posit.cloud")`.

  Existing Posit Cloud deployment records may be removed by using
  `forgetDeployment(name="deployment", account="yourname", server="posit.cloud")`.

* Removed the Posit Cloud-exclusive `space` argument from `deployApp()`. (#1215)

# rsconnect 1.5.1

* Address user registration for Posit Connect deployments hosted in Snowpark
  Container Services when there is more than one configured Snowflake
  connection. (#1189)

* Process cookie expiration dates in addition to the cookie max-age. Some
  servers return already-expired cookies. (1187)

* Removed unused internal methods from Connect client. (#1182)

# rsconnect 1.5.0

* Functions for interacting with Posit Connect deployments in
  Snowpark Container Services are now provided by the snowflakeauth package.

# rsconnect 1.4.2

* Address duplicate certificate errors on macOS with newer curl. (#1175)

# rsconnect 1.4.1

* Fixed processing error during server validation, which prevented
  registration of new Connect accounts. (#1166)

* When waiting for initial Connect account authorization, allow HTTP 401
  responses. (#1167)

# rsconnect 1.4.0

* Content directories with a period in their name are no longer treated as a
  document path when computing the location for deployment records. (#1138)

* Quarto documents which specify a server must include executable code or an
  engine declaration. (#1145)

* Fixed errors when analyzing Quarto documents containing long chunks. (#1114)

* A `_server.yml` file indicates that the content is an API. (#1144)

* Expand tilde when resolving the `rsconnect.ca.bundle` option. (#1152)

* Added support for interaction with Posit Connect deployments
  hosted in Snowpark Container Services.

* Introduced detection of required R interpreter version based on
  `DESCRIPTION` file and `renv.lock` file. This setting is inserted
  into the manifest as `environment.r.requires`.

* Introduced detection of required Python interpreter version based on
  project files `.python-version`, `pyproject.toml` and `setup.cfg`.
  This setting is inserted into the manifest as `environment.python.requires`.

# rsconnect 1.3.4

* Use base64 encoded test data. Addresses CRAN test failures when run with
  newer libssl. (#1130)

# rsconnect 1.3.3

* Avoid "legacy" time zone names in tests, as they are not available by
  default in all environments. Addresses CRAN test failures. (#1115)

# rsconnect 1.3.2

* Primary Quarto document detection only considers `.R`, `.Rmd`, and `.qmd` as
  end-of-file extensions. Previously, a file with `.R` elsewhere in its name,
  such as `.Rprofile`, was incorrectly considered. (#1106)

* Use the repository name identified by renv when `available.packages()` does
  not enumerate the package, which occurs for archived packages. (#1110)

* Remove remaining directory layout validation check. (#1102)

* Use the public Connect server API endpoint `/v1/tasks/{id}` to poll task
  progress. (#1088)

# rsconnect 1.3.1

* Skip tests when packages "foreign" and "MASS" are not available. (#1081)

# rsconnect 1.3.0

* `deployApp(logLevel = "quiet")` suppresses Posit Connect deployment task
  output. (#1051)

* `deployApp(logLevel = "quiet")` and `writeManifest(quiet=TRUE)` suppress
  output when using renv to analyze dependencies. (#1051)

* `deployApp()` and `writeManifest()` receive the default value for the
  `image` argument from the `RSCONNECT_IMAGE` environment variable. (#1063)

* `deployTF()` can deploy a TensorFlow model to Posit Connect. Requires Posit
  Connect 2024.05.0 or higher.

* Skip tests when suggested packages are not available. Skip Quarto tests when
  run by CRAN. (#1074)

# rsconnect 1.2.2

* Use internally computed SHA1 sums and PKI signing when SHA1 is disabled
  in FIPS mode. (#768, #1054)

* Allow Quarto content with a rendered script as its primary target. (#1055)

# rsconnect 1.2.1

* Restore the `LC_TIME` locale after computing an RFC-2616 date. (#1035)
* Address a problem inspecting Quarto content when the file names and paths
  needed to be quoted. The resulting manifest lacked information about the
  Quarto runtime, which caused difficult-to-understand deployment errors.
  (#1037)
* Produce an error when Quarto content cannot be inspected. (#1032)

# rsconnect 1.2.0

* Addressed a number of republishing and collaboration issues where the
  content was incorrectly published to a new location rather than reusing an
  existing deployment. (#981, #1007, #1013, #1019)

* `showLogs()`, `configureApp()`, `setProperty()`, and `unsetProperty()`
  search for the application by name when there are no matching deployment
  records. (#985, #989)

* `rpubsUpload()` correctly records the initial RPubs destination, allowing
  republishing. (#976)

* `deployApp()` and friends record multi-value `metadata` entries as
  comma-separated values. (#1017)

* `accountInfo()` includes `name` and `username` fields. Older versions of
  rsconnect store account records with a `username` field. Recent rsconnect
  versions record `name`. Both `name` and `username` should contain the same
  value. (#1024)

# rsconnect 1.1.1

* Added `space` parameter to deploy directly to a space in Posit Cloud.

* Improve reporting of errors returned by shinyapps.io. (#997)

* Remove most directory layout validation checks. (#998)

* Do not use `getOption("available_packages_filters")` option when calling
  `available.packages()`. (#1002)

* Packages installed from source within an renv project are not associated
  with repositories. (#1004)

# rsconnect 1.1.0

* Fixed analysis of directories that were smaller than the
  `rsconnect.max.bundle.files=10000` limit but larger than the
  `renv.config.dependencies.limit=1000` limit. (#968)

* Ignore `.env`, `.venv`, and `venv` files only when they reference Python
  virtual environments. (#972)

* `deployApp()` and `writeManifest()` accept optional `envManagement`,
  `envManagementR`, and `envManagementPy` arguments. These args specify whether
  Posit Connect should install packages in the package cache.
  If `envManagement` is `FALSE` then Connect will not perform any package
  installation and it is the administrator's responsibility to ensure the
  required R/Python packages are available in the runtime environment. This is
  especially useful if off-host execution is enabled, when the execution
  environment (specified by the `image` argument) already contains the required
  packages. These values are ignored when
  `Applications.ManifestEnvironmentManagementSelection = false`.
  Requires Posit Connect `>=2023.07.0`. (#977)

* Fix account discovery by `showProperties()`. (#980)

# rsconnect 1.0.2

* Fixed redeployments to shinyapps.io where `appName` is provided, but no local
  record of the deployment exists. (#932)

* `deployApp()` and `writeManifest()` now error if your library and `renv.lock`
  are out-of-sync. Previously it always used what was defined in the `renv.lock`
  but that was (a) slow and (b) could lead to different results than what you
  see when running locally (#930).

* Deploying from an renv project includes the `renv.lock` in the bundle. A
  manifest created for an renv project references the `renv.lock` in the
  `manifest.json`. (#926)

* Use the environment variable `RSCONNECT_PACKRAT` to analyze dependencies
  using packrat, as was done prior to rsconnect-1.0.0. Use of the
  `rsconnect.packrat` option is discouraged, as it is not effective when using
  push-button deployment in the RStudio IDE. (#935)

* The `renv.lock` is ignored when the `RSCONNECT_PACKRAT` environment variable
  or the `rsconnect.packrat` option is set. (#936)

* The content type is inferred by analyzing the set of top-level files. (#942)

* `deployApp()` and `writeManifest()` accept an optional `appMode` argument.
  Provide this argument if your project includes auxiliary files which mislead
  the existing `appMode` inference. For example, if an HTML project includes
  a downloadable Shiny `app.R`, that content will be assumed to be a Shiny
  application even if that application is not meant to be run. (#948)

* `appDependencies()` accepts an `appFileManifest` argument as an alternate
  way of providing the target set of files.

# rsconnect 1.0.1

* `deployDoc()` includes `.Rprofile`, `requirements.txt` and `renv.lock` when
  deploying `.Rmd` or `.qmd`. These additional files are not included with
  rendered HTML documents. (#919)

* Explicit renv dependencies are preserved. (#916)

# rsconnect 1.0.0

## New features

* `deployApp()` and `deployDoc()` now support deploying static content to Posit
  Cloud. Static RMarkdown and Quarto content can be rendered server-side.

* rsconnect requires renv 1.0.0.

* `deployApp()` and `writeManifest()` now respect renv lock files, if present.
  If you don't want to use these lockfiles, and instead return the previous
  behaviour of snapshotting on every deploy, add your `renv.lock` to
  `.rscignore` (#671). Learn more `?appDependencies()`.

  Additionally, `deployApp()` and `writeManifest()` now use renv to capture app
  dependencies,  rather than packrat. If this causes a previously working deploy
  to fail, please file an issue then set `options(rsconnect.packrat = TRUE)` to
  revert to the previous behaviour.

* `deployApp()`'s `quarto` argument now takes values `TRUE`, `FALSE` or
  `NA`. The previous value (a path to a quarto binary) is now ignored,
  and instead we automatically figure out the package from `QUARTO_PATH` and
  `PATH` env vars (#658). `deploySite()` now supports quarto websites (#813).

* `deployApp()` gains a new `envVars` argument which takes a vector of the
  names of environment variables that should be securely copied to the server.
  The names (not values) of these environment variables are also saved in the
  deployment record and will be updated each time you re-deploy the app (#667).
  This currently only works with Connect, but we hope to add support to
  Posit cloud and shinyapps.io in the future.

* rsconnect gains two new functions for understanding and updating the
  environment variables that your apps currently use. `listServerEnvVars()`
  will return a data frame of applications, with a `envVars` list-column
  giving the names of the environment variables used by each application.
  `updateServerEnvVars()` will update all applications that use a specific
  environment variable with the current value of that environment variable
  (#667).

## Lifecycle changes

* Non-libcurl `rsconnect.http` options have been deprecated. This allows us to
  focus our efforts on a single backend, rather than spreading development
  efforts across five. The old backends will remain available for at least 2
  years, but if you are using them because libcurl doesn't work for you, please
  report the problem ASAP so we can fix it.

* `addConnectServer()` has been deprecated because it does the same
  thing as `addServer()` now that `addServer()` also validates URLs.

* `deployTFModel()` is defunct. Posit Connect no longer supports hosting of
  TensorFlow Model APIs. A TensorFlow model can be deployed as a [Plumber
  API](https://tensorflow.rstudio.com/guides/deploy/plumber.html), [Shiny
  application](https://tensorflow.rstudio.com/guides/deploy/shiny), or other
  supported content type.

* `discoverServer()` has been deprecated; it never worked.

* `deployApp("foo.Rmd")` has been deprecated. It was never documented, and
  it does the same job as `deployDoc()` (#698).

## Minor improvements and bug fixes

* New `rsconnect.http.headers` and `rsconnect.http.cookies` allow you to
  set extra arbitrary additional headers/cookies on each request (#405).
  Their use is documented in the new `vignette("custom-http")`.

* Uploading large files to RPubs works once more (#450).

* When recording details about deployments to Posit Cloud, appId now represents
  the content id (as seen in URLs of the format
  `https://posit.cloud/content/{id}`) instead of the application id.

* Deployment records no longer contain the time the app was deployed (`when`)
  or when it's metadata was last synced (`lastSyncTime`) as these variables
  are not very useful, and they lead to uninteresting diffs if you have
  committed the deployment records to git (#770). A `version` field has been
  added to deployment DCF files to facilitate future file format changes, if
  needed. Its value for this release is `1`.,

* `accounts()` returns a zero-row data frame if no accounts are registered.

* `accountInfo()` and `removeAccount()` no longer require `account` be
  supplied (#666).

* `accountInfo()` and `servers()` redact sensitive information (secrets,
  private keys, and certificates) to make it hard to accidentally reveal
  such information in logs (#675).

* `addServer()` includes the port in the default server name, if present.

* `appDependencies()` includes implicit dependencies, and returns an additional
  column giving the Repository (#670). Its documentation contains more
  information about how dependency discovery works, and how you can control
  it, if needed.

* `applications()` now returns the application title, if available (#484),
  and processes multiple pages of results from a Connect server (#860).

* `connectApiUser()` now clearly requires an `apiKey` (#741).

* `deployApp()` output has been thoroughly reviewed and tweaked. As well as
  general polish it now gives you more information about what it has discovered
  about the deployment, like the app name, account & server, and which files
  are included in the bundle (#669).

* `deployApp()` is more aggressive about saving deployment data, which should
  make it less likely that you need to repeat yourself after a failed
  deployment. In particular, it now saves both before and after uploading the
  contents (#677) and it saves when you're updating content originally created
  by someone else (#270).

* `deployApp()` now gives an actionable error if you attempt to set
  visibility of an app deployed to posit.cloud (#838).

* `deployApp()` now uses a stricter policy for determining whether or not
  a locally installed package can be successfully installed on the deployment
  server. This means that you're more likely to get a clean failure prior to
  deployment (#659).

* `deployApp()` will now detect if you're attempting to publish to an app
  that has been deleted and will prompt you to create a new app (#226).

* `deployApp()` includes some new conveniences for large uploads including
  reporting the size of the bundle you're uploading and showing a progress bar
  in interactive sessions  (#754).

* `deployApp()` now follows redirects, which should make it more robust to your
  server moving to a new url (#674).

* `deployApp()` uses simpler logic for determining whether it should create a
  new app or update an existing app. Now `appName`, `account`, and `server` are
  used to find existing deployments. If none are found, it will create a new
  deployment; if one is found, it'll be updated; if more than one are found, it
  will prompt you to disambiguate (#666).

* `deployApp()` improves account resolution from `account` and `server`
  arguments by giving specific recommendations on the values that you might use
  in the case of ambiguity or lack of matches (#666). Additionally, you'll now
  receive a clear error if you accidentally provide something other than a
  string or `NULL` to these arguments.

* `deployApp()` now generates an interactive prompt to select `account`/`server`
  (if no previous deployments) or `appName`/`account`/`server` (if multiple
  previous deployments) (#691).

* `deployApp()` now advertises which startup scripts are run at the normal
  `logLevel`, and it evaluates each script in its own environment (#542).

* `deployApp()` now derives `appName` from `appDir` and `appPrimaryDoc`,
  never using the title (#538). It now only simplifies the path if you are
  publishing to shinyapps.io, since its restrictions on application names are
  much tighter than those of Posit Connect.

* `deployApp()` will now warn if `appFiles` or `appManifestFiles` contain
  files that don't exist, rather than silently ignoring them (#706).

* `deployApp()` excludes temporary backup files (names starting or ending
  with `~`) when automatically determining files to bundle (#111) as well as
  directories that are likely to be Python virtual environments (#632).
  Additionally, ignore rules are always now applied to all directories;
  previously some (like `.Rproj.user` and `"manifest.json"`) were only
  applied to the root directory. It correctly handles `.rscignore`  files
  (i.e. as documented) (#568).

* `deployApp(appSourceDoc)` has been deprecated; it did the same job as
  `recordDir`.

* `deployDoc()` includes a `.Rprofile` in the bundle, if one is found in the
  same directory as the document.

* `lint()` should have fewer false positives for path problems:
  the relative path linter has been removed (#244) and the case-sensitive
  linter now only checks strings containing a `/` (#611).

* New `listDeploymentFiles()`, which supsersedes `listBundleFiles()`.
  It now errors when if the bundle is either too large or contains too many
  files, rather than silently truncating as before (#684).

* `serverInfo()` and `removeServer()` no longer require a `server` when
  called interactively.

* `showMetrics()` once again returns a correctly named data frame (#528).

* Removed Rmd generation code (`writeRmdIndex()`) which had not worked, or
  been necessary, for quite some time (#106, #109).

* Locale detection has been improved on windows (#233).

* The `rsconnect.pre.deploy` and `rsconnect.post.deploy` hooks are now always
  called with the content directory, not sometimes the path to a specific file
  (#696).

* Functions that should only interact with shinyapps.io enforce the server
  type. Updated `addAuthorizedUser()`, `removeAuthorizedUser()`,
  `showUsers()`, `showInvited()`, `resendInvitation()`, `configureApp()`,
  `setProperty()`, `unsetProperty()`, `purgeApp()`, `restartApp()`,
  `terminateApp()`, `showUsage()`, and `showMetrics()` (#863, #864).

* When needed packages are not installed, and you're in an interactive
  environment, rsconnect will now prompt you to install them (#665).

* The confirmation prompt presented upon lint failures indicates "no" as its
  default. (#652)

# rsconnect 0.8.29

* Introduced support for publishing to Posit Cloud. This feature is currently
  in closed beta and requires access to an enabled account on Posit Cloud.
  See [Posit Cloud's Announcement](https://posit.cloud/learn/whats-new#publishing)
  for more information and to request access.

* Update company and product names for rebranding to Posit.

# rsconnect 0.8.28

* Shiny applications and Shiny documents no longer include an implicit
  dependency on [`ragg`](https://ragg.r-lib.org) when that package is present
  in the local environment. This reverts a change introduced in 0.8.27.

  Shiny applications should add an explicit dependency on `ragg` (usually with
  a `library("ragg")` statement) to see it used by `shiny::renderPlot` (via
  `shiny::plotPNG`).

  The documentation for `shiny::plotPNG` explains the use of `ragg`. (#598)

* Fix bug that prevented publishing or writing manifests for non-Quarto content
  when a Quarto path was provided to the `quarto` argument of `writeManifest()`,
  `deployApp()`, and related functions.

* Escape account names when performing a directory search to determine an
  appropriate server. (#620)

# rsconnect 0.8.27

* Quarto content will no longer silently deploy as R Markdown content when
  Quarto metadata is missing or cannot be gathered. Functions will error,
  requesting the path to a Quarto binary in the `quarto` argument. (#594)
* Fix typo for `.rscignore`. (#599)
* Quarto deployments specifying only an `appDir` and `quarto` binary but not an
  `appPrimaryDoc` work more consistently. A directory containing a `.qmd` file
  will deploy as Quarto content instead of failing, and a directory containing
  an `.Rmd` file will successfully deploy as Quarto content instead of falling
  back to R Markdown. (#601)
* If the `ragg` package is installed locally, it is now added as an implicit
  dependency to `shiny` apps since `shiny::renderPlot()` now uses it by default
  (when available). This way, `shiny` apps won't have to add `library(ragg)` to
  get consistent (higher-quality) PNG images when deployed. (#598)

# rsconnect 0.8.26

* Add ability to resend shinyapps.io application invitations (#543)
* Show expiration status in shinyapps.io for invitations (#543)
* Allow shinyapps.io deployments to be private at creation time (#403)
* Update the minimum `openssl` version to 2.0.0 to enable publishing for users
  on FIPS-compliant systems without the need for API keys. (#452)
* Added Quarto support to `writeManifest`, which requires passing the absolute
  path to a Quarto executable to its new `quarto` parameter
* Added `quarto` parameter to `deployApp` to enable deploying Quarto documents
  and websites by supplying the path to a Quarto executable
* Added support for deploying Quarto content that uses only the `jupyter` runtime
* Added support for selecting a target `image` in the bundle manifest
* The `showLogs` function takes a `server` parameter. (#57)
* Added the `rsconnect.tar` option, which can be used to specify the path to a
  `tar` implementation instead of R's internal implementation. The previous
  method, using the `RSCONNECT_TAR` environment variable, still works, but the
  new option will take precedence if both are set.

# rsconnect 0.8.25

* Use the `curl` option `-T` when uploading files to avoid out of memory
  errors with large files. (#544)
* The `rsconnect.max.bundle.size` and `rsconnect.max.bundle.files` options are
  enforced when processing an enumerated set of files. Previously, these
  limits were enforced only when bundling an entire content directory. (#542)
* Preserve file time stamps when copying files into the bundle staging
  directory, which then propagates into the created tar file. (#540)
* Configuration directories align with CRAN policy and use the location named
  by `tools::R_user_dir`. Configuration created by earlier versions of this
  package is automatically migrated to the new location. (#550)

# rsconnect 0.8.24

* Added support for publishing Quarto documents and websites
* Added support for `.rscignore` file to exclude files or directories from publishing (#368)
* Fixed issue causing missing value errors when publishing content containing filenames with extended characters (#514)
* Fixed issue preventing error tracebacks from displaying (#518)

# rsconnect 0.8.18

* Fixed issue causing configuration directory to be left behind after `R CMD CHECK`
* Fixed incorrect subdirectory nesting when storing configuration in `R_USER_CONFIG_DIR`
* Added linter for different-case Markdown links (#388)
* Use new Packrat release on CRAN, 0.6.0 (#501)
* Fix incorrect linter messages referring to `shiny.R` instead of `server.R` (#509)
* Warn, rather than err, when the repository URL for a package dependency
  cannot be validated. This allows deployment when using archived CRAN
  packages, or when using packages installed from source that are available on
  the server. (#508)
* Err when the app-mode cannot be inferred; seen with empty directories/file-sets (#512)
* Add `verbose` option to `writeManifest` utility (#468)

# rsconnect 0.8.17

* Fixed issue where setting `options(rsconnect.http.trace.json = TRUE)` could cause deployment errors with some HTTP transports (#490)
* Improve how large bundles (file size and count) are detected (#464)
* The `RSCONNECT_TAR` environment variable can be used to select the tar implementation used to create bundles (#446)
* Warn when files are owned by users or groups with long names, as this can cause the internal R tar implementation to produce invalid archives (#446)
* Add support for syncing the deployment metadata with the server (#396)
* Insist on ShinyApps accounts in `showUsers()` (#398)
* Improve the regex used for the browser and browseURL lints to include a word boundary (#400)
* Fixed bug where `connectApiUser()` did not set a user id (#407)
* New arguments to `deployApp` to force the generation of a Python environment file or a `requirements.txt` file (#409)
* Fail when no repository URL is available for a dependent package (#410)
* Fix error when an old version of a package is installed and a current version isn't available (#431, #436)
* Fix error where packages couldn't be found with nonstandard contrib URLs. (#451, #457)
* Improve detection of Shiny R Markdown files when `server.R` is present (#461)
* Fix failure to write manifest when package requires a newer R version than the active version (#467)
* Increase default HTTP timeout on non-Windows platforms (#476)
* Require `packrat` 0.5 or later (#434)
* Fix error when handling empty application / content lists (#417, #395)
* Calls to `writeManifest()` no longer reference `packrat` files in the generated `manifest.json`. The `packrat` entries were transient and only existed while computing dependencies. (#472)
* Fix `applications` when ShinyApps does not return `size` details (#496)
* GitLab is seen as a valid SCM source (#491)

# rsconnect 0.8.16

* Prevent attempts to deploy Connect applications without uploading (#145)
* Flag usage of `browser()` debugging calls when deploying (#196)
* Prevent accidental deployment of Plumber APIs to shinyapps.io (#204)
* Allow `appId` and other global deployment parameters to `deploySite` (#231)
* Fix error when running `deployments()` without any registered accounts (#261)
* Omit `renv` files from deployment bundle (#367)
* Fix failure to deploy in Packrat projects (#370)
* Fix issue deploying when a package exists in multiple repos (#372)
* Honor `RETICULATE_PYTHON` when writing manifests (#374)
* Add `on.failure` user hook to run a function when `deployApp()` fails (#375)
* Fix error when showing non-streaming logs (#377)
* Use internally computed MD5 sums when MD5 is disabled in FIPS mode (#378, #382)
* Make it clearer which log entries are emitted by RStudio Connect (#385)
* Add support for `requirements.txt` for Python, if it exists (#386)
* Restore compatibility with R < 3.5 (#394)
* Add support for authenticating with Connect via an API key rather than a token (#393)

# rsconnect 0.8.15

* Switch from **RCurl** to **curl** as the default HTTP backend (#325)
* Add `purgeApp()` function to purge previously deployed shinyapps.io applications (#352)
