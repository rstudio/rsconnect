test_that("servers() can return 0 row data frame", {
  local_temp_config()

  out <- servers(local = TRUE)
  expect_equal(nrow(out), 0)
  expect_named(out, c("name", "url", "certificate"))
})

test_that("servers() redacts the certificate", {
  local_temp_config()

  # add a server with a sample certificate
  addTestServer(
    url = "https://localhost:4567/",
    name = "cert_test_a",
    certificate = test_path("certs/sample.crt")
  )

  expect_snapshot(servers())
})

test_that("str(serverInfo()) redacts the certificate", {
  for (server in c("shinyapps.io", "connect.posit.cloud")) {
    info <- serverInfo(server)
    expect_match(unclass(info$certificate), "BEGIN CERTIFICATE", fixed = TRUE)

    out <- capture.output(str(info))
    expect_match(out, "$ certificate:", fixed = TRUE, all = FALSE)
    expect_match(out, "(redacted)", fixed = TRUE, all = FALSE)
    expect_no_match(
      paste(out, collapse = "\n"),
      "BEGIN CERTIFICATE",
      fixed = TRUE
    )
  }
})

test_that("serverInfo() errors if server not present", {
  local_temp_config()

  expect_snapshot(serverInfo("foo"), error = TRUE)
})

test_that("normalizes connect urls", {
  expected <- "https://myserver.com/__api__"

  expect_equal(ensureConnectServerUrl("https://myserver.com"), expected)
  expect_equal(ensureConnectServerUrl("https://myserver.com/"), expected)
  expect_equal(ensureConnectServerUrl("https://myserver.com/__api__"), expected)
  expect_equal(
    ensureConnectServerUrl("https://myserver.com/__api__/"),
    expected
  )
})


# addServer ---------------------------------------------------------------

test_that("addServer() name defaults to hostname & port of url", {
  expect_equal(serverName("https://example.com/abc"), "example.com")
  expect_equal(serverName("https://example.com:8787/abc"), "example.com:8787")
})

test_that("addServer() normalises url", {
  skip_on_cran()
  skip_if_not_installed("webfakes")

  local_temp_config()

  service <- service_settings_200()
  url <- buildHttpUrl(service)
  expected_url <- paste0(url, "__api__")

  # Incomplete (lacks path).
  # Lack of protocol is not easily tested because validateConnectUrl()
  # prefers https://.
  partial_url <- paste0(
    service$protocol,
    "://",
    service$host,
    ":",
    service$port
  )
  addServer(partial_url, name = "connect", quiet = TRUE)
  info <- serverInfo("connect")
  expect_equal(info$url, expected_url)
})

test_that("addServer() errors if url not a connect server", {
  skip_if_not_installed("webfakes")

  local_temp_config()

  service <- httpbin_service()
  url <- buildHttpUrl(service)
  expect_snapshot(addServer(url), transform = strip_port(service), error = TRUE)
})

test_that("validateConnectUrl() returns concise message for HTTP status errors", {
  skip_if_not_installed("webfakes")

  service <- httpbin_service()
  url <- buildHttpUrl(service)
  result <- validateConnectUrl(url)

  expect_false(result$valid)
  expect_match(
    result$message,
    "__api__/server_settings> responded with HTTP status 404\\.$"
  )
})

test_that("validateConnectUrl() surfaces transport error message verbatim", {
  transport_err <- structure(
    class = c("simulated_transport_error", "error", "condition"),
    list(message = "Could not resolve host: no-such-host.invalid")
  )
  local_mocked_bindings(
    GET = function(...) stop(transport_err),
    .package = "rsconnect"
  )

  result <- validateConnectUrl("https://no-such-host.invalid")

  expect_false(result$valid)
  expect_equal(result$message, "Could not resolve host: no-such-host.invalid")
})

test_that("validateConnectUrl() returns message for non-JSON response", {
  html_response <- structure(
    "<!DOCTYPE html><html><body>Not Connect</body></html>",
    httpContentType = "text/html; charset=utf-8",
    httpUrl = "https://example.com/__api__/server_settings"
  )
  local_mocked_bindings(
    GET = function(...) html_response,
    .package = "rsconnect"
  )

  result <- validateConnectUrl("https://example.com")

  expect_false(result$valid)
  expect_match(result$message, "Endpoint did not return JSON")
})

test_that("validateConnectUrl() retries https:// when http:// times out", {
  timeout_cnd <- rlang::error_cnd(
    class = c("httr2_failure", "httr2_error"),
    message = "Failed to perform HTTP request.",
    parent = rlang::error_cnd(
      class = c("curl_error_operation_timedout", "curl_error"),
      message = "Timeout was reached"
    )
  )
  attempted_urls <- character()
  local_mocked_bindings(
    GET = function(service, authInfo, path, timeout = NULL) {
      attempted_urls <<- c(attempted_urls, paste0(buildHttpUrl(service), path))
      if (identical(service$protocol, "http")) {
        rlang::cnd_signal(timeout_cnd)
      }
      structure(
        list(version = "1.0"),
        httpContentType = "application/json",
        httpUrl = "https://connect.example.com:3939/__api__/server_settings"
      )
    },
    .package = "rsconnect"
  )

  result <- validateConnectUrl("connect.example.com:3939")

  expect_true(result$valid)
  expect_equal(result$url, "https://connect.example.com:3939/__api__")
  expect_equal(
    attempted_urls,
    c(
      "http://connect.example.com:3939/__api__/server_settings",
      "https://connect.example.com:3939/__api__/server_settings"
    )
  )
})

test_that("validateConnectUrl() retries direct curl_error_operation_timedout and stops after https://", {
  timeout_cnd <- rlang::error_cnd(
    class = c("curl_error_operation_timedout", "curl_error"),
    message = "Timeout was reached"
  )
  attempted_urls <- character()
  local_mocked_bindings(
    GET = function(service, authInfo, path, timeout = NULL) {
      attempted_urls <<- c(attempted_urls, paste0(buildHttpUrl(service), path))
      rlang::cnd_signal(timeout_cnd)
    },
    .package = "rsconnect"
  )

  result <- validateConnectUrl("connect.example.com:3939")

  expect_false(result$valid)
  expect_equal(result$message, "Timeout was reached")
  expect_equal(
    attempted_urls,
    c(
      "http://connect.example.com:3939/__api__/server_settings",
      "https://connect.example.com:3939/__api__/server_settings"
    )
  )
})

test_that("validateConnectUrl() does not retry on non-timeout errors or https:// URLs", {
  connect_err <- rlang::error_cnd(
    class = c("curl_error_couldnt_connect", "curl_error"),
    message = "Failed to connect"
  )
  timeout_cnd <- rlang::error_cnd(
    class = c("curl_error_operation_timedout", "curl_error"),
    message = "Timeout was reached"
  )
  attempted_urls <- character()
  local_mocked_bindings(
    GET = function(service, authInfo, path, timeout = NULL) {
      attempted_urls <<- c(attempted_urls, paste0(buildHttpUrl(service), path))
      if (identical(service$protocol, "https")) {
        rlang::cnd_signal(timeout_cnd)
      }
      rlang::cnd_signal(connect_err)
    },
    .package = "rsconnect"
  )

  res_http <- validateConnectUrl("connect.example.com:3939")
  expect_false(res_http$valid)
  expect_equal(
    attempted_urls,
    "http://connect.example.com:3939/__api__/server_settings"
  )

  attempted_urls <- character()
  res_https <- validateConnectUrl("https://connect.example.com:3939")
  expect_false(res_https$valid)
  expect_equal(res_https$message, "Timeout was reached")
  expect_equal(
    attempted_urls,
    "https://connect.example.com:3939/__api__/server_settings"
  )
})

test_that("addServer() and addServerCertificate() inform about their actions", {
  local_temp_config()

  cert <- test_path("certs/sample.crt")
  expect_snapshot({
    addServer("https://example.com", validate = FALSE)
    addServerCertificate("example.com", certificate = cert)
  })
})

test_that("can save certificates", {
  local_temp_config()

  addTestServer("test", certificate = test_path("certs/sample.crt"))

  info <- serverInfo("test")
  certLines <- paste(readLines(test_path("certs/sample.crt")), collapse = "\n")
  expect_equal(info$certificate, secret(certLines))
})

test_that("can add certificates after creation", {
  local_temp_config()

  addTestServer("test")
  addServerCertificate(
    "test",
    certificate = test_path("certs/sample.crt"),
    quiet = TRUE
  )

  info <- serverInfo("test")
  certLines <- paste(readLines(test_path("certs/sample.crt")), collapse = "\n")
  expect_equal(info$certificate, secret(certLines))
})

test_that("can store multiple certificates can exist in one dcf", {
  local_temp_config()

  addTestServer("test", certificate = test_path("certs/two-cas.crt"))

  info <- serverInfo("test")
  certLines <- paste(readLines(test_path("certs/two-cas.crt")), collapse = "\n")
  expect_equal(info$certificate, secret(certLines))
})

test_that("certificates can't be attached to plain http servers", {
  local_temp_config()

  addTestServer("test", "http://example.com")
  cert <- test_path("certs/sample.crt")
  expect_snapshot(addServerCertificate("test", cert), error = TRUE)
})

# cloud servers -----------------------------------------------------------

test_that("only shinyapps.io is identified as shinyapps.io", {
  expect_true(isShinyappsServer("shinyapps.io"))
  expect_false(isShinyappsServer("connect.internal"))
})

test_that("only shinyapps.io is identified as shinyapps.io", {
  checkShinyappsServer("shinyapps.io")
  expect_error(checkShinyappsServer("connect.internal"))
})

test_that("predefined servers includes shinyapps and connect cloud", {
  local_temp_config()

  out <- servers()
  expect_equal(nrow(out), 2)
  expect_named(out, c("name", "url", "certificate"))
  expect_setequal(out$name, c("shinyapps.io", "connect.posit.cloud"))
})

# findServer --------------------------------------------------------------

test_that("findServer() errors if no servers", {
  local_temp_config()
  expect_snapshot(findServer(), error = TRUE)
})

test_that("findServer() picks server if only one present", {
  local_mocked_bindings(servers = function(...) {
    data.frame(name = "myserver", stringsAsFactors = FALSE)
  })
  expect_equal(findServer(), "myserver")
})

test_that("findServer() errors/prompts of multiple servers present", {
  local_mocked_bindings(servers = function(...) {
    data.frame(name = c("myserver", "yourserver"), stringsAsFactors = FALSE)
  })
  expect_snapshot(findServer(), error = TRUE)

  simulate_user_input(2)
  expect_snapshot(out <- findServer())
  expect_equal(out, "yourserver")
})

test_that("findServer checks server name", {
  local_temp_config()

  expect_snapshot(error = TRUE, {
    findServer(1)
    findServer("foo")
  })
})

test_that("isSPCSServer correctly identifies Snowpark Container Services servers", {
  local_temp_config()

  # Register a server with a snowflakecomputing.app URL
  addTestServer(
    url = "https://test-abc123.snowflakecomputing.app/__api__",
    name = "spcs_server"
  )

  # Mock serverInfo to return the URL for our test
  local_mocked_bindings(
    serverInfo = function(server) {
      if (server == "spcs_server") {
        return(list(url = "https://test-abc123.snowflakecomputing.app/__api__"))
      }
      list(url = "https://example.com")
    }
  )

  expect_true(isSPCSServer("spcs_server"))
  expect_false(isSPCSServer("example.com"))
})

test_that("addServer accepts snowflakeConnectionName parameter", {
  local_temp_config()

  # Mock validateConnectUrl to avoid actual HTTP requests
  local_mocked_bindings(
    validateConnectUrl = function(url, certificate, snowflakeConnectionName) {
      if (!is.null(snowflakeConnectionName)) {
        expect_equal(snowflakeConnectionName, "test_connection")
      }
      list(valid = TRUE, url = url)
    }
  )

  # Run addServer with snowflakeConnectionName
  addServer(
    url = "https://test-abc123.snowflakecomputing.app",
    name = "spcs_server",
    snowflakeConnectionName = "test_connection",
    quiet = TRUE,
    validate = TRUE
  )

  # Check server was added
  server_list <- servers(local = TRUE)
  expect_true("spcs_server" %in% server_list$name)
})

test_that("removeServer() aborts for shinyapps.io and Connect Cloud", {
  local_temp_config()

  expect_error(
    removeServer("shinyapps.io"),
    regexp = "`server` must be a Posit Connect server"
  )
  expect_error(
    removeServer("connect.posit.cloud"),
    regexp = "`server` must be a Posit Connect server"
  )
})

test_that("addServerCertificate() aborts for shinyapps.io and Connect Cloud", {
  local_temp_config()
  cert <- test_path("certs", "sample.crt")

  expect_error(
    addServerCertificate("shinyapps.io", cert),
    regexp = "`server` must be a Posit Connect server"
  )
  expect_error(
    addServerCertificate("connect.posit.cloud", cert),
    regexp = "`server` must be a Posit Connect server"
  )
})
