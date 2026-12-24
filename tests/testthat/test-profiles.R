test_that("profile names are validated before they become keys", {
  expect_identical(senaite_profile_key("lab-lan"), "sen8r:profile:lab-lan")
  expect_identical(senaite_profile_key("Prod_2"), "sen8r:profile:Prod_2")
  for (bad in list("", "has space", "-leading", "a/b", "a.b", NA_character_,
                   c("a", "b"), 1)) {
    expect_error(senaite_profile_key(bad), "`profile` must be a name")
  }
})

test_that("passwords are keyed by the full instance URL", {
  expect_identical(
    senaite_password_key("https://lims.example.org/senaite"),
    "sen8r:password:https://lims.example.org/senaite"
  )
})

test_that("instance URLs are tidied and checked", {
  expect_identical(
    senaite_normalize_base_url(" https://lims.example.org/senaite/ "),
    "https://lims.example.org/senaite"
  )
  expect_identical(
    senaite_normalize_base_url("http://192.168.1.10:8080/senaite", allow_http = TRUE),
    "http://192.168.1.10:8080/senaite"
  )
  expect_error(senaite_normalize_base_url("http://lims.example.org"), "uses HTTP")
  expect_error(senaite_normalize_base_url("lims.example.org"), "full http")
  expect_error(senaite_normalize_base_url("ftp://lims.example.org"), "full http")
  expect_error(senaite_normalize_base_url("https://lims.example.org/?a=1"), "query string")
  expect_error(senaite_normalize_base_url("https://lims.example.org/#top"), "fragment")
  expect_error(senaite_normalize_base_url("https://lims example.org"), "spaces")
  expect_error(senaite_normalize_base_url("https://user:pw@lims.example.org"), "not in the URL")
  expect_error(senaite_normalize_base_url(c("https://a.org", "https://b.org")), "one SENAITE instance URL")
  expect_error(senaite_normalize_base_url(NA_character_), "one SENAITE instance URL")
  expect_error(senaite_normalize_base_url("https://a.org", allow_http = NA), "`allow_http`")
})

test_that("the default profile comes from option, then env, then 'default'", {
  withr::local_options(sen8r.profile = NULL)
  withr::local_envvar(SEN8R_PROFILE = "")
  expect_identical(senaite_default_profile(), "default")
  withr::local_envvar(SEN8R_PROFILE = "from-env")
  expect_identical(senaite_default_profile(), "from-env")
  withr::local_options(sen8r.profile = "from-option")
  expect_identical(senaite_default_profile(), "from-option")
})

test_that("senaite_credentials() reads a stored profile", {
  backend <- local_fake_keyring()
  store_fake_profile(backend, "lab", base_url = "http://192.168.1.10:8080/senaite",
                     allow_http = TRUE)

  expect_identical(
    senaite_credentials("lab"),
    list(base_url = "http://192.168.1.10:8080/senaite", username = "tester",
         password = "s3cret", test_instance = FALSE)
  )
})

test_that("a profile can be marked as a test instance", {
  backend <- local_fake_keyring()
  store_fake_profile(backend, "lab", test_instance = TRUE)
  expect_true(senaite_credentials("lab")$test_instance)
})

test_that("profiles sharing a URL and username share one password", {
  backend <- local_fake_keyring()
  store_fake_profile(backend, "one", password = "first")
  store_fake_profile(backend, "two", password = "second")

  expect_identical(senaite_credentials("one")$password, "second")
})

test_that("senaite_credentials() explains a missing profile", {
  local_fake_keyring()
  expect_error(senaite_credentials("missing"), "Cannot read SENAITE profile 'missing'")
  expect_error(senaite_credentials("bad name"), "`profile` must be a name")
})

test_that("a stored HTTP URL needs the profile's HTTP opt-in", {
  backend <- local_fake_keyring()
  store_fake_profile(backend, "lab", base_url = "http://192.168.1.10:8080/senaite",
                     allow_http = FALSE)
  expect_error(senaite_credentials("lab"), "uses HTTP")
})

test_that("senaite_set_profile() checks the profile name, then needs an interactive session", {
  local_fake_keyring()
  expect_error(senaite_set_profile("bad name"), "`profile` must be a name")
  expect_error(senaite_set_profile("lab", test_instance = NA), "`test_instance`")
  skip_if(interactive())
  expect_error(senaite_set_profile("lab"), "interactive R session")
})

test_that("profiles can be listed and removed", {
  backend <- local_fake_keyring()
  expect_identical(senaite_list_profiles(), character(0))
  store_fake_profile(backend, "lab")
  store_fake_profile(backend, "prod", base_url = "https://prod.example.org/senaite")
  expect_identical(senaite_list_profiles(), c("lab", "prod"))

  expect_true(senaite_remove_profile("lab"))
  expect_identical(senaite_list_profiles(), "prod")
  expect_error(senaite_credentials("lab"), "Cannot read SENAITE profile")
  expect_false(senaite_remove_profile("lab"))   # already gone
})

test_that("senaite_check_connection() reports the instance version", {
  local_fake_keyring()
  local_fake_senaite(get = function(path, query) {
    expect_identical(path, "version")
    list(version = "2.6.0", url = "https://lims.example.org/senaite")
  })
  out <- senaite_check_connection("default")
  expect_identical(out$version, "2.6.0")
  expect_identical(out$username, "tester")
  expect_identical(out$target_version, senaite_target_version())
  expect_true(out$version_match)
})

test_that("senaite_check_connection() flags a version mismatch", {
  local_fake_keyring()
  local_fake_senaite(get = function(path, query) {
    list(version = "9.9.9", url = "https://lims.example.org/senaite")
  })
  out <- senaite_check_connection("default")
  expect_identical(out$version, "9.9.9")
  expect_false(out$version_match)
})

test_that("senaite_target_version() reads the DESCRIPTION marker", {
  v <- senaite_target_version()
  expect_type(v, "character")
  expect_match(v, "^[0-9]+\\.[0-9]+")
})

test_that("the keyring backend is cached for the session", {
  backend <- local_fake_keyring()
  expect_identical(senaite_backend(), backend)
})

test_that("the keyring backend matches the operating system", {
  skip_on_os(c("mac", "solaris"))
  local_fake_keyring(NULL)

  expected <- if (.Platform$OS.type == "windows") "backend_wincred" else "backend_file"
  expect_s3_class(senaite_backend(), expected)
})

test_that("a scheduled job unlocks the Linux keyring from a passphrase file", {
  unlocked <- NULL
  backend <- list(
    keyring_is_locked = function() TRUE,
    keyring_unlock = function(password) { unlocked <<- password; invisible(TRUE) }
  )
  path <- withr::local_tempfile(lines = "file-passphrase")
  withr::local_envvar(SEN8R_KEYRING_PASSPHRASE_FILE = path)
  local_mocked_bindings(senaite_os = function() "Linux", .package = "sen8r")

  expect_true(senaite_unlock_keyring(backend))
  expect_identical(unlocked, "file-passphrase")
})

test_that("keyring unlock is skipped when not applicable", {
  withr::local_envvar(SEN8R_KEYRING_PASSPHRASE_FILE = "")
  local_mocked_bindings(senaite_os = function() "Linux", .package = "sen8r")
  expect_false(senaite_unlock_keyring(fake_keyring()))   # no lock methods
  local_mocked_bindings(senaite_os = function() "Windows", .package = "sen8r")
  expect_false(senaite_unlock_keyring(fake_keyring()))
})